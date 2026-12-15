{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeOperators #-}

module StoreService.Store.Invoices
  ( InvoiceRow (..),
    InvoiceProduct (..),
    InvoiceKind (..),
    productKind,
    byKind,
    InvoicePayment (..),
    paymentHolds,
    note,
    NewInvoice (..),
    NewNameInvoice (..),
    CreateError (..),
    StoreDecodeError (..),
    createInvoiceRows,
    insertNameInvoice,
    executeChanging,
    getInvoice,
    getInvoiceByProviderRef,
    unpaidRefs,
    codeHashExists,
    OverdueInvoice (..),
    overdueInvoices,
    openInvoiceCounts,
    expireOverdueInvoice,
    lockInvoice,
    mkQuery,
    prefixQuery,
    unfundedQuery,
    newInvoiceId,
    readCatalogRows,
    seedCatalog,
    truncateToSecond,
    currentSecond,
    settlementInvoice,
    settlementCodeHash,
    upsertPayment,
    paymentStatusText,
    updateInvoiceStatus,
    markCodePaid,
    setScreeningSince,
    screeningInvoices,
    invoiceScreening,
    recordScreening,
    markPayersDue,
    payersDueInvoices,
    recordPayerCheck,
    claimReport,
  )
where

import Control.Exception (Exception)
import qualified Control.Exception as E
import Control.Logger.Simple (logError)
import Crypto.Random (getRandomBytes)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Base64.URL as B64U
import Data.Either (partitionEithers)
import Data.Int (Int64)
import qualified Data.ByteString.Char8 as BC8
import Data.Maybe (catMaybes, listToMaybe)
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Word (Word8, Word32)
import Simplex.Chat.Badges (BadgeType (..))
import Simplex.Chat.StoreService (BadgePrice (..), BadgeOffer (..))
import Simplex.Chat.Badges.Types (BadgeCodePaymentStatus (..), BadgeItemStatus (..), BadgeOfferId (..), BadgePriceId (..), OfferDiscount (..))
import Simplex.Chat.Store.Shared (insertedRowId)
import Simplex.Chat.PaymentService.Types (CardProvider (..), CryptoCurrency, CurrencyAmount (..), InvoiceId (..), InvoiceStatus (..), PaymentProvider (..), PaymentStatus (..), ServicePaymentDestination (..))
import Simplex.Messaging.Agent.Store.Common (DBStore, withConnection, withTransaction)
import Simplex.Messaging.Agent.Store.DB (FromField (..), ToField (..), fromTextField_)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Messaging.Encoding.String (TextEncoding (..))
import Simplex.Messaging.SystemTime (getSystemSeconds, roundedToUTCTime)
import Simplex.Messaging.Util (safeDecodeUtf8, tshow)
import StoreService.Names.Phases (RegistrationId (..))
import StoreService.Providers (Confirmed (..), CryptoReceived (..), Received (..), Units, receivedAmount, receivedConfirmed)

#if defined(dbPostgres)
import StoreService.Store.Postgres.Migrations (servicePrefix, withPrefix)
import Database.PostgreSQL.Simple (Only (..), Query, ToRow, (:.) (..))
import qualified Database.PostgreSQL.Simple as PSQL
import Database.PostgreSQL.Simple.Errors (ConstraintViolation (..), constraintViolation)
import Database.PostgreSQL.Simple.Types (Query (..))
#else
import StoreService.Store.SQLite.Migrations (servicePrefix, withPrefix)
import Database.SQLite.Simple (Only (..), Query, ToRow, (:.) (..))
import qualified Database.SQLite.Simple as SQL
#endif

data InvoiceRow = InvoiceRow
  { irInvoiceId :: InvoiceId,
    irProvider :: PaymentProvider,
    irProviderRef :: Text,
    irProduct :: InvoiceProduct,
    irPrice :: CurrencyAmount,
    irAmount :: CurrencyAmount,
    irCurrency :: Text,
    irDestination :: ServicePaymentDestination,
    irExpiresAt :: UTCTime,
    irStatus :: InvoiceStatus,
    irCreatedAt :: UTCTime,
    irPayment :: Maybe InvoicePayment,
    irScreening :: Bool
  }
  deriving (Eq, Show)

-- | A badge's type and months, or the name registration the invoice pays for.
data InvoiceProduct = IPBadge BadgeType Word8 | IPName RegistrationId
  deriving (Eq, Show)

data InvoiceKind = IKBadge | IKName
  deriving (Eq, Ord, Show)

productKind :: InvoiceProduct -> InvoiceKind
productKind = \case
  IPBadge {} -> IKBadge
  IPName _ -> IKName

byKind :: a -> a -> InvoiceKind -> a
byKind b n = \case
  IKBadge -> b
  IKName -> n

instance TextEncoding InvoiceKind where
  textEncode = \case
    IKBadge -> "badge"
    IKName -> "name"
  textDecode = \case
    "badge" -> Just IKBadge
    "name" -> Just IKName
    _ -> Nothing

instance FromField InvoiceKind where fromField = fromTextField_ textDecode

instance ToField InvoiceKind where toField = toField . textEncode

paymentHolds :: InvoicePayment -> Bool
paymentHolds InvoicePayment {ipAmount, ipCryptoPaid, ipPaidInFull} =
  maybe False (\(CurrencyAmount a) -> a > 0) ipAmount || ipCryptoPaid /= Nothing || ipPaidInFull

data InvoicePayment = InvoicePayment
  { ipAmount :: Maybe CurrencyAmount,
    ipCryptoPaid :: Maybe Text,
    ipCryptoDue :: Maybe Text,
    ipPaidInFull :: Bool,
    ipStatus :: Text,
    ipUpdatedAt :: UTCTime,
    ipConfirmed :: Confirmed,
    -- | the crypto received in the smallest unit, Nothing for card or when uncounted
    ipUnits :: Maybe Units
  }
  deriving (Eq, Show)

data NewInvoice = NewInvoice
  { niInvoiceId :: InvoiceId,
    niProviderRef :: Text,
    niCodeHash :: ByteString,
    niPriceId :: BadgePriceId,
    niOfferId :: Maybe BadgeOfferId,
    niBadgeType :: BadgeType,
    niMonths :: Word8,
    niPrice :: CurrencyAmount,
    niAmount :: CurrencyAmount,
    niCurrency :: Text,
    niProvider :: PaymentProvider,
    niDestination :: ServicePaymentDestination,
    niExpiresAt :: UTCTime,
    niCreatedAt :: UTCTime
  }

-- | The invoice row of a name order; the registration links it in the same transaction.
data NewNameInvoice = NewNameInvoice
  { nniInvoiceId :: InvoiceId,
    nniProvider :: PaymentProvider,
    nniProviderRef :: Text,
    nniAmount :: CurrencyAmount,
    nniCurrency :: Text,
    nniDestination :: ServicePaymentDestination,
    nniExpiresAt :: UTCTime,
    nniCreatedAt :: UTCTime
  }

data CreateError = CECodeConflict | CERefConflict | CEOther Text
  deriving (Eq, Show)

newtype StoreDecodeError = StoreDecodeError Text
  deriving (Eq, Show)

instance Exception StoreDecodeError

-- | SQLite stores timestamps as text, so `expires_at < ?` compares as strings and only sorts chronologically when every value has the same width.
truncateToSecond :: UTCTime -> UTCTime
truncateToSecond = posixSecondsToUTCTime . fromInteger . truncate . utcTimeToPOSIXSeconds

currentSecond :: IO UTCTime
currentSecond = roundedToUTCTime <$> getSystemSeconds

#if defined(dbPostgres)
mkQuery :: Text -> Query
mkQuery raw = fromString (T.unpack (withPrefix servicePrefix raw))

prefixQuery :: Query -> Query
prefixQuery = mkQuery . safeDecodeUtf8 . fromQuery
#else
mkQuery :: Text -> Query
mkQuery raw = withPrefix servicePrefix (fromString (T.unpack raw))

prefixQuery :: Query -> Query
prefixQuery = withPrefix servicePrefix
#endif

-- Backslash-newline string gaps do not survive CPP, so these queries are joined with <>.
qInsertInvoice :: Query
qInsertInvoice =
  mkQuery $
    "INSERT INTO @invoices "
      <> "(invoice_id, provider, provider_ref, product, price, discount_amount, credit_amount, amount, currency, "
      <> "payment_url, payment_address, payment_crypto_currency, payment_crypto_amount, "
      <> "expires_at, status, created_at, updated_at) "
      <> "VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)"

qInsertBadgeCodeInvoice :: Query
qInsertBadgeCodeInvoice =
  mkQuery $
    "INSERT INTO @badge_code_invoices "
      <> "(invoice_id, badge_code_id, price_id, offer_id, provider_ref, created_at) "
      <> "VALUES (?,?,?,?,?,?)"

qInsertBadgeCode :: Query
qInsertBadgeCode =
  mkQuery $
    "INSERT INTO @badge_codes (code_hash, badge_type, months, code_payment_status, created_at) "
      <> "VALUES (?,?,?,?,?)"

invoiceRowSelect :: Text
invoiceRowSelect =
  "SELECT i.invoice_id, i.provider, i.product, i.provider_ref, "
    <> "i.price, i.amount, i.currency, i.payment_url, i.payment_address, i.payment_crypto_currency, "
    <> "i.payment_crypto_amount, i.expires_at, i.status, i.created_at, "
    <> "p.amount, p.crypto_paid, p.crypto_due, p.paid_in_full, p.status, p.updated_at, p.confirmed_amount, p.confirmed_units, p.received_units, "
    <> "CASE WHEN i.screening_since IS NOT NULL AND (i.screened_at IS NULL OR i.held_for IS NOT NULL) THEN 1 ELSE 0 END "
    <> "FROM @invoices i "
    <> "LEFT JOIN @payments p ON p.invoice_id = i.invoice_id "

qBadgeProduct :: Query
qBadgeProduct =
  mkQuery $
    "SELECT bc.badge_type, bc.months FROM @badge_code_invoices ci "
      <> "JOIN @badge_codes bc ON bc.badge_code_id = ci.badge_code_id "
      <> "WHERE ci.invoice_id = ?"

qNameProduct :: Query
qNameProduct = mkQuery "SELECT registration_id FROM @name_invoices WHERE invoice_id = ?"

qGetInvoice :: Query
qGetInvoice = mkQuery (invoiceRowSelect <> "WHERE i.invoice_id = ?")

qGetInvoiceByProviderRef :: Query
qGetInvoiceByProviderRef = mkQuery (invoiceRowSelect <> "WHERE i.provider_ref = ?")

qUnpaidRefs :: Query
qUnpaidRefs =
  mkQuery $
    "SELECT i.product, i.provider, i.provider_ref FROM @invoices i "
      <> "WHERE i.status <> 'paid' AND i.created_at >= ? "
      -- created_at is whole seconds; the id breaks ties the same way on SQLite and Postgres
      <> "ORDER BY i.created_at, i.invoice_id"

qCodeHashExists :: Query
qCodeHashExists = mkQuery "SELECT 1 FROM @badge_codes WHERE code_hash = ? LIMIT 1"

-- | No payment holding money was read for the invoice whose id is in this column, as paymentHolds reads one.
-- The sweep and the overdue close of a name order must agree on it, so both use this.
unfundedBy :: Text -> Text
unfundedBy invoiceId =
  "AND NOT EXISTS (SELECT 1 FROM @payments p "
    <> ("WHERE p.invoice_id = " <> invoiceId <> " AND (")
    <> "COALESCE(p.amount, 0) > 0 OR p.crypto_paid IS NOT NULL OR p.paid_in_full = 1)) "

unfundedQuery :: Text -> Query
unfundedQuery = mkQuery . (" " <>) . unfundedBy

unfundedOnly :: Text
unfundedOnly = unfundedBy "@invoices.invoice_id"

qOverdueInvoices :: Query
qOverdueInvoices =
  mkQuery $
    "SELECT i.invoice_id, i.product, i.provider, i.provider_ref, i.created_at FROM @invoices i "
      <> "WHERE i.status = 'open' AND i.expires_at < ? "
      <> unfundedBy "i.invoice_id"
      <> "ORDER BY i.created_at"

qOpenInvoiceCounts :: Query
qOpenInvoiceCounts =
  mkQuery $
    "SELECT product, provider, COUNT(*), COALESCE(SUM(CASE WHEN expires_at < ? "
      <> unfundedOnly
      <> "THEN 1 ELSE 0 END), 0) FROM @invoices WHERE status = 'open' GROUP BY product, provider ORDER BY product, provider"

qExpireOverdue :: Query
qExpireOverdue =
  mkQuery $
    "UPDATE @invoices SET status = 'expired', updated_at = ? "
      <> "WHERE status = 'open' AND expires_at < ? AND invoice_id = ? "
      <> unfundedOnly

qCodeHashForInvoice :: Query
qCodeHashForInvoice =
  mkQuery $
    "SELECT bc.code_hash FROM @badge_code_invoices ci "
      <> "JOIN @badge_codes bc ON bc.badge_code_id = ci.badge_code_id "
      <> "WHERE ci.invoice_id = ?"

-- | SQLite's two-argument MAX is GREATEST in Postgres, where MAX is an aggregate.
largerOf :: Text
#if defined(dbPostgres)
largerOf = "GREATEST"
#else
largerOf = "MAX"
#endif

-- Once a row is settled it stays settled, so a later pending update cannot overwrite it. The confirmed figures and the received and
-- invoiced units only rise, so a settled sum that falls (a payment turned invalid, a reorg) leaves them; the invoice's rate is written once.
qUpsertPayment :: Query
qUpsertPayment =
  mkQuery $
    "INSERT INTO @payments "
      <> "(payment_id, invoice_id, provider, provider_ref, amount, currency, crypto_paid, crypto_due, paid_in_full, status, "
      <> "received_units, invoiced_units, confirmed_amount, confirmed_units, invoice_rate, created_at, updated_at) "
      <> "VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?) "
      <> "ON CONFLICT (payment_id) DO UPDATE SET "
      <> "amount = "
      <> largerOf
      <> "(COALESCE(@payments.amount, 0), excluded.amount), "
      <> "received_units = "
      <> largerOfNullable "received_units"
      <> ", invoiced_units = "
      <> largerOfNullable "invoiced_units"
      <> ", confirmed_amount = "
      <> largerOf
      <> "(@payments.confirmed_amount, excluded.confirmed_amount), "
      <> "confirmed_units = "
      <> largerOfNullable "confirmed_units"
      <> ", invoice_rate = COALESCE(@payments.invoice_rate, excluded.invoice_rate), "
      <> "crypto_paid = CASE WHEN excluded.amount > COALESCE(@payments.amount, 0) OR @payments.crypto_paid IS NULL "
      <> "THEN excluded.crypto_paid ELSE @payments.crypto_paid END, "
      <> "crypto_due = COALESCE(excluded.crypto_due, @payments.crypto_due), "
      <> "paid_in_full = "
      <> largerOf
      <> "(@payments.paid_in_full, excluded.paid_in_full), "
      <> "status = CASE WHEN "
      <> alreadySettled
      <> " THEN @payments.status ELSE excluded.status END, "
      <> "updated_at = CASE WHEN "
      <> alreadySettled
      <> " THEN @payments.updated_at ELSE excluded.updated_at END"
  where
    alreadySettled = "@payments.status = '" <> paymentStatusText PSSettled <> "'"
    -- SQLite's MAX of a NULL is NULL, so each side falls back to the other
    largerOfNullable column = largerOf <> "(COALESCE(@payments." <> column <> ", excluded." <> column <> "), COALESCE(excluded." <> column <> ", @payments." <> column <> "))"

qLockInvoice :: Query
qLockInvoice = mkQuery "UPDATE @invoices SET updated_at = ? WHERE invoice_id = ?"

qUpdateInvoiceStatus :: Query
qUpdateInvoiceStatus =
  mkQuery "UPDATE @invoices SET status = ?, updated_at = ? WHERE invoice_id = ? AND status = ?"

qMarkCodePaid :: Query
qMarkCodePaid =
  mkQuery $
    "UPDATE @badge_codes SET code_payment_status = ?, expires_at = ? "
      <> "WHERE code_hash = ? AND code_payment_status = ?"

qBadgePrices :: Query
qBadgePrices =
  mkQuery $
    "SELECT price_id, badge_type, month_price, currency, status, created_at "
      <> "FROM @badge_prices WHERE status <> 'disabled'"

qBadgeOffers :: Query
qBadgeOffers =
  mkQuery $
    "SELECT offer_id, price_id, months, free_months, discount, status, created_at "
      <> "FROM @badge_offers WHERE status <> 'disabled'"

qSeedBadgePrice :: Query
qSeedBadgePrice =
  mkQuery $
    "INSERT INTO @badge_prices (price_id, badge_type, month_price, currency, status, created_at) "
      <> "VALUES (?,?,?,?,?,?) ON CONFLICT (price_id) DO NOTHING"

qSeedBadgeOffer :: Query
qSeedBadgeOffer =
  mkQuery $
    "INSERT INTO @badge_offers (offer_id, price_id, months, free_months, discount, status, created_at) "
      <> "VALUES (?,?,?,?,?,?,?) ON CONFLICT (offer_id) DO NOTHING"

itemStatusText :: BadgeItemStatus -> Text
itemStatusText BISActive = "active"
itemStatusText BISDeprecated = "deprecated"
itemStatusText BISDisabled = "disabled"

textToItemStatus :: Text -> Maybe BadgeItemStatus
textToItemStatus "active" = Just BISActive
textToItemStatus "deprecated" = Just BISDeprecated
textToItemStatus "disabled" = Just BISDisabled
textToItemStatus _ = Nothing

paymentStatusText :: PaymentStatus -> Text
paymentStatusText = \case
  PSPending -> "pending"
  PSSettled -> "settled"
  PSFailed _ -> "failed"

decodeDiscount :: Maybe Word8 -> Maybe Word8 -> Maybe OfferDiscount
decodeDiscount (Just f) _ = Just (ODFreeMonths f)
decodeDiscount Nothing (Just d) = Just (ODDiscount d)
decodeDiscount Nothing Nothing = Nothing

discountCols :: OfferDiscount -> (Maybe Word32, Maybe Word32)
discountCols (ODFreeMonths f) = (Just (fromIntegral f), Nothing)
discountCols (ODDiscount d) = (Nothing, Just (fromIntegral d))

mkDestination :: Maybe Text -> Maybe Text -> Maybe CryptoCurrency -> Maybe Text -> Maybe ServicePaymentDestination
mkDestination (Just url) _ _ _ = Just (SPDCard CPStripe url)
mkDestination Nothing (Just addr) (Just cur) (Just amt) = Just (SPDCrypto cur addr amt)
mkDestination _ _ _ _ = Nothing

destinationCols :: ServicePaymentDestination -> (Maybe Text, Maybe Text, Maybe CryptoCurrency, Maybe Text)
destinationCols (SPDCard _ url) = (Just url, Nothing, Nothing, Nothing)
destinationCols (SPDCrypto cur addr amt) = (Nothing, Just addr, Just cur, Just amt)

note :: Text -> Maybe a -> Either Text a
note ctx = maybe (Left ctx) Right

type InvoiceCols =
  (Text, Text, InvoiceKind, Text)
    :. (Word32, Word32, Text, Maybe Text, Maybe Text, Maybe CryptoCurrency)
    :. (Maybe Text, UTCTime, InvoiceStatus, UTCTime)
    :. (Maybe Word32, Maybe Text, Maybe Text, Maybe Int, Maybe Text, Maybe UTCTime, Maybe Word32, Maybe Int64)
    :. (Maybe Int64, Int)

mkInvoiceRow :: Maybe InvoiceProduct -> InvoiceCols -> Either Text InvoiceRow
mkInvoiceRow
  product_
  ( (invId, providerTxt, _, providerRef)
      :. (price, amount, currency, url, addr, cryptoCur)
      :. (cryptoAmt, expiresAt, status, createdAt)
      :. (pAmount, pCryptoPaid, pCryptoDue, pPaidInFull, pStatus, pUpdatedAt, pConfirmedAmount, pConfirmedUnits)
      :. (pUnits, screening)
    ) = do
    provider <- note "invoices.provider" (textDecode providerTxt)
    invoiceProduct <- note ("invoice product: " <> invId) product_
    destination <- note "invoice payment destination" (mkDestination url addr cryptoCur cryptoAmt)
    pure
      InvoiceRow
        { irInvoiceId = InvoiceId invId,
          irProvider = provider,
          irProviderRef = providerRef,
          irProduct = invoiceProduct,
          irPrice = CurrencyAmount price,
          irAmount = CurrencyAmount amount,
          irCurrency = currency,
          irDestination = destination,
          irExpiresAt = expiresAt,
          irStatus = status,
          irCreatedAt = createdAt,
          irPayment = mkPayment pAmount pCryptoPaid pCryptoDue pPaidInFull pStatus pUpdatedAt pConfirmedAmount pConfirmedUnits pUnits,
          irScreening = screening == 1
        }

mkPayment :: Maybe Word32 -> Maybe Text -> Maybe Text -> Maybe Int -> Maybe Text -> Maybe UTCTime -> Maybe Word32 -> Maybe Int64 -> Maybe Int64 -> Maybe InvoicePayment
mkPayment amt cryptoPaid cryptoDue paidInFull status updatedAt confirmedAmount confirmedUnits units =
  InvoicePayment (CurrencyAmount <$> amt) cryptoPaid cryptoDue (paidInFull == Just 1)
    <$> status
    <*> updatedAt
    <*> ((\cents -> Confirmed {cfCents = CurrencyAmount cents, cfUnits = confirmedUnits}) <$> confirmedAmount)
    <*> pure units

selectInvoiceRow :: DB.Connection -> Query -> Text -> IO (Maybe InvoiceRow)
selectInvoiceRow db q param =
  DB.query db q (Only param) >>= \case
    [] -> pure Nothing
    row@((invId, _, kind, _) :. _) : _ -> do
      product_ <- readInvoiceProduct db kind invId
      Just <$> either (E.throwIO . StoreDecodeError) pure (mkInvoiceRow product_ row)

readInvoiceProduct :: DB.Connection -> InvoiceKind -> Text -> IO (Maybe InvoiceProduct)
readInvoiceProduct db kind invId = case kind of
  IKBadge -> listToMaybe . map (\(badgeType, months) -> IPBadge badgeType (fromIntegral (months :: Word32))) <$> DB.query db qBadgeProduct (Only invId)
  IKName -> listToMaybe . map (IPName . RegistrationId . fromOnly) <$> DB.query db qNameProduct (Only invId)

type BadgePriceCols = (Text, BadgeType, Word32, Text, Text, UTCTime)

mkBadgePrice :: BadgePriceCols -> Either Text BadgePrice
mkBadgePrice (priceId, badgeType, monthPrice, currency, statusTxt, createdAt) = do
  status <- note "badge_prices.status" (textToItemStatus statusTxt)
  pure
    BadgePrice
      { priceId = BadgePriceId priceId,
        badgeType,
        monthPrice = CurrencyAmount monthPrice,
        currency,
        status,
        createdAt
      }

type BadgeOfferCols = (Text, Maybe Text, Word32, Maybe Word32, Maybe Word32, Text, UTCTime)

mkBadgeOffer :: BadgeOfferCols -> Either Text BadgeOffer
mkBadgeOffer (offerId, priceId, months, freeMonths, discountPct, statusTxt, createdAt) = do
  status <- note "badge_offers.status" (textToItemStatus statusTxt)
  discount <- note "badge_offers discount" (decodeDiscount (fromIntegral <$> freeMonths) (fromIntegral <$> discountPct))
  pure
    BadgeOffer
      { offerId = BadgeOfferId offerId,
        priceId = BadgePriceId <$> priceId,
        months = fromIntegral months,
        discount,
        status,
        createdAt
      }

createInvoiceRows :: DBStore -> NewInvoice -> IO (Either CreateError ())
createInvoiceRows st ni =
  (Right <$> withTransaction st (`insertInvoiceRows` ni))
    `E.catch` (pure . Left . classifyCreateError)

insertInvoiceRows :: DB.Connection -> NewInvoice -> IO ()
insertInvoiceRows db NewInvoice {..} = do
  let InvoiceId invId = niInvoiceId
      CurrencyAmount price = niPrice
      CurrencyAmount amount = niAmount
      createdAt = truncateToSecond niCreatedAt
      BadgePriceId priceId = niPriceId
      offerId = (\(BadgeOfferId o) -> o) <$> niOfferId
      months = fromIntegral niMonths :: Word32
  insertInvoiceRow db niInvoiceId niProvider niProviderRef IKBadge price amount niCurrency niDestination niExpiresAt createdAt
  DB.execute
    db
    qInsertBadgeCode
    (DB.Binary niCodeHash, niBadgeType, months, textEncode CPSUnpaid, createdAt)
  badgeCodeId <- insertedRowId db
  DB.execute
    db
    qInsertBadgeCodeInvoice
    (invId, badgeCodeId, priceId, offerId, niProviderRef, createdAt)

-- | A name is sold at its chain price, with no discount.
insertNameInvoice :: DB.Connection -> NewNameInvoice -> IO ()
insertNameInvoice db NewNameInvoice {..} =
  insertInvoiceRow db nniInvoiceId nniProvider nniProviderRef IKName amount amount nniCurrency nniDestination nniExpiresAt nniCreatedAt
  where
    CurrencyAmount amount = nniAmount

insertInvoiceRow :: DB.Connection -> InvoiceId -> PaymentProvider -> Text -> InvoiceKind -> Word32 -> Word32 -> Text -> ServicePaymentDestination -> UTCTime -> UTCTime -> IO ()
insertInvoiceRow db (InvoiceId invId) provider providerRef kind price amount currency destination expiresAt' createdAt' =
  DB.execute
    db
    qInsertInvoice
    ( (invId, textEncode provider, providerRef, kind, price, price - amount, Nothing :: Maybe Word32, amount, currency)
        :. (url, addr, cryptoCur, cryptoAmt, truncateToSecond expiresAt', ISOpen, createdAt, createdAt)
    )
  where
    (url, addr, cryptoCur, cryptoAmt) = destinationCols destination
    createdAt = truncateToSecond createdAt'

#if defined(dbPostgres)
classifyCreateError :: DB.SQLError -> CreateError
classifyCreateError e = case constraintViolation e of
  Just (UniqueViolation name)
    | "code_hash" `T.isInfixOf` nameText -> CECodeConflict
    | "provider_ref" `T.isInfixOf` nameText -> CERefConflict
    | otherwise -> CEOther (tshow e)
    where
      nameText = safeDecodeUtf8 name
  _ -> CEOther (tshow e)
#else
classifyCreateError :: DB.SQLError -> CreateError
classifyCreateError e
  | SQL.sqlError e == SQL.ErrorConstraint =
      if "code_hash" `T.isInfixOf` details
        then CECodeConflict
        else
          if "provider_ref" `T.isInfixOf` details
            then CERefConflict
            else CEOther details
  | otherwise = CEOther (tshow e)
  where
    details = SQL.sqlErrorDetails e
#endif

getInvoice :: DBStore -> InvoiceId -> IO (Maybe InvoiceRow)
getInvoice st (InvoiceId invId) = withTransaction st $ \db -> selectInvoiceRow db qGetInvoice invId

getInvoiceByProviderRef :: DBStore -> Text -> IO (Maybe InvoiceRow)
getInvoiceByProviderRef st ref = withTransaction st $ \db -> selectInvoiceRow db qGetInvoiceByProviderRef ref

unpaidRefs :: DBStore -> UTCTime -> IO ([(Text, Text)], [((InvoiceKind, PaymentProvider), Text)])
unpaidRefs st since = partitionEithers . map unpaidRef <$> withConnection st (\db -> DB.query db qUnpaidRefs (Only since))
  where
    unpaidRef (kind, providerTxt, ref) = maybe (Left (providerTxt, ref)) (\provider -> Right ((kind, provider), ref)) (textDecode providerTxt)

codeHashExists :: DBStore -> ByteString -> IO Bool
codeHashExists st codeHash = withConnection st $ \db ->
  not . null <$> (DB.query db qCodeHashExists (Only (DB.Binary codeHash)) :: IO [Only Int])

data OverdueInvoice = OverdueInvoice
  { oiInvoiceId :: InvoiceId,
    oiKind :: InvoiceKind,
    oiProvider :: PaymentProvider,
    oiProviderRef :: Text,
    oiCreatedAt :: UTCTime
  }
  deriving (Eq, Show)

overdueInvoices :: DBStore -> UTCTime -> IO [OverdueInvoice]
overdueInvoices st cutoff = do
  rows <- withConnection st $ \db -> DB.query db qOverdueInvoices (Only (truncateToSecond cutoff))
  catMaybes <$> mapM toOverdue rows
  where
    toOverdue (i, oiKind, providerTxt, oiProviderRef, oiCreatedAt) = case textDecode providerTxt of
      Just oiProvider -> pure $ Just OverdueInvoice {oiInvoiceId = InvoiceId i, oiKind, oiProvider, oiProviderRef, oiCreatedAt}
      Nothing -> do
        logError ("store: overdue invoice " <> oiProviderRef <> " names provider " <> providerTxt <> ", which this build does not know, so it is left open")
        pure Nothing

-- | Open invoices by product and provider, each with how many of them the sweep would expire at this cutoff.
openInvoiceCounts :: DB.Connection -> UTCTime -> IO [(InvoiceKind, PaymentProvider, Int, Int)]
openInvoiceCounts db cutoff = DB.query db qOpenInvoiceCounts (Only (truncateToSecond cutoff))

-- | Expires the invoice if it is still open, has received no money, and is past the cutoff.
expireOverdueInvoice :: DB.Connection -> UTCTime -> InvoiceId -> IO Bool
expireOverdueInvoice db cutoff' (InvoiceId i) = (> 0) <$> executeChanging db qExpireOverdue (cutoff, cutoff, i)
  where
    cutoff = truncateToSecond cutoff'

readCatalogRows :: DBStore -> IO ([BadgePrice], [BadgeOffer])
readCatalogRows st = withConnection st $ \db -> do
  priceRows <- DB.query_ db qBadgePrices
  offerRows <- DB.query_ db qBadgeOffers
  prices <- either (E.throwIO . StoreDecodeError) pure (traverse mkBadgePrice priceRows)
  offers <- either (E.throwIO . StoreDecodeError) pure (traverse mkBadgeOffer offerRows)
  pure (prices, offers)

seedCatalog :: DBStore -> [BadgePrice] -> [BadgeOffer] -> IO (Int, Int)
seedCatalog st prices offers = withTransaction st $ \db -> do
  seededPrices <- sum <$> mapM (seedPrice db) prices
  seededOffers <- sum <$> mapM (seedOffer db) offers
  pure (seededPrices, seededOffers)
  where
    seedPrice db BadgePrice {priceId = BadgePriceId pId, badgeType = bType, monthPrice = CurrencyAmount mPrice, currency = cur, status = pStatus, createdAt = at} =
      executeChanging db qSeedBadgePrice (pId, bType, mPrice, cur, itemStatusText pStatus, truncateToSecond at)
    seedOffer db BadgeOffer {offerId = BadgeOfferId oId, priceId = oPriceId, months = mMonths, discount = disc, status = oStatus, createdAt = at} =
      let (freeMonths, discountPct) = discountCols disc
       in executeChanging
            db
            qSeedBadgeOffer
            ( oId,
              (\(BadgePriceId p) -> p) <$> oPriceId,
              fromIntegral mMonths :: Word32,
              freeMonths,
              discountPct,
              itemStatusText oStatus,
              truncateToSecond at
            )

executeChanging :: ToRow q => DB.Connection -> Query -> q -> IO Int
#if defined(dbPostgres)
executeChanging db q params = fromIntegral <$> PSQL.execute db q params
#else
executeChanging db q params = DB.execute db q params >> SQL.changes (DB.conn db)
#endif

settlementInvoice :: DB.Connection -> InvoiceId -> IO (Maybe InvoiceRow)
settlementInvoice db (InvoiceId invId) = selectInvoiceRow db qGetInvoice invId

settlementCodeHash :: DB.Connection -> InvoiceId -> IO (Maybe ByteString)
settlementCodeHash db (InvoiceId invId) = do
  rows <- DB.query db qCodeHashForInvoice (Only invId) :: IO [Only (Maybe (DB.Binary ByteString))]
  pure $ case rows of
    (Only codeHash : _) -> DB.fromBinary <$> codeHash
    [] -> Nothing

upsertPayment :: DB.Connection -> InvoiceRow -> PaymentStatus -> Received -> Bool -> UTCTime -> IO ()
upsertPayment db InvoiceRow {irInvoiceId, irProvider, irProviderRef, irCurrency} status received paidInFull at' =
  DB.execute
    db
    qUpsertPayment
    ( (invId, invId, textEncode irProvider, irProviderRef, amount)
        :. (irCurrency, crypto, due, if paidInFull then 1 :: Int else 0, paymentStatusText status)
        :. (units, invoicedUnits, confirmedCents, cfUnits, rate, at, at)
    )
  where
    InvoiceId invId = irInvoiceId
    CurrencyAmount amount = receivedAmount received
    Confirmed {cfCents = CurrencyAmount confirmedCents, cfUnits} = receivedConfirmed received
    (crypto, due, units, invoicedUnits, rate) = case received of
      RCard {} -> (Nothing, Nothing, Nothing, Nothing, Nothing)
      RCrypto CryptoReceived {crPaid, crDue, crUnits, crInvoicedUnits, crRate} -> (crPaid, crDue, crUnits, crInvoicedUnits, Just crRate)
    at = truncateToSecond at'

-- | Takes the invoice row's lock for the rest of the transaction; SQLite's transactions hold the whole database already.
lockInvoice :: DB.Connection -> InvoiceId -> UTCTime -> IO ()
lockInvoice db (InvoiceId invId) at = DB.execute db qLockInvoice (truncateToSecond at, invId)

updateInvoiceStatus :: DB.Connection -> InvoiceId -> InvoiceStatus -> InvoiceStatus -> UTCTime -> IO Bool
updateInvoiceStatus db (InvoiceId invId) observed new at =
  (> 0) <$> executeChanging db qUpdateInvoiceStatus (new, truncateToSecond at, invId, observed)

setScreeningSince :: DB.Connection -> InvoiceId -> UTCTime -> IO ()
setScreeningSince db (InvoiceId invId) now =
  DB.execute db (mkQuery "UPDATE @invoices SET screening_since = ? WHERE invoice_id = ? AND screening_since IS NULL") (truncateToSecond now, invId)

screeningInvoices :: DBStore -> IO [(InvoiceId, InvoiceKind, PaymentProvider, Text, UTCTime, UTCTime)]
screeningInvoices st = do
  rows <- withConnection st $ \db -> DB.query_ db qScreeningInvoices
  pure [(InvoiceId i, kind, p, ref, createdAt, since) | (i, kind, providerTxt, ref, createdAt, since) <- rows, Just p <- [textDecode providerTxt]]

qScreeningInvoices :: Query
qScreeningInvoices =
  mkQuery "SELECT invoice_id, product, provider, provider_ref, created_at, screening_since FROM @invoices WHERE screening_since IS NOT NULL AND screened_at IS NULL ORDER BY screening_since, invoice_id"

invoiceScreening :: DB.Connection -> InvoiceId -> IO Bool
invoiceScreening db (InvoiceId invId) =
  not . null
    <$> ( DB.query db (mkQuery "SELECT 1 FROM @invoices WHERE invoice_id = ? AND screening_since IS NOT NULL AND (screened_at IS NULL OR held_for IS NOT NULL)") (Only invId) ::
            IO [Only Int]
        )

recordScreening :: DB.Connection -> InvoiceId -> Maybe UTCTime -> Maybe Text -> UTCTime -> IO Bool
recordScreening db (InvoiceId invId) listsAt heldFor now =
  (> 0)
    <$> executeChanging
      db
      (mkQuery "UPDATE @invoices SET screened_at = ?, sanctions_read_at = ?, held_for = ? WHERE invoice_id = ? AND screening_since IS NOT NULL AND screened_at IS NULL")
      (truncateToSecond now, listsAt, heldFor, invId)

markPayersDue :: DB.Connection -> InvoiceId -> UTCTime -> IO ()
markPayersDue db (InvoiceId invId) now =
  DB.execute db (mkQuery "UPDATE @invoices SET payers_due_since = ? WHERE invoice_id = ? AND payers_due_since IS NULL AND screening_since IS NULL") (truncateToSecond now, invId)

payersDueInvoices :: DBStore -> IO [(InvoiceId, InvoiceKind, PaymentProvider, Text, UTCTime)]
payersDueInvoices st = do
  rows <- withConnection st $ \db -> DB.query_ db qPayersDueInvoices
  pure [(InvoiceId i, kind, p, ref, createdAt) | (i, kind, providerTxt, ref, createdAt) <- rows, Just p <- [textDecode providerTxt]]

qPayersDueInvoices :: Query
qPayersDueInvoices =
  mkQuery "SELECT invoice_id, product, provider, provider_ref, created_at FROM @invoices WHERE payers_due_since IS NOT NULL ORDER BY payers_due_since, invoice_id"

recordPayerCheck :: DB.Connection -> InvoiceId -> Maybe UTCTime -> UTCTime -> IO ()
recordPayerCheck db (InvoiceId invId) listsAt now =
  DB.execute
    db
    (mkQuery "UPDATE @invoices SET screened_at = ?, sanctions_read_at = ?, payers_due_since = NULL WHERE invoice_id = ? AND payers_due_since IS NOT NULL")
    (truncateToSecond now, listsAt, invId)

claimReport :: DB.Connection -> Text -> Text -> Text -> UTCTime -> IO Bool
claimReport db subject address entries now = do
  prior <- listToMaybe . map fromOnly <$> DB.query db (mkQuery "SELECT entries FROM @screening_reports WHERE subject = ? AND address = ?") (subject, address)
  if prior == Just entries
    then pure False
    else True <$ DB.execute db qClaimReport (subject, address, entries, truncateToSecond now)

qClaimReport :: Query
qClaimReport =
  mkQuery $
    "INSERT INTO @screening_reports (subject, address, entries, reported_at) VALUES (?,?,?,?) "
      <> "ON CONFLICT (subject, address) DO UPDATE SET entries = excluded.entries, reported_at = excluded.reported_at"

markCodePaid :: DB.Connection -> ByteString -> UTCTime -> IO ()
markCodePaid db codeHash expiresAt =
  DB.execute
    db
    qMarkCodePaid
    (textEncode CPSPaid, truncateToSecond expiresAt, DB.Binary codeHash, textEncode CPSUnpaid)

newInvoiceId :: IO InvoiceId
newInvoiceId = InvoiceId . safeDecodeUtf8 . BC8.filter (/= '=') . B64U.encode <$> getRandomBytes 16
