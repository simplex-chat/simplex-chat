{-# LANGUAGE CPP #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

module StoreService.Store
  ( IssuedCode (..),
    KeyRedemption (..),
    KeyPurchase (..),
    FundingCredit (..),
    CreditedPurchase (..),
    NewCodePurchase (..),
    NewStorePurchase (..),
    ServicePurchase (..),
    ManagedGroup (..),
    getManagedGroup,
    insertManagedGroup,
    clearCodeGroupItems,
    markOwnerBootstrapped,
    getBadgeCode,
    getCodePurchaseForKey,
    getStorePaymentCredit,
    purchaseKeyExists,
    getPurchaseByKey,
    setPurchaseBadgeType,
    lockedLedgerTip,
    getLedgerTip,
    getLedgerEntryId,
    getLedgerEntries,
    getCurrentIssuance,
    appendLedgerPlan,
    createCodePurchase,
    createStorePurchase,
    PaymentRebind (..),
    rebindStorePayment,
    getMovedFromExpiry,
    PurchaseSubscription (..),
    getPurchaseSubscription,
    stampSubscriptionCheck,
    setSubscriptionState,
    getSubscriptionCharge,
    insertSubscriptionCharge,
    insertBadgeCode,
    setCodeGroupItem,
    CodeTracker (..),
    getCodeTracker,
    getEditableTrackers,
    RevokeResult (..),
    revokeCode,
    BadgeCounts (..),
    badgeCounts,
    SaleKind (..),
    RefundKind (..),
    NameRefundSource (..),
    Booking (..),
    sales,
    refunds,
  )
where

import StoreService.Store.Invoices (InvoiceKind (..), executeChanging, paymentStatusText)
import StoreService.StoreReceipts (StoreCharge (..), SubscriptionRef (..))
import qualified Data.Aeson as J
import Data.ByteString.Char8 (ByteString)
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.Int (Int64)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Simplex.Chat.Badges (BadgeCredential, BadgeMasterKey (..), BadgeType)
import Simplex.Chat.Badges.Ledger
import Simplex.Chat.StoreService (StatementCreditType (..), StatementDebitType (..), StatementEntry (..), StatementEntryType (..), SubscriptionState)
import Simplex.Chat.Badges.Types (BadgeCodePaymentStatus (..), BadgePurchaseStatus (..))
import Simplex.Chat.PaymentService.Types (CurrencyAmount (..), InvoiceId (..), PaymentProvider (..), PaymentStatus (..))
import Simplex.Chat.Store.Shared (insertedRowId)
import Simplex.Messaging.Agent.Store.DB (Binary (..), BoolInt (..), FromField (..), ToField (..), fromTextField_)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Encoding.String (TextEncoding (..))
import Simplex.Messaging.Util (maybeFirstRow, maybeFirstRow')

#if defined(dbPostgres)
import Database.PostgreSQL.Simple (Only (..), (:.) (..))
import Database.PostgreSQL.Simple.SqlQQ (sql)
#else
import Database.SQLite.Simple (Only (..), (:.) (..))
import Database.SQLite.Simple.QQ (sql)
#endif

data IssuedCode = IssuedCode
  { badgeCodeId :: Int64,
    badgeType :: BadgeType,
    months :: Int,
    paymentStatus :: BadgeCodePaymentStatus,
    revokedAt :: Maybe UTCTime,
    expiresAt :: Maybe UTCTime,
    redeemLimit :: Int,
    redeemCount :: Int
  }

data KeyRedemption
  = KeyUnredeemed
  | KeyRedeemed KeyPurchase
  | KeyRedeemedUnreadable

data KeyPurchase = KeyPurchase
  { badgePurchaseId :: Int64,
    credential :: BadgeCredential
  }

data FundingCredit
  = Uncredited
  | Credited CreditedPurchase
  | CreditedUnreadable

data CreditedPurchase = CreditedPurchase
  { badgePurchaseId :: Int64,
    purchaseKey :: C.PublicKeyEd25519,
    credential :: BadgeCredential,
    subscription :: Maybe SubscriptionState
  }

data NewCodePurchase = NewCodePurchase
  { badgeCodeId :: Int64,
    purchaseKey :: C.PublicKeyEd25519,
    masterKey :: BadgeMasterKey,
    badgeType :: BadgeType
  }

data NewStorePurchase = NewStorePurchase
  { paymentId :: Text,
    provider :: PaymentProvider,
    providerRef :: Text,
    paid :: Maybe (CurrencyAmount, Text),
    purchaseKey :: C.PublicKeyEd25519,
    masterKey :: BadgeMasterKey,
    badgeType :: BadgeType,
    subscriptionState :: Maybe SubscriptionState,
    providerToken :: Maybe Text -- Play's token of a subscription, which every renewal check asks by; never logged or returned
  }

data ServicePurchase = ServicePurchase
  { badgePurchaseId :: Int64,
    masterKey :: BadgeMasterKey,
    badgeType :: BadgeType
  }

data ManagedGroup = ManagedGroup
  { mgGroupId :: Int64,
    mgGroupLink :: Text,
    mgOwnerBootstrapped :: Bool
  }
  deriving (Eq)

-- The join link is a bearer secret, so it is left out.
instance Show ManagedGroup where
  show ManagedGroup {mgGroupId, mgOwnerBootstrapped} = "managed group " <> show mgGroupId <> ", owner set up: " <> show mgOwnerBootstrapped

getManagedGroup :: DB.Connection -> IO (Maybe ManagedGroup)
getManagedGroup db =
  maybeFirstRow toGroup $
    DB.query_ db "SELECT group_id, group_link, owner_bootstrapped FROM sx_badge_service_group LIMIT 1"
  where
    toGroup (mgGroupId, mgGroupLink, BI mgOwnerBootstrapped) = ManagedGroup {mgGroupId, mgGroupLink, mgOwnerBootstrapped}

-- getManagedGroup reads with no ordering, so a second row would change which group is used.
insertManagedGroup :: DB.Connection -> Int64 -> Text -> UTCTime -> IO ()
insertManagedGroup db gid link now =
  DB.execute
    db
    [sql|
      INSERT INTO sx_badge_service_group (group_id, group_link, owner_bootstrapped, created_at)
      SELECT ?,?,0,? WHERE NOT EXISTS (SELECT 1 FROM sx_badge_service_group)
    |]
    (gid, link, now)

-- A tracker's item id is only found in the group it was posted to, so a new group starts with none.
clearCodeGroupItems :: DB.Connection -> IO ()
clearCodeGroupItems db =
  DB.execute_ db "UPDATE sx_badge_service_badge_codes SET group_item_id = NULL, group_item_sent_at = NULL WHERE group_item_id IS NOT NULL"

markOwnerBootstrapped :: DB.Connection -> Int64 -> IO Bool
markOwnerBootstrapped db gid =
  (> 0)
    <$> executeChanging
      db
      "UPDATE sx_badge_service_group SET owner_bootstrapped = 1 WHERE group_id = ? AND owner_bootstrapped = 0"
      (Only gid)

getBadgeCode :: DB.Connection -> ByteString -> IO (Maybe IssuedCode)
getBadgeCode db codeHash =
  maybeFirstRow toCode $
    DB.query
      db
      [sql|
        SELECT badge_code_id, badge_type, months, code_payment_status, revoked_at, expires_at, redeem_limit, redeem_count
        FROM sx_badge_service_badge_codes
        WHERE code_hash = ?
      |]
      (Only (Binary codeHash))
  where
    toCode (badgeCodeId, badgeType, months, paymentStatus, revokedAt, expiresAt, redeemLimit, redeemCount) =
      IssuedCode {badgeCodeId, badgeType, months, paymentStatus, revokedAt, expiresAt, redeemLimit, redeemCount}

getCodePurchaseForKey :: DB.Connection -> Int64 -> C.PublicKeyEd25519 -> IO KeyRedemption
getCodePurchaseForKey db badgeCodeId key =
  maybeFirstRow' KeyUnredeemed toRedemption $
    DB.query
      db
      [sql|
        SELECT p.badge_purchase_id, i.credential
        FROM sx_badge_service_badge_purchases p
        LEFT JOIN sx_badge_service_badge_issuances i ON i.badge_purchase_id = p.badge_purchase_id
        WHERE p.badge_code_id = ? AND p.purchase_key = ?
        ORDER BY i.entry_id DESC, i.period_end DESC
        LIMIT 1
      |]
      (badgeCodeId, key)
  where
    toRedemption (badgePurchaseId, credential_) = case decodeCredential =<< credential_ of
      Just credential -> KeyRedeemed KeyPurchase {badgePurchaseId, credential}
      Nothing -> KeyRedeemedUnreadable

getStorePaymentCredit :: DB.Connection -> PaymentProvider -> Text -> IO FundingCredit
getStorePaymentCredit db provider providerRef =
  maybeFirstRow' Uncredited toCredit $
    DB.query
      db
      [sql|
        SELECT p.badge_purchase_id, p.purchase_key, i.credential, pay.subscription_state
        FROM sx_badge_service_payments pay
        JOIN sx_badge_service_badge_purchases p ON p.payment_id = pay.payment_id
        LEFT JOIN sx_badge_service_badge_issuances i ON i.badge_purchase_id = p.badge_purchase_id
        WHERE pay.provider = ? AND pay.provider_ref = ?
        ORDER BY i.entry_id DESC, i.period_end DESC
        LIMIT 1
      |]
      (textEncode provider, providerRef)
  where
    toCredit (badgePurchaseId, purchaseKey, credential_, state_) = case decodeCredential =<< credential_ of
      Just credential -> Credited CreditedPurchase {badgePurchaseId, purchaseKey, credential, subscription = textDecode =<< state_}
      Nothing -> CreditedUnreadable

decodeCredential :: Binary ByteString -> Maybe BadgeCredential
decodeCredential (Binary bs) = J.decodeStrict' bs

purchaseKeyExists :: DB.Connection -> C.PublicKeyEd25519 -> IO Bool
purchaseKeyExists db key =
  maybeFirstRow' False (\(Only (_ :: Int64)) -> True) $
    DB.query db "SELECT badge_purchase_id FROM sx_badge_service_badge_purchases WHERE purchase_key = ?" (Only key)

getPurchaseByKey :: DB.Connection -> C.PublicKeyEd25519 -> IO (Maybe ServicePurchase)
getPurchaseByKey db key =
  maybeFirstRow toPurchase $
    DB.query
      db
      [sql|
        SELECT badge_purchase_id, master_key, current_badge_type
        FROM sx_badge_service_badge_purchases
        WHERE purchase_key = ?
      |]
      (Only key)
  where
    toPurchase (badgePurchaseId, Binary mk, badgeType) =
      ServicePurchase {badgePurchaseId, masterKey = BadgeMasterKey mk, badgeType}

-- | In the transaction that writes the ledger rows of that tier.
setPurchaseBadgeType :: DB.Connection -> Int64 -> BadgeType -> UTCTime -> IO ()
setPurchaseBadgeType db purchaseId badgeType now =
  DB.execute db "UPDATE sx_badge_service_badge_purchases SET current_badge_type = ?, updated_at = ? WHERE badge_purchase_id = ?" (badgeType, now, purchaseId)

-- | First in a transaction that appends after the tip it returns: the row lock makes concurrent appends to one
-- ledger wait for each other, as Postgres reads at READ COMMITTED.
lockedLedgerTip :: DB.Connection -> Int64 -> UTCTime -> IO (Maybe StatementEntry)
lockedLedgerTip db purchaseId now = do
  DB.execute db "UPDATE sx_badge_service_badge_purchases SET updated_at = ? WHERE badge_purchase_id = ?" (now, purchaseId)
  getLedgerTip db purchaseId

getLedgerTip :: DB.Connection -> Int64 -> IO (Maybe StatementEntry)
getLedgerTip db purchaseId =
  maybeFirstRow' Nothing toEntry $
    DB.query
      db
      [sql|
        SELECT l.entry_uuid, l.change_months, l.balance_months, l.balance_start_ts, l.balance_anchor_ts, l.balance_badge_type,
               l.entry_type, l.entry_credit_type, l.entry_debit_type, l.service_created_at, l.payment_id, pay.invoice_id, l.charge_id,
               fp.purchase_key, tp.purchase_key
        FROM sx_badge_service_badge_ledger l
        LEFT JOIN sx_badge_service_payments pay ON pay.payment_id = l.payment_id
        LEFT JOIN sx_badge_service_badge_purchases fp ON fp.badge_purchase_id = l.from_purchase_id
        LEFT JOIN sx_badge_service_badge_purchases tp ON tp.badge_purchase_id = l.to_purchase_id
        WHERE l.badge_purchase_id = ?
        ORDER BY l.entry_id DESC
        LIMIT 1
      |]
      (Only purchaseId)

getLedgerEntryId :: DB.Connection -> Int64 -> Text -> IO (Maybe Int64)
getLedgerEntryId db purchaseId entryUuid =
  maybeFirstRow fromOnly $
    DB.query
      db
      "SELECT entry_id FROM sx_badge_service_badge_ledger WHERE badge_purchase_id = ? AND entry_uuid = ?"
      (purchaseId, entryUuid)

-- | 0 returns the whole ledger, as entry_id starts at 1.
getLedgerEntries :: DB.Connection -> Int64 -> Int64 -> IO (Maybe [StatementEntry])
getLedgerEntries db purchaseId afterEntryId =
  mapM toEntry
    <$> DB.query
      db
      [sql|
        SELECT l.entry_uuid, l.change_months, l.balance_months, l.balance_start_ts, l.balance_anchor_ts, l.balance_badge_type,
               l.entry_type, l.entry_credit_type, l.entry_debit_type, l.service_created_at, l.payment_id, pay.invoice_id, l.charge_id,
               fp.purchase_key, tp.purchase_key
        FROM sx_badge_service_badge_ledger l
        LEFT JOIN sx_badge_service_payments pay ON pay.payment_id = l.payment_id
        LEFT JOIN sx_badge_service_badge_purchases fp ON fp.badge_purchase_id = l.from_purchase_id
        LEFT JOIN sx_badge_service_badge_purchases tp ON tp.badge_purchase_id = l.to_purchase_id
        WHERE l.badge_purchase_id = ? AND l.entry_id > ?
        ORDER BY l.entry_id
      |]
      (purchaseId, afterEntryId)

toEntry :: (Text, Int, Int, UTCTime, UTCTime, BadgeType, Text, Maybe Text, Maybe Text, UTCTime) :. (Maybe Text, Maybe Text, Maybe Text, Maybe C.PublicKeyEd25519, Maybe C.PublicKeyEd25519) -> Maybe StatementEntry
toEntry ((entryId, changeMonths, balanceMonths, balanceStartTs, balanceAnchorTs, balanceBadgeType, entryType_, credit_, debit_, createdAt) :. (paymentId_, invoiceId_, chargeId_, fromKey_, toKey_)) =
  (\entryType -> StatementEntry {entryId, changeMonths, balanceMonths, balanceStartTs, balanceAnchorTs, balanceBadgeType, wasPausedSince = Nothing, createdAt, entryType})
    <$> entryTypeFromColumns references entryType_ credit_ debit_
  where
    references =
      EntryReferences
        { refPayment = (InvoiceId <$> invoiceId_) <$ paymentId_,
          refChargeId = chargeId_,
          refFromPurchaseKey = fromKey_,
          refToPurchaseKey = toKey_
        }

-- | The newest issuance, and only while it runs: after a tier change the superseded tier's month can end later.
getCurrentIssuance :: DB.Connection -> Int64 -> UTCTime -> IO (Maybe BadgeCredential)
getCurrentIssuance db purchaseId now = do
  rs <-
    DB.query
      db
      [sql|
        SELECT credential, period_end FROM sx_badge_service_badge_issuances
        WHERE badge_purchase_id = ?
        ORDER BY entry_id DESC, period_end DESC
        LIMIT 1
      |]
      (Only purchaseId)
  pure $ case rs of
    [(Binary bs, periodEnd)] | periodEnd > now -> J.decodeStrict' bs
    _ -> Nothing

-- | creditPaymentId_ names the payment behind a payment credit among the rows.
appendLedgerPlan :: DB.Connection -> Int64 -> Maybe Text -> [StatementEntry] -> Maybe (StatementEntry, StatementEntry, BadgeCredential) -> IO ()
appendLedgerPlan db purchaseId creditPaymentId_ rows issuance_ = do
  mapM_ appendRow rows
  case issuance_ of
    Nothing -> pure ()
    Just (previous, issued@StatementEntry {entryId, balanceStartTs = periodEnd, balanceBadgeType, createdAt}, credential) -> do
      rowId <- appendRow issued
      DB.execute
        db
        [sql|
          INSERT INTO sx_badge_service_badge_issuances
            (issuance_id, badge_purchase_id, entry_id, badge_type, period_start, period_end, expiry, credential, created_at)
          VALUES (?,?,?,?,?,?,?,?,?)
        |]
        ( (entryId, purchaseId, rowId, balanceBadgeType)
            :. (balanceStartTs previous, periodEnd, endOfMondayAfter periodEnd, Binary (LB.toStrict $ J.encode credential), createdAt)
        )
  where
    appendRow StatementEntry {entryId, changeMonths, balanceMonths, balanceStartTs, balanceAnchorTs, balanceBadgeType, createdAt, entryType} = do
      let (entryTypeT, creditType, debitType) = entryTypeColumns entryType
          (paymentId_, chargeId_, fromKey_, toKey_) = case entryType of
            SECredit SCPayment {} -> (creditPaymentId_, Nothing, Nothing, Nothing)
            SECredit SCCharge {chargeId} -> (Nothing, Just chargeId, Nothing, Nothing)
            SECredit SCTransferIn {fromPurchaseKey} -> (Nothing, Nothing, Just fromPurchaseKey, Nothing)
            SEDebit SDUpgrade {toPurchaseKey} -> (Nothing, Nothing, Nothing, Just toPurchaseKey)
            SEDebit SDTransferOut {toPurchaseKey} -> (Nothing, Nothing, Nothing, Just toPurchaseKey)
            _ -> (Nothing, Nothing, Nothing, Nothing)
      fromPurchaseId_ <- mapM purchaseIdOf fromKey_
      toPurchaseId_ <- mapM purchaseIdOf toKey_
      DB.execute
        db
        [sql|
          INSERT INTO sx_badge_service_badge_ledger
            (entry_uuid, badge_purchase_id, change_months, balance_months, balance_start_ts, balance_anchor_ts,
             balance_badge_type, service_created_at, created_at, entry_type, entry_credit_type, entry_debit_type, payment_id, charge_id,
             from_purchase_id, to_purchase_id)
          VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)
        |]
        ((entryId, purchaseId, changeMonths, balanceMonths, balanceStartTs, balanceAnchorTs) :. (balanceBadgeType, createdAt, createdAt, entryTypeT, creditType, debitType, paymentId_, chargeId_) :. (fromPurchaseId_, toPurchaseId_))
      insertedRowId db
    -- a row whose reference is lost can never be read back, so the write fails and its transaction rolls back
    purchaseIdOf :: C.PublicKeyEd25519 -> IO Int64
    purchaseIdOf key =
      maybeFirstRow fromOnly (DB.query db "SELECT badge_purchase_id FROM sx_badge_service_badge_purchases WHERE purchase_key = ?" (Only key))
        >>= maybe (fail "badge ledger row names a purchase key with no purchase") pure

-- The claim takes one use before adding the purchase, so a concurrent revoke or redemption waits on this row and sees the new count.
-- Run it in the credential's transaction.
createCodePurchase :: DB.Connection -> NewCodePurchase -> UTCTime -> IO (Maybe Int64)
createCodePurchase db NewCodePurchase {badgeCodeId, purchaseKey, masterKey = BadgeMasterKey mk, badgeType} now = do
  claimed <-
    executeChanging
      db
      "UPDATE sx_badge_service_badge_codes SET redeem_count = redeem_count + 1, redeemed_at = ? WHERE badge_code_id = ? AND redeem_count < redeem_limit AND revoked_at IS NULL"
      (now, badgeCodeId)
  if claimed == 0
    then pure Nothing
    else do
      DB.execute
        db
        [sql|
          INSERT INTO sx_badge_service_badge_purchases
            (purchase_key, master_key, initial_badge_type, current_badge_type, status, badge_code_id, created_at, updated_at)
          VALUES (?,?,?,?,?,?,?,?)
        |]
        (purchaseKey, Binary mk, badgeType, badgeType, PSIssued, badgeCodeId, now, now)
      Just <$> insertedRowId db

-- | In the transaction of the credential rows. The payment's unique (provider, provider_ref) is the
-- claim: a transaction presented twice at once, or under another key, inserts nothing the second time.
createStorePurchase :: DB.Connection -> NewStorePurchase -> UTCTime -> IO (Maybe Int64)
createStorePurchase db NewStorePurchase {paymentId, provider, providerRef, paid, purchaseKey, masterKey = BadgeMasterKey mk, badgeType, subscriptionState, providerToken} now = do
  claimed <-
    executeChanging
      db
      [sql|
        INSERT INTO sx_badge_service_payments
          (payment_id, provider, provider_ref, amount, currency, status, subscription_state, subscription_checked_at, provider_token, created_at, updated_at)
        VALUES (?,?,?,?,?,?,?,?,?,?,?)
        ON CONFLICT (provider, provider_ref) DO NOTHING
      |]
      ( (paymentId, textEncode provider, providerRef, (\(CurrencyAmount a) -> a) . fst <$> paid, snd <$> paid, paymentStatusText PSSettled)
          :. (textEncode <$> subscriptionState, now <$ subscriptionState, providerToken, now, now)
      )
  if claimed == 0
    then pure Nothing
    else do
      DB.execute
        db
        [sql|
          INSERT INTO sx_badge_service_badge_purchases
            (purchase_key, master_key, initial_badge_type, current_badge_type, status, payment_id, created_at, updated_at)
          VALUES (?,?,?,?,?,?,?,?)
        |]
        (purchaseKey, Binary mk, badgeType, badgeType, PSIssued, paymentId, now, now)
      Just <$> insertedRowId db

-- | A payment's move from the purchase holding it to a new purchase under another key. fromRows are the old
-- purchase's rows that end its share, written after the new purchase exists, as they name its key.
data PaymentRebind = PaymentRebind
  { paymentId :: Text,
    fromPurchaseId :: Int64,
    fromTipId :: Text,
    fromRows :: [StatementEntry],
    purchaseKey :: C.PublicKeyEd25519,
    masterKey :: BadgeMasterKey,
    badgeType :: BadgeType
  }

-- | In the transaction of the new purchase's own rows. Writes nothing and returns Nothing when another request
-- moved the payment or the old purchase's ledger since fromTipId was read.
rebindStorePayment :: DB.Connection -> PaymentRebind -> UTCTime -> IO (Maybe Int64)
rebindStorePayment db PaymentRebind {paymentId, fromPurchaseId, fromTipId, fromRows, purchaseKey, masterKey = BadgeMasterKey mk, badgeType} now = do
  tip <- lockedLedgerTip db fromPurchaseId now
  if fmap entryId tip /= Just fromTipId
    then pure Nothing
    else do
      released <-
        executeChanging
          db
          "UPDATE sx_badge_service_badge_purchases SET payment_id = NULL, updated_at = ? WHERE badge_purchase_id = ? AND payment_id = ?"
          (now, fromPurchaseId, paymentId)
      if released == 0
        then pure Nothing
        else do
          DB.execute
            db
            [sql|
              INSERT INTO sx_badge_service_badge_purchases
                (purchase_key, master_key, initial_badge_type, current_badge_type, status, payment_id, created_at, updated_at)
              VALUES (?,?,?,?,?,?,?,?)
            |]
            (purchaseKey, Binary mk, badgeType, badgeType, PSIssued, paymentId, now, now)
          purchaseId <- insertedRowId db
          appendLedgerPlan db fromPurchaseId Nothing fromRows Nothing
          DB.execute db "UPDATE sx_badge_service_payments SET rebound_at = ?, updated_at = ? WHERE payment_id = ?" (now, now, paymentId)
          pure $ Just purchaseId

-- | The latest credential expiry of the purchase the payment last moved from; Nothing if it never moved.
-- Only that purchase's transferOut names the holder, as a payment moves only to a key that held no purchase.
getMovedFromExpiry :: DB.Connection -> Text -> IO (Maybe UTCTime)
getMovedFromExpiry db paymentId =
  maybeFirstRow fromOnly $
    DB.query
      db
      [sql|
        SELECT i.expiry
        FROM sx_badge_service_badge_purchases p
        JOIN sx_badge_service_badge_ledger l ON l.to_purchase_id = p.badge_purchase_id
        JOIN sx_badge_service_badge_issuances i ON i.badge_purchase_id = l.badge_purchase_id
        WHERE p.payment_id = ? AND l.entry_type = 'debit' AND l.entry_debit_type = 'transferOut'
        ORDER BY i.expiry DESC
        LIMIT 1
      |]
      (Only paymentId)

-- | What a renewal asks the store about, for a purchase a subscription funds.
data PurchaseSubscription = PurchaseSubscription
  { paymentId :: Text,
    provider :: PaymentProvider,
    subscriptionRef :: SubscriptionRef,
    storedState :: SubscriptionState,
    checkedAt :: Maybe UTCTime
  }

-- | Nothing for a purchase no subscription funds.
getPurchaseSubscription :: DB.Connection -> Int64 -> IO (Maybe PurchaseSubscription)
getPurchaseSubscription db purchaseId =
  maybeFirstRow' Nothing toSubscription $
    DB.query
      db
      [sql|
        SELECT pay.payment_id, pay.provider, pay.provider_ref, pay.provider_token, pay.subscription_state, pay.subscription_checked_at
        FROM sx_badge_service_badge_purchases p
        JOIN sx_badge_service_payments pay ON pay.payment_id = p.payment_id
        WHERE p.badge_purchase_id = ? AND pay.subscription_state IS NOT NULL
      |]
      (Only purchaseId)
  where
    toSubscription (paymentId, provider_, providerRef, token_, state_, checkedAt) = do
      provider <- textDecode provider_
      subscriptionRef <- case provider of
        PPApple -> Just $ SubscriptionApple providerRef
        PPGoogle -> SubscriptionGoogle <$> token_
        _ -> Nothing
      storedState <- textDecode state_
      Just PurchaseSubscription {paymentId, provider, subscriptionRef, storedState, checkedAt}

-- | Taken before the store is asked, so a check that fails or never returns still holds the next one off.
stampSubscriptionCheck :: DB.Connection -> Text -> UTCTime -> IO ()
stampSubscriptionCheck db paymentId now =
  DB.execute db "UPDATE sx_badge_service_payments SET subscription_checked_at = ?, updated_at = ? WHERE payment_id = ?" (now, now, paymentId)

setSubscriptionState :: DB.Connection -> Text -> SubscriptionState -> UTCTime -> IO ()
setSubscriptionState db paymentId state now =
  DB.execute db "UPDATE sx_badge_service_payments SET subscription_state = ?, updated_at = ? WHERE payment_id = ?" (textEncode state, now, paymentId)

-- | The id a charge was recorded under, and whether a ledger row grants it.
getSubscriptionCharge :: DB.Connection -> Text -> Text -> IO (Maybe (Text, Bool))
getSubscriptionCharge db paymentId chargeRef =
  maybeFirstRow (\(chargeId, granted) -> (chargeId, (granted :: Int) > 0)) $
    DB.query
      db
      [sql|
        SELECT c.charge_id, CASE WHEN EXISTS (SELECT 1 FROM sx_badge_service_badge_ledger l WHERE l.charge_id = c.charge_id) THEN 1 ELSE 0 END
        FROM sx_badge_service_subscription_charges c
        WHERE c.payment_id = ? AND c.provider_charge_ref = ?
      |]
      (paymentId, chargeRef)

-- | A charge the store reports again is recorded once, by its own reference.
insertSubscriptionCharge :: DB.Connection -> Text -> Text -> StoreCharge -> UTCTime -> IO ()
insertSubscriptionCharge db paymentId chargeId StoreCharge {chargeRef, planId, periodStart, periodEnd, chargePaid = paid, revokedAt} now =
  DB.execute
    db
    [sql|
      INSERT INTO sx_badge_service_subscription_charges
        (charge_id, payment_id, provider_charge_ref, plan_id, period_start, period_end, amount, currency, revoked_at, created_at)
      VALUES (?,?,?,?,?,?,?,?,?,?)
      ON CONFLICT (payment_id, provider_charge_ref) DO UPDATE SET revoked_at = excluded.revoked_at
      WHERE sx_badge_service_subscription_charges.revoked_at IS NULL AND excluded.revoked_at IS NOT NULL
    |]
    ((chargeId, paymentId, chargeRef, planId, periodStart, periodEnd) :. ((\(CurrencyAmount a) -> a) . fst <$> paid, snd <$> paid, revokedAt, now))

-- | Revoked and AlreadyRevoked carry the code id, so the caller can retire the code's group tracker,
-- or repair one an earlier revoke left live.
data RevokeResult = Revoked Int64 | AlreadyRevoked Int64 | AlreadyRedeemed | NoSuchCode
  deriving (Eq, Show)

-- | A code with no uses left can't be revoked, because every badge it grants was already given out.
revokeCode :: DB.Connection -> ByteString -> UTCTime -> IO RevokeResult
revokeCode db codeHash now = do
  revoked <-
    executeChanging
      db
      "UPDATE sx_badge_service_badge_codes SET revoked_at = ? WHERE code_hash = ? AND revoked_at IS NULL AND redeem_count < redeem_limit"
      (now, Binary codeHash)
  -- The result is read in the same transaction as the UPDATE, so the row it answers about is the row that changed.
  maybeFirstRow' NoSuchCode (result revoked) $
    DB.query db "SELECT badge_code_id, revoked_at FROM sx_badge_service_badge_codes WHERE code_hash = ?" (Only (Binary codeHash))
  where
    result :: Int -> (Int64, Maybe UTCTime) -> RevokeResult
    result revoked (badgeCodeId, revokedAt)
      | revoked > 0 = Revoked badgeCodeId
      | isJust revokedAt = AlreadyRevoked badgeCodeId
      | otherwise = AlreadyRedeemed

insertBadgeCode :: DB.Connection -> ByteString -> BadgeType -> Int -> BadgeCodePaymentStatus -> Int -> UTCTime -> IO Int64
insertBadgeCode db codeHash badgeType months paymentStatus redeemLimit now = do
  DB.execute
    db
    [sql|
      INSERT INTO sx_badge_service_badge_codes (code_hash, badge_type, months, code_payment_status, redeem_limit, created_at)
      VALUES (?,?,?,?,?,?)
    |]
    (Binary codeHash, badgeType, months, paymentStatus, redeemLimit, now)
  insertedRowId db

setCodeGroupItem :: DB.Connection -> Int64 -> Int64 -> UTCTime -> IO ()
setCodeGroupItem db badgeCodeId itemId sentAt =
  DB.execute
    db
    "UPDATE sx_badge_service_badge_codes SET group_item_id = ?, group_item_sent_at = ? WHERE badge_code_id = ?"
    (itemId, sentAt, badgeCodeId)

data CodeTracker = CodeTracker
  { trackerItemId :: Int64,
    trackerSentAt :: UTCTime,
    redeemLimit :: Int,
    redeemCount :: Int,
    revokedAt :: Maybe UTCTime,
    redeemedAt :: Maybe UTCTime
  }

getCodeTracker :: DB.Connection -> Int64 -> IO (Maybe CodeTracker)
getCodeTracker db badgeCodeId =
  maybeFirstRow toTracker $
    DB.query
      db
      [sql|
        SELECT group_item_id, group_item_sent_at, redeem_limit, redeem_count, revoked_at, redeemed_at
        FROM sx_badge_service_badge_codes
        WHERE badge_code_id = ? AND group_item_id IS NOT NULL AND group_item_sent_at IS NOT NULL
      |]
      (Only badgeCodeId)
  where
    toTracker (trackerItemId, trackerSentAt, redeemLimit, redeemCount, revokedAt, redeemedAt) =
      CodeTracker {trackerItemId, trackerSentAt, redeemLimit, redeemCount, revokedAt, redeemedAt}

getEditableTrackers :: DB.Connection -> UTCTime -> IO [(Int64, Int64)]
getEditableTrackers db sentAfter =
  DB.query
    db
    [sql|
      SELECT badge_code_id, group_item_id
      FROM sx_badge_service_badge_codes
      WHERE group_item_id IS NOT NULL AND group_item_sent_at > ?
      ORDER BY badge_code_id
    |]
    (Only sentAfter)

data BadgeCounts = BadgeCounts
  { bcPurchases :: [(Text, Int)],
    bcSubscriptions :: [(Text, Int)],
    bcOpenCodes :: Int
  }
  deriving (Eq, Show)

-- | Open codes are paid or free, not revoked, not expired, and have redemptions left.
badgeCounts :: DB.Connection -> UTCTime -> IO BadgeCounts
badgeCounts db now = do
  bcPurchases <- DB.query_ db "SELECT status, COUNT(*) FROM sx_badge_service_badge_purchases GROUP BY status ORDER BY status"
  bcSubscriptions <- DB.query_ db "SELECT subscription_state, COUNT(*) FROM sx_badge_service_payments WHERE subscription_state IS NOT NULL GROUP BY subscription_state ORDER BY subscription_state"
  bcOpenCodes <-
    maybeFirstRow' 0 fromOnly $
      DB.query
        db
        [sql|
          SELECT COUNT(*) FROM sx_badge_service_badge_codes
          WHERE code_payment_status IN (?,?) AND redeem_count < redeem_limit AND revoked_at IS NULL AND (expires_at IS NULL OR expires_at > ?)
        |]
        (textEncode CPSPaid, textEncode CPSFree, now)
  pure BadgeCounts {bcPurchases, bcSubscriptions, bcOpenCodes}

data SaleKind = SKNew | SKRenewal
  deriving (Eq, Show)

data RefundKind = RKRefund | RKDispute
  deriving (Eq, Show)

data NameRefundSource = NRBalance | NRCardRefund | NRCardDispute
  deriving (Eq, Show)

instance TextEncoding NameRefundSource where
  textEncode = \case
    NRBalance -> "balance"
    NRCardRefund -> "card_refund"
    NRCardDispute -> "card_dispute"
  textDecode = \case
    "balance" -> Just NRBalance
    "card_refund" -> Just NRCardRefund
    "card_dispute" -> Just NRCardDispute
    _ -> Nothing

instance FromField NameRefundSource where fromField = fromTextField_ textDecode

instance ToField NameRefundSource where toField = toField . textEncode

data Booking k = Booking
  { bookedAt :: UTCTime,
    bookedProduct :: InvoiceKind,
    bookedProvider :: PaymentProvider,
    bookedKind :: k,
    bookedAmount :: Maybe (Int64, Text)
  }
  deriving (Eq, Show)

sales :: DB.Connection -> IO [Booking SaleKind]
sales db = do
  payments <-
    DB.query
      db
      [sql|
        SELECT CASE WHEN p.invoice_id IS NULL THEN p.created_at ELSE p.updated_at END, COALESCE(i.product, ?), p.provider, p.amount, LOWER(p.currency)
        FROM sx_badge_service_payments p
        LEFT JOIN sx_badge_service_invoices i ON i.invoice_id = p.invoice_id
        WHERE p.status = ?
      |]
      (IKBadge, paymentStatusText PSSettled)
  renewals <-
    DB.query
      db
      [sql|
        SELECT c.period_start, ?, p.provider, c.amount, LOWER(c.currency)
        FROM sx_badge_service_subscription_charges c
        JOIN sx_badge_service_payments p ON p.payment_id = c.payment_id
        WHERE c.created_at > p.created_at
      |]
      (Only IKBadge)
  pure $ map (booked SKNew) payments <> map (booked SKRenewal) renewals

refunds :: DB.Connection -> IO [Booking RefundKind]
refunds db = do
  revoked <-
    DB.query
      db
      [sql|
        SELECT c.revoked_at, ?, p.provider, c.amount, LOWER(c.currency)
        FROM sx_badge_service_subscription_charges c
        JOIN sx_badge_service_payments p ON p.payment_id = c.payment_id
        WHERE c.revoked_at IS NOT NULL
      |]
      (Only IKBadge)
  names <-
    DB.query
      db
      [sql|
        SELECT r.created_at, r.source, p.provider, r.cents, LOWER(p.currency)
        FROM sx_badge_service_name_refunds r
        JOIN sx_badge_service_name_invoices ni ON ni.registration_id = r.registration_id
        JOIN sx_badge_service_invoices i ON i.invoice_id = ni.invoice_id
        JOIN sx_badge_service_payments p ON p.invoice_id = ni.invoice_id
        WHERE r.source <> ? OR i.payment_crypto_currency IS NOT NULL
      |]
      (Only NRBalance)
  pure $ map (booked RKRefund) revoked <> map nameRefund names
  where
    nameRefund (at, source, provider, cents, currency_) = booked (refundKind source) (at, IKName, provider, Just cents, currency_)
    refundKind = \case
      NRCardDispute -> RKDispute
      NRBalance -> RKRefund
      NRCardRefund -> RKRefund

booked :: k -> (UTCTime, InvoiceKind, PaymentProvider, Maybe Int64, Maybe Text) -> Booking k
booked bookedKind (bookedAt, bookedProduct, bookedProvider, amount_, currency_) =
  Booking {bookedAt, bookedProduct, bookedProvider, bookedKind, bookedAmount = (,) <$> amount_ <*> currency_}
