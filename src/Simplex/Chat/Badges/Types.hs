{-# LANGUAGE CPP #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Simplex.Chat.Badges.Types
  ( BadgePriceId (..),
    BadgeOfferId (..),
    BadgePlan (..),
    BadgeItemStatus (..),
    OfferDiscount (..),
    BadgePurchaseStatus (..),
    BadgeCodePaymentStatus (..),
    LedgerEntryType (..),
    LedgerCreditType (..),
    LedgerDebitType (..),
    BadgeAlertKind (..),
    StoreServiceErrorCode (..),
    SubscriptionState (..),
    BadgeIssueFailure (..),
    BadgeIssueError (..),
    BadgeFunding (..),
    BadgePurchase (..),
    BadgeLedgerEntry (..),
    BadgeCharge (..),
    BadgeIssuance (..),
    BadgeAlert (..),
    BadgeAlertPrice (..),
    BadgeSubscription (..),
    BadgeState (..),
    OpenStorePurchase (..),
    StoreReceiptOrigin (..),
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson as J
import qualified Data.Aeson.TH as JQ
import qualified Data.Attoparsec.ByteString.Char8 as A
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Data.Time.Clock (UTCTime)
import Data.Word (Word8)
import Simplex.Chat.Badges hiding (BadgePurchase (..))
import Simplex.Chat.PaymentService.Types (InvoiceId, PaymentId)
import Simplex.Chat.Types (BoolDef (..))
import Simplex.Messaging.Agent.Protocol (UserId)
import Simplex.Messaging.Agent.Store.DB (fromTextField_)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Encoding.String
import Simplex.Messaging.Parsers (defaultJSON, dropPrefix, enumJSON, sumTypeJSON, taggedObjectJSON)
import Simplex.Messaging.Util (eitherToMaybe, safeDecodeUtf8)
#if defined(dbPostgres)
import Database.PostgreSQL.Simple.FromField (FromField (..))
import Database.PostgreSQL.Simple.ToField (ToField (..))
#else
import Database.SQLite.Simple.FromField (FromField (..))
import Database.SQLite.Simple.ToField (ToField (..))
#endif

-- confirmed
newtype BadgePriceId = BadgePriceId Text
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- confirmed
newtype BadgeOfferId = BadgeOfferId Text
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- unconfirmed draft
data BadgePlan = BPOneTime | BPMonthly | BPAnnual
  deriving (Eq, Show)

-- confirmed
data BadgeItemStatus = BISActive | BISDeprecated | BISDisabled -- disabled is not sent
  deriving (Eq, Show)

-- confirmed
data OfferDiscount
  = ODFreeMonths {freeMonths :: Word8}
  | ODDiscount {discount :: Word8} -- percent
  deriving (Eq, Show)

-- unconfirmed draft
data BadgePurchaseStatus = PSAcquiring | PSIssued | PSSuperseded | PSFailed
  deriving (Eq, Show)

-- unconfirmed draft
data BadgeCodePaymentStatus = CPSPaid | CPSUnpaid | CPSFree
  deriving (Eq, Show)

-- confirmed
data LedgerEntryType = LECredit {credit :: LedgerCreditType} | LEDebit {debit :: LedgerDebitType}
  deriving (Eq, Show)

-- confirmed
data LedgerCreditType
  = CTPayment {invoiceId :: InvoiceId}
  | CTCode
  | CTCharge {chargeId :: Text}
  | CTSupport
  | CTTransferIn {fromPurchaseId :: Maybe Int64}
  | CTOpening
  | CTUnknown {tag :: Text, json :: J.Object}
  deriving (Eq, Show)

-- confirmed
data LedgerDebitType
  = DTRefund
  | DTUpgrade {toPurchaseId :: Int64}
  | DTTransferOut {toPurchaseId :: Int64}
  | DTSupport
  | DTBadge
  | DTLapse
  | DTUnknown {tag :: Text, json :: J.Object}
  deriving (Eq, Show)

-- unconfirmed draft
data BadgeAlertKind = BARenewalApproaching | BAPaymentIssue | BASubscriptionCancelled | BASubscriptionEnded | BAPrepaidEnding | BASupportEnded | BAIssueFailed
  deriving (Eq, Show)

instance TextEncoding BadgeAlertKind where
  textEncode = \case
    BARenewalApproaching -> "renewal_approaching"
    BAPaymentIssue -> "payment_issue"
    BASubscriptionCancelled -> "subscription_cancelled"
    BASubscriptionEnded -> "subscription_ended"
    BAPrepaidEnding -> "prepaid_ending"
    BASupportEnded -> "support_ended"
    BAIssueFailed -> "issue_failed"
  textDecode = \case
    "renewal_approaching" -> Just BARenewalApproaching
    "payment_issue" -> Just BAPaymentIssue
    "subscription_cancelled" -> Just BASubscriptionCancelled
    "subscription_ended" -> Just BASubscriptionEnded
    "prepaid_ending" -> Just BAPrepaidEnding
    "support_ended" -> Just BASupportEnded
    "issue_failed" -> Just BAIssueFailed
    _ -> Nothing

instance FromField BadgeAlertKind where fromField = fromTextField_ textDecode

instance ToField BadgeAlertKind where toField = toField . textEncode

-- exactly one of these funds a purchase; the schema cannot say so, both columns being nullable
data BadgeFunding
  = BFPayment {paymentId :: PaymentId}
  | BFCodeRedemption {redemptionId :: Int64}
  deriving (Eq, Show)

-- to review
data BadgePurchase = BadgePurchase
  { badgePurchaseId :: Int64,
    userId :: UserId,
    purchaseKey :: C.PublicKeyEd25519,
    purchasePrivKey :: C.PrivateKeyEd25519,
    masterKey :: BadgeMasterKey,
    badgeType :: BadgeType,
    priceId :: Maybe BadgePriceId,
    offerId :: Maybe BadgeOfferId,
    funding :: BadgeFunding,
    status :: BadgePurchaseStatus,
    credential :: Maybe BadgeCredential,
    alertAcked :: Maybe (BadgeAlertKind, Text),
    alertSnoozeUntil :: Maybe UTCTime,
    createdAt :: UTCTime,
    updatedAt :: UTCTime
  }

-- confirmed
data BadgeLedgerEntry = BadgeLedgerEntry
  { entryId :: Int64,
    entryUuid :: Text,
    badgePurchaseId :: Int64,
    changeMonths :: Int,
    balanceMonths :: Int,
    balanceStartTs :: UTCTime,
    balanceAnchorTs :: UTCTime,
    balanceBadgeType :: BadgeType,
    wasPausedSince :: Maybe UTCTime,
    serviceCreatedAt :: UTCTime,
    createdAt :: UTCTime,
    entryType :: LedgerEntryType
  }
  deriving (Show)

-- unconfirmed draft
data BadgeCharge = BadgeCharge
  { chargeId :: Int64,
    paymentId :: Int64,
    invoiceUuid :: InvoiceId,
    providerChargeRef :: Text,
    periodStart :: UTCTime,
    periodEnd :: UTCTime,
    amount :: Int64,
    currency :: Text,
    chargedAt :: UTCTime
  }
  deriving (Show)

-- every issuance covers one month and is written beside exactly one debit(badge) row
data BadgeIssuance = BadgeIssuance
  { issuanceId :: Text,
    badgePurchaseId :: Int64,
    badgeType :: BadgeType,
    periodStart :: UTCTime,
    periodEnd :: UTCTime,
    expiry :: UTCTime,
    entryId :: Int64,
    credential :: BadgeCredential,
    createdAt :: UTCTime
  }
  deriving (Show)

-- unconfirmed draft
data BadgeAlert = BadgeAlert
  { kind :: BadgeAlertKind,
    episode :: Text,
    date :: UTCTime,
    price :: Maybe BadgeAlertPrice
  }
  deriving (Show)

data BadgeAlertPrice = BadgeAlertPrice
  { amount :: Int64,
    currency :: Text
  }
  deriving (Show)

data StoreServiceErrorCode
  = STEBadRequest
  | STEUnsupportedVersion
  | STEUnknownPurchaseKey
  | STEUnknownOfferId
  | STEOfferDisabled
  | STEOfferMismatch
  | STEProductUnavailable
  | STEPaymentNotEntitled
  | STEPaymentPending
  | STEProviderUnavailable
  | STEProviderNotConfigured -- no verifier deployed: a dev service, not the store failing to answer
  | STERateLimited
  | STECodeInvalid
  | STECodeUsed
  | STECodeExpired
  | STEReceiptInvalid
  | STEReceiptUsed
  | STETransferLimited -- the subscription moved from another key whose credential has not expired yet
  | STETestPurchase -- the store vouched for a purchase that cost nothing: Apple's sandbox, a Play license tester
  | STEInternal
  | STEUnknown Text -- forwards-compatible: service is deployed ahead of clients
  deriving (Eq, Show)

-- | The store's answer as the service last read it. A client reads a state it does not know as not ended.
data SubscriptionState
  = SSRenewing
  | SSCancelled -- auto-renew is off, and the paid period still runs
  | SSBillingRetry -- a charge failed and the store is retrying it: grace, retry or hold
  | SSEnded -- no charge will come: expired, revoked or refunded
  | SSUnknown Text -- forwards-compatible: service is deployed ahead of clients
  deriving (Eq, Show)

-- | Why a renewal request ended without a credential stored. retryable is the service's own view of
-- transience: it gave retryAfter, which holds for codes this version does not know.
data BadgeIssueFailure
  = BIFServiceError {code :: StoreServiceErrorCode, retryable :: Bool}
  | BIFServiceTimeout
  | BIFNetwork {agentError :: Text}
  | BIFInvalidCredential
  | BIFUnexpected {message :: Text}
  deriving (Eq, Show)

data BadgeIssueError = BadgeIssueError
  { failedSince :: UTCTime,
    lastAttemptAt :: UTCTime,
    reason :: BadgeIssueFailure
  }
  deriving (Eq, Show)

-- | The user's badge as the badge surfaces render it. The private purchase key is deliberately
-- absent: this travels to the UI and over remote control, and it is a secret that stays in core.
data BadgeState = BadgeState
  { badgePurchaseId :: Int64,
    purchaseKey :: C.PublicKeyEd25519, -- the purchase's identifier on the service
    badgeType :: BadgeType,
    shown :: BoolDef,
    monthsLeft :: Int,
    paidThrough :: UTCTime,
    -- payments returns here with the payment types, which this slice neither writes nor encodes
    renewsAt :: Maybe UTCTime,
    willRenew :: Bool,
    alert :: Maybe BadgeAlert,
    issueError :: Maybe BadgeIssueError,
    nextWakeAt :: Maybe UTCTime,
    subscription :: Maybe BadgeSubscription
  }
  deriving (Show)

-- | A store subscription funding the purchase: the latest charge's plan, and the store's state as last observed.
data BadgeSubscription = BadgeSubscription
  { planMonths :: Int,
    status :: Maybe SubscriptionState,
    transactionRef :: Maybe Text -- the store receipt's: Apple's original transaction id, or a hash of Play's token
  }
  deriving (Eq, Show)

-- | One of a profile's store purchases that no receipt has reached yet, or whose receipt is held until
-- the service credits it; transactionRef is set once a receipt arrived. Neither reference is a secret:
-- Apple's is the transaction id, or a subscription's original one; Google's is a hash of the token.
-- creditError is set only while the held receipt's last attempt failed in a way that cannot clear on its own.
data OpenStorePurchase = OpenStorePurchase
  { invoiceId :: Maybe Text,
    transactionRef :: Maybe Text,
    creditError :: Maybe BadgeIssueFailure
  }
  deriving (Show)

-- | Where the app found a store transaction it hands over. The store lists an account's purchases on every
-- device signed into it, so a listed one is claimed only by a core that already has a record for it.
data StoreReceiptOrigin
  = SROPurchased -- the app's own purchase call
  | SROListed -- the store's list of unfinished transactions, or its updates
  | SRORestored -- Restore's hand-over of what the store lists as this account's, moved to this profile
  deriving (Eq, Show)

instance TextEncoding BadgePurchaseStatus where
  textEncode = \case
    PSAcquiring -> "acquiring"
    PSIssued -> "issued"
    PSSuperseded -> "superseded"
    PSFailed -> "failed"
  textDecode = \case
    "acquiring" -> Just PSAcquiring
    "issued" -> Just PSIssued
    "superseded" -> Just PSSuperseded
    "failed" -> Just PSFailed
    _ -> Nothing

instance FromField BadgePurchaseStatus where fromField = fromTextField_ textDecode

instance ToField BadgePurchaseStatus where toField = toField . textEncode

instance TextEncoding BadgeCodePaymentStatus where
  textEncode = \case
    CPSPaid -> "paid"
    CPSUnpaid -> "unpaid"
    CPSFree -> "free"
  textDecode = \case
    "paid" -> Just CPSPaid
    "unpaid" -> Just CPSUnpaid
    "free" -> Just CPSFree
    _ -> Nothing

instance FromField BadgeCodePaymentStatus where fromField = fromTextField_ textDecode

instance ToField BadgeCodePaymentStatus where toField = toField . textEncode

instance TextEncoding StoreServiceErrorCode where
  textEncode = \case
    STEBadRequest -> "bad_request"
    STEUnsupportedVersion -> "unsupported_version"
    STEUnknownPurchaseKey -> "unknown_purchase_key"
    STEUnknownOfferId -> "unknown_offer_id"
    STEOfferDisabled -> "offer_disabled"
    STEOfferMismatch -> "offer_mismatch"
    STEProductUnavailable -> "product_unavailable"
    STEPaymentNotEntitled -> "payment_not_entitled"
    STEPaymentPending -> "payment_pending"
    STEProviderUnavailable -> "provider_unavailable"
    STEProviderNotConfigured -> "provider_not_configured"
    STERateLimited -> "rate_limited"
    STECodeInvalid -> "code_invalid"
    STECodeUsed -> "code_used"
    STECodeExpired -> "code_expired"
    STEReceiptInvalid -> "receipt_invalid"
    STEReceiptUsed -> "receipt_used"
    STETransferLimited -> "transfer_limited"
    STETestPurchase -> "test_purchase"
    STEInternal -> "internal"
    STEUnknown t -> t
  textDecode s = Just $ case s of
    "bad_request" -> STEBadRequest
    "unsupported_version" -> STEUnsupportedVersion
    "unknown_purchase_key" -> STEUnknownPurchaseKey
    "unknown_offer_id" -> STEUnknownOfferId
    "offer_disabled" -> STEOfferDisabled
    "offer_mismatch" -> STEOfferMismatch
    "product_unavailable" -> STEProductUnavailable
    "payment_not_entitled" -> STEPaymentNotEntitled
    "payment_pending" -> STEPaymentPending
    "provider_unavailable" -> STEProviderUnavailable
    "provider_not_configured" -> STEProviderNotConfigured
    "rate_limited" -> STERateLimited
    "code_invalid" -> STECodeInvalid
    "code_used" -> STECodeUsed
    "code_expired" -> STECodeExpired
    "receipt_invalid" -> STEReceiptInvalid
    "receipt_used" -> STEReceiptUsed
    "transfer_limited" -> STETransferLimited
    "test_purchase" -> STETestPurchase
    "internal" -> STEInternal
    t -> STEUnknown t

instance ToJSON StoreServiceErrorCode where
  toJSON = textToJSON
  toEncoding = textToEncoding

instance FromJSON StoreServiceErrorCode where
  parseJSON = textParseJSON "StoreServiceErrorCode"

instance TextEncoding SubscriptionState where
  textEncode = \case
    SSRenewing -> "renewing"
    SSCancelled -> "cancelled"
    SSBillingRetry -> "billingRetry"
    SSEnded -> "ended"
    SSUnknown t -> t
  textDecode s = Just $ case s of
    "renewing" -> SSRenewing
    "cancelled" -> SSCancelled
    "billingRetry" -> SSBillingRetry
    "ended" -> SSEnded
    t -> SSUnknown t

instance ToJSON SubscriptionState where
  toJSON = textToJSON
  toEncoding = textToEncoding

instance FromJSON SubscriptionState where
  parseJSON = textParseJSON "SubscriptionState"

instance FromField SubscriptionState where fromField = fromTextField_ textDecode

instance ToField SubscriptionState where toField = toField . textEncode

instance StrEncoding BadgeIssueFailure where
  strEncode = \case
    BIFServiceError {code, retryable} -> "service_error " <> (if retryable then "retry " else "final ") <> strEncode (textEncode code)
    BIFServiceTimeout -> "service_timeout"
    BIFNetwork {agentError} -> "network " <> strEncode agentError
    BIFInvalidCredential -> "invalid_credential"
    BIFUnexpected {message} -> "unexpected " <> strEncode message
  -- a row this version cannot read is reported as it stands rather than failing every read of the purchase
  strP = (knownP <* A.endOfInput) <|> (BIFUnexpected . safeDecodeUtf8 <$> A.takeByteString)
    where
      knownP =
        A.takeWhile1 (/= ' ') >>= \case
          "service_error" -> serviceErrorP
          "service_timeout" -> pure BIFServiceTimeout
          "network" -> BIFNetwork <$> restP
          "invalid_credential" -> pure BIFInvalidCredential
          "unexpected" -> BIFUnexpected <$> restP
          _ -> fail "bad BadgeIssueFailure"
      -- the code is encoded last and read to the end, so a code this version does not know reads back whole
      serviceErrorP = do
        retryable_ <- A.space *> retryableP
        code_ <- A.space *> codeP
        pure BIFServiceError {code = code_, retryable = retryable_}
      retryableP =
        A.takeWhile1 (/= ' ') >>= \case
          "retry" -> pure True
          "final" -> pure False
          _ -> fail "bad BadgeIssueFailure retry flag"
      codeP = A.takeByteString >>= maybe (fail "bad StoreServiceErrorCode") pure . textDecode . safeDecodeUtf8
      restP = safeDecodeUtf8 <$> (A.space *> A.takeByteString)

instance ToField BadgeIssueFailure where toField = toField . decodeLatin1 . buildBytes . strEncode

instance FromField BadgeIssueFailure where fromField = fromTextField_ $ eitherToMaybe . strDecode . encodeUtf8

$(JQ.deriveJSON (enumJSON $ dropPrefix "BIS") ''BadgeItemStatus)

$(JQ.deriveJSON (taggedObjectJSON $ dropPrefix "OD") ''OfferDiscount)

$(JQ.deriveJSON (enumJSON $ dropPrefix "BA") ''BadgeAlertKind)

$(JQ.deriveJSON defaultJSON ''BadgeAlertPrice)

$(JQ.deriveJSON defaultJSON ''BadgeAlert)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "BIF") ''BadgeIssueFailure)

$(JQ.deriveJSON defaultJSON ''BadgeIssueError)

$(JQ.deriveJSON defaultJSON ''BadgeSubscription)

$(JQ.deriveJSON defaultJSON ''BadgeState)

$(JQ.deriveJSON defaultJSON ''OpenStorePurchase)
