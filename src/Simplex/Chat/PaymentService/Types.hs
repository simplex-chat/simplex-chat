{-# LANGUAGE CPP #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Simplex.Chat.PaymentService.Types
  ( CurrencyAmount (..),
    InvoiceId (..),
    PaymentId (..),
    PaymentProvider (..),
    StoreTransactionRef (..),
    CardProvider (..),
    CryptoCurrency (..),
    ServicePaymentMethod (..),
    ServicePaymentDestination (..),
    InvoiceStatus (..),
    StoredInvoice (..),
    StoredPayment (..),
    PaymentFunding (..),
    PaymentTerm (..),
    PaymentStatus (..),
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson.TH as JQ
import Data.ByteString.Char8 (ByteString)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Word (Word32)
import Simplex.Messaging.Agent.Store.DB (fromTextField_)
import Simplex.Messaging.Encoding.String (TextEncoding (..), textParseJSON, textToEncoding, textToJSON)
import Simplex.Messaging.Parsers (dropPrefix, enumJSON, taggedObjectJSON)
#if defined(dbPostgres)
import Database.PostgreSQL.Simple.FromField (FromField (..))
import Database.PostgreSQL.Simple.ToField (ToField (..))
#else
import Database.SQLite.Simple.FromField (FromField (..))
import Database.SQLite.Simple.ToField (ToField (..))
#endif

-- USD etc. are in minor units, following Stripe etc. convention
newtype CurrencyAmount = CurrencyAmount Word32
  deriving (Eq, Show)
  deriving newtype (ToJSON, FromJSON)

-- confirmed
newtype InvoiceId = InvoiceId Text
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- confirmed
newtype PaymentId = PaymentId Text
  deriving newtype (Eq, Show)

-- confirmed
data PaymentProvider = PPApple | PPGoogle | PPStripe | PPCrypto | PPCode | PPReceipt
  deriving (Eq, Ord, Show)

instance TextEncoding PaymentProvider where
  textEncode = \case
    PPApple -> "apple"
    PPGoogle -> "google"
    PPStripe -> "stripe"
    PPCrypto -> "crypto"
    PPCode -> "code"
    PPReceipt -> "receipt"
  textDecode = \case
    "apple" -> Just PPApple
    "google" -> Just PPGoogle
    "stripe" -> Just PPStripe
    "crypto" -> Just PPCrypto
    "code" -> Just PPCode
    "receipt" -> Just PPReceipt
    _ -> Nothing

instance FromField PaymentProvider where fromField = fromTextField_ textDecode

instance ToField PaymentProvider where toField = toField . textEncode

-- | The stable name of one store transaction, by which a retry resolves to the same row.
data StoreTransactionRef = StoreTransactionRef {provider :: PaymentProvider, transactionRef :: Text}
  deriving (Eq, Show)

data CardProvider = CPStripe
  deriving (Eq, Show)

data CryptoCurrency = CCBtc | CCXmr
  deriving (Eq, Ord, Show)

instance TextEncoding CryptoCurrency where
  textEncode = \case
    CCBtc -> "btc"
    CCXmr -> "xmr"
  textDecode = \case
    "btc" -> Just CCBtc
    "xmr" -> Just CCXmr
    _ -> Nothing

instance FromField CryptoCurrency where fromField = fromTextField_ textDecode

instance ToField CryptoCurrency where toField = toField . textEncode

data ServicePaymentMethod
  = SPMCard {provider :: CardProvider}
  | SPMCrypto {currency :: CryptoCurrency}
  deriving (Eq, Show)

instance TextEncoding ServicePaymentMethod where
  textEncode = \case
    SPMCard CPStripe -> "card"
    SPMCrypto c -> textEncode c
  textDecode = \case
    "card" -> Just $ SPMCard CPStripe
    t -> SPMCrypto <$> textDecode t

instance FromField ServicePaymentMethod where fromField = fromTextField_ textDecode

instance ToField ServicePaymentMethod where toField = toField . textEncode

data ServicePaymentDestination
  = SPDCard
      { provider :: CardProvider,
        url :: Text
      }
  | SPDCrypto
      { currency :: CryptoCurrency,
        address :: Text,
        cryptoAmount :: Text
      }
  deriving (Eq, Show)

-- confirmed
data InvoiceStatus = ISOpen | ISPaid | ISExpired
  deriving (Eq, Show)

instance TextEncoding InvoiceStatus where
  textEncode = \case
    ISOpen -> "open"
    ISPaid -> "paid"
    ISExpired -> "expired"
  textDecode = \case
    "open" -> Just ISOpen
    "paid" -> Just ISPaid
    "expired" -> Just ISExpired
    _ -> Nothing

instance FromJSON InvoiceStatus where
  parseJSON = textParseJSON "InvoiceStatus"

instance ToJSON InvoiceStatus where
  toJSON = textToJSON
  toEncoding = textToEncoding

instance FromField InvoiceStatus where fromField = fromTextField_ textDecode

instance ToField InvoiceStatus where toField = toField . textEncode

-- confirmed
data StoredInvoice = StoredInvoice
  { invoiceId :: InvoiceId,
    price :: CurrencyAmount,
    discountAmount :: CurrencyAmount,
    creditAmount :: CurrencyAmount,
    amount :: CurrencyAmount, -- price - discount - credit
    currency :: Text,
    paymentTo :: ServicePaymentDestination,
    expiresAt :: UTCTime,
    status :: InvoiceStatus,
    createdAt :: UTCTime,
    updatedAt :: UTCTime
  }
  deriving (Show)

-- to review
data StoredPayment = StoredPayment
  { paymentId :: PaymentId,
    funding :: PaymentFunding,
    term :: PaymentTerm,
    status :: PaymentStatus,
    createdAt :: UTCTime,
    updatedAt :: UTCTime
  }
  deriving (Show)

-- to review
data PaymentFunding
  = PFInvoice
      { invoiceId :: InvoiceId,
        providerRef :: Text,
        amount :: CurrencyAmount,
        currency :: Text,
        receiptCode :: Maybe Text -- client; the service holds its hash
      }
  | PFApple
      { providerRef :: Text,
        amount :: CurrencyAmount,
        currency :: Text,
        evidence :: Maybe ByteString -- client only
      }
  | PFGoogle
      { providerRef :: Text,
        amount :: CurrencyAmount,
        currency :: Text,
        evidence :: Maybe ByteString -- client only
      }
  | PFCode
  | PFReceipt
  deriving (Show)

-- to review
data PaymentTerm
  = PTOneOff
  | PTSubscription
      { renewsAt :: UTCTime,
        graceUntil :: Maybe UTCTime,
        cancelled :: Bool
      }
  deriving (Show)

-- to review
data PaymentStatus = PSPending | PSSettled | PSFailed {exception :: Text}
  deriving (Show)

$(JQ.deriveJSON (enumJSON $ dropPrefix "CP") ''CardProvider)

$(JQ.deriveJSON (enumJSON $ dropPrefix "CC") ''CryptoCurrency)

instance FromJSON ServicePaymentMethod where
  parseJSON = textParseJSON "ServicePaymentMethod"

instance ToJSON ServicePaymentMethod where
  toJSON = textToJSON
  toEncoding = textToEncoding

$(JQ.deriveJSON (taggedObjectJSON $ dropPrefix "SPD") ''ServicePaymentDestination)
