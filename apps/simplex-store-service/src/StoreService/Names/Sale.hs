{-# LANGUAGE NamedFieldPuns #-}

module StoreService.Names.Sale
  ( OrderGate (..),
    SaleState (..),
    newSaleState,
    waitingPerAddress,
    waitingPerNetwork,
    testerOrdersCap,
    keptRetrySeconds,
    waitingRetrySeconds,
    openSale,
    orderGate,
    saleOpen,
    presaleStart,
    testerOf,
    invoiceableTester,
  )
where

import Control.Concurrent.STM (TVar, newTVarIO)
import qualified Data.ByteArray as BA
import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock (NominalDiffTime, UTCTime (..), addUTCTime)
import Data.Time.Calendar (fromGregorian)
import StoreService.Config (SaleConfig (..), defaultInvoicesAtOnce)
import StoreService.Names.Phases (RegistrationId)

data OrderGate = OGRefused | OGWaits | OGInvoiceable
  deriving (Eq, Show)

data SaleState = SaleState
  { ssWaiting :: TVar (Map Text [RegistrationId]),
    ssTesterOrders :: TVar Int,
    ssKept :: TVar (Map RegistrationId UTCTime),
    ssView :: TVar (Maybe (Bool, Int))
  }

newSaleState :: IO SaleState
newSaleState = SaleState <$> newTVarIO M.empty <*> newTVarIO 0 <*> newTVarIO M.empty <*> newTVarIO Nothing

waitingPerAddress :: Int
waitingPerAddress = 7

waitingPerNetwork :: Int
waitingPerNetwork = 100

testerOrdersCap :: Int
testerOrdersCap = 20

keptRetrySeconds :: NominalDiffTime
keptRetrySeconds = 60

waitingRetrySeconds :: Int
waitingRetrySeconds = 60

openSale :: SaleConfig
openSale = SaleConfig {scStart = UTCTime (fromGregorian 1970 1 1) 0, scPresaleHours = 0, scTestingTokens = [], scInvoicesAtOnce = defaultInvoicesAtOnce}

orderGate :: SaleConfig -> Bool -> UTCTime -> Maybe UTCTime -> OrderGate
orderGate sale saleOn now testerOpens
  | saleOpen sale saleOn now || any (<= now) testerOpens = OGInvoiceable
  | isJust testerOpens || now >= presaleStart sale = OGWaits
  | otherwise = OGRefused

saleOpen :: SaleConfig -> Bool -> UTCTime -> Bool
saleOpen SaleConfig {scStart} saleOn now = saleOn && now >= scStart

presaleStart :: SaleConfig -> UTCTime
presaleStart SaleConfig {scStart, scPresaleHours} = addUTCTime (fromIntegral $ negate $ scPresaleHours * 3600) scStart

testerOf :: SaleConfig -> Text -> Maybe Text
testerOf SaleConfig {scTestingTokens} token = fst <$> find (BA.constEq (encodeUtf8 token) . encodeUtf8 . snd) scTestingTokens

invoiceableTester :: SaleConfig -> Text -> Bool
invoiceableTester SaleConfig {scTestingTokens} tester = tester `elem` map fst scTestingTokens
