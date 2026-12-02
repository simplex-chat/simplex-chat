{-# LANGUAGE NamedFieldPuns #-}

module StoreService.Names.Sale
  ( OrderGate (..),
    orderGate,
    saleOpen,
    presaleStart,
    testerOf,
    invoiceableTester,
  )
where

import qualified Data.ByteArray as BA
import Data.List (find)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock (UTCTime, addUTCTime)
import StoreService.Config (SaleConfig (..))

data OrderGate = OGRefused | OGWaits | OGInvoiceable
  deriving (Eq, Show)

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
