{-# LANGUAGE NamedFieldPuns #-}

module StoreService.Web.Names.Requests
  ( Requester (..),
    legacyOrderRequester,
    legacyFindRequester,
    legacySelectionRequester,
  )
where

import Control.Monad.Except (ExceptT (..), runExceptT)
import Data.Time.Clock (UTCTime)
import Data.Word (Word64)
import Simplex.Messaging.Crypto.Secp256k1 (RecoverableSignature)
import Simplex.Messaging.Eth.Address (Address)
import StoreService.Names.Orders (LegacyOrderRequest (..), OrderRefusal, SignedOrderFields, checkSigner, checkTimestamp)
import StoreService.Names.Phases (RegistrationId)
import StoreService.Names.Signatures (findMessage, orderMessage, selectionMessage)

data Requester = RNameKey Address

legacyOrderRequester :: UTCTime -> LegacyOrderRequest -> IO (Either OrderRefusal Requester)
legacyOrderRequester now LegacyOrderRequest {orOwner, orFields, orTimestamp, orSignature} =
  signedBy orOwner now orTimestamp $ checkSigner orOwner (orderMessage orFields orTimestamp) orSignature

legacyFindRequester :: UTCTime -> Address -> Word64 -> RecoverableSignature -> IO (Either OrderRefusal Requester)
legacyFindRequester now owner timestamp signature =
  signedBy owner now timestamp $ checkSigner owner (findMessage owner timestamp) signature

legacySelectionRequester :: UTCTime -> Address -> RegistrationId -> SignedOrderFields -> IO (Either OrderRefusal Requester)
legacySelectionRequester now owner rid (fields, timestamp, signature) =
  signedBy owner now timestamp $ checkSigner owner (selectionMessage rid fields timestamp) signature

signedBy :: Address -> UTCTime -> Word64 -> IO (Either OrderRefusal ()) -> IO (Either OrderRefusal Requester)
signedBy owner now timestamp signed = runExceptT $ RNameKey owner <$ mapM_ ExceptT [signed, pure $ checkTimestamp now timestamp]
