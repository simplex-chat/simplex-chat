{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}

module StoreService.Web.Names.Requests
  ( Requester (..),
    orderRequester,
    findRequester,
    selectionRequester,
  )
where

import Control.Monad.Except (ExceptT (..), runExceptT)
import Data.Functor ((<&>))
import Data.Time.Clock (UTCTime)
import Data.Word (Word64)
import Simplex.Messaging.Crypto.Secp256k1 (RecoverableSignature)
import Simplex.Messaging.Eth.Address (Address, recoverAddress)
import StoreService.Names.Orders (OrderRefusal, OrderRequest (..), SignedOrderFields, checkSigner, checkTimestamp, notOwnerSignature)
import StoreService.Names.Phases (RegistrationId)
import StoreService.Names.Signatures (OrderFields, findMessage, orderMessage, personalDigest, selectionMessage)

data Requester = RNameKey Address Word64

orderRequester :: Address -> SignedOrderFields -> IO (Either OrderRefusal (Requester, OrderRequest))
orderRequester owner (orFields, timestamp, signature) =
  fmap (const (RNameKey owner timestamp, OrderRequest {orOwner = owner, orFields})) <$> checkSigner owner (orderMessage orFields timestamp) signature

findRequester :: UTCTime -> Address -> Word64 -> RecoverableSignature -> IO (Either OrderRefusal Requester)
findRequester now owner timestamp signature =
  runExceptT $ RNameKey owner timestamp <$ mapM_ ExceptT [checkSigner owner (findMessage owner timestamp) signature, pure $ checkTimestamp now timestamp]

selectionRequester :: RegistrationId -> SignedOrderFields -> IO (Either OrderRefusal (Requester, OrderFields))
selectionRequester rid (fields, timestamp, signature) =
  recoverAddress signature (personalDigest $ selectionMessage rid fields timestamp) <&> \case
    Right signer -> Right (RNameKey signer timestamp, fields)
    Left _ -> Left notOwnerSignature
