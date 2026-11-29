{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}

module StoreService.Web.Names.Requests
  ( legacyNameInvoice,
    legacyCodeOrder,
    legacyFind,
    legacySelection,
  )
where

import Data.Aeson ((.:))
import qualified Data.Aeson as J
import qualified Data.Aeson.TH as JQ
import qualified Data.Aeson.Types as JT
import Data.Bifunctor (first)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import Data.Word (Word32, Word64)
import Network.Wai (Request, ResponseReceived)
import Simplex.Chat.PaymentService.Types (ServicePaymentMethod)
import Simplex.Messaging.Crypto.Secp256k1 (RecoverableSignature)
import Simplex.Messaging.Encoding.String (textParseJSON)
import Simplex.Messaging.Eth.Address (Address, recoverAddress)
import Simplex.Messaging.Names.Record (USDCents)
import Simplex.Messaging.Parsers (defaultJSON)
import StoreService.Names.Orders (LegacyOrderRequest (..), OrderRefusal (..), OrdersEnv (..), SentOrder, SignedFields, checkSigner, checkTimestamp, legacyOrderRequest, parseBody, signedFields, textWith)
import StoreService.Names.Phases (RegistrationId)
import StoreService.Names.Reveal (RevealRequest)
import StoreService.Names.Signatures (OrderFields, findMessage, orderMessage, parseAnyCaseAddress, personalDigest, selectionMessage)
import StoreService.Web.Http (Respond, maxBodyBytes, nameBodyBytes, readBoundedBody)
import StoreService.Web.Names.Orders (Answer, refused, sendAnswer)

data InvoiceOrder = InvoiceOrder
  { ioOrder :: SentOrder,
    ioMethod :: ServicePaymentMethod,
    ioPrice :: Word32,
    ioReveal :: RevealRequest
  }

data CodeOrder = CodeOrder {order :: SentOrder, code :: Text, reveal :: RevealRequest}

$(JQ.deriveFromJSON defaultJSON ''CodeOrder)

instance J.FromJSON InvoiceOrder where
  parseJSON = J.withObject "order" $ \o -> InvoiceOrder <$> o .: "order" <*> JT.explicitParseField paymentMethod o "method" <*> o .: "price" <*> o .: "reveal"

paymentMethod :: J.Value -> JT.Parser ServicePaymentMethod
paymentMethod = textParseJSON "payment method"
{-# INLINE paymentMethod #-}

data FindRequest = FindRequest
  { frOwner :: Address,
    frTimestamp :: Word64,
    frSignature :: RecoverableSignature
  }

instance J.FromJSON FindRequest where
  parseJSON = J.withObject "find request" $ \o -> FindRequest <$> JT.explicitParseField (textWith $ first show . parseAnyCaseAddress) o "owner" <*> o J..: "timestamp" <*> o J..: "signature"

data SelectionRequest = SelectionRequest {srSigned :: SignedFields, srReveal :: RevealRequest}

instance J.FromJSON SelectionRequest where
  parseJSON = J.withObject "selection" $ \o -> SelectionRequest <$> J.parseJSON (J.Object o) <*> o J..: "reveal"

-- | POST /api/invoice for a name, its body already read and its kind checked.
legacyNameInvoice :: OrdersEnv -> (Address -> OrderFields -> ServicePaymentMethod -> USDCents -> RevealRequest -> IO Answer) -> J.Object -> Respond -> IO ResponseReceived
legacyNameInvoice OrdersEnv {oeNow} handler body respond =
  sendAnswer respond =<< case parseBody "order" (J.Object body) >>= invoiceOrder of
    Left refusal -> refuse refusal
    Right (order@LegacyOrderRequest {orFields}, method, price, reveal) -> oeNow >>= (`orderOwner` order) >>= either refuse (\owner -> handler owner orFields method price reveal)
  where
    refuse = refused "POST /api/invoice (name)"
    invoiceOrder InvoiceOrder {ioOrder, ioMethod, ioPrice, ioReveal} = (\req -> (req, ioMethod, fromIntegral ioPrice, ioReveal)) <$> legacyOrderRequest ioOrder

legacyCodeOrder :: OrdersEnv -> (Address -> OrderFields -> Text -> RevealRequest -> IO Answer) -> Request -> Respond -> IO ResponseReceived
legacyCodeOrder OrdersEnv {oeNow} handler req respond =
  readBoundedBody nameBodyBytes req >>= ordered >>= sendAnswer respond
  where
    ordered = \case
      Just body | Just v <- J.decode body -> either refuse signed (parseBody "code order" v >>= \CodeOrder {order, code, reveal} -> (,code,reveal) <$> legacyOrderRequest order)
      _ -> refuse $ ORBadRequest "a body that is not a JSON object within its size limit"
    refuse = refused "POST /api/name/register"
    signed (order@LegacyOrderRequest {orFields}, codeText, reveal) = oeNow >>= (`orderOwner` order) >>= either refuse (\owner -> handler owner orFields codeText reveal)

legacyFind :: OrdersEnv -> (Address -> IO Answer) -> Request -> Respond -> IO ResponseReceived
legacyFind OrdersEnv {oeNow} handler req respond =
  readBoundedBody maxBodyBytes req >>= requested >>= sendAnswer respond
  where
    requested = \case
      Just body -> either (refuse . ORBadRequest . ("a malformed find request: " <>) . T.pack) found $ J.eitherDecode body
      Nothing -> refuse $ ORBadRequest "a find request over the body cap"
    found FindRequest {frOwner, frTimestamp, frSignature} = do
      now <- oeNow
      checkSigner frOwner (findMessage frOwner frTimestamp) frSignature >>= either refuse handler . timely now frTimestamp frOwner
    refuse = refused "POST /api/registration/find"

legacySelection :: OrdersEnv -> RegistrationId -> (Address -> OrderFields -> RevealRequest -> IO Answer) -> Request -> Respond -> IO ResponseReceived
legacySelection OrdersEnv {oeNow} rid handler req respond =
  readBoundedBody nameBodyBytes req >>= requested >>= sendAnswer respond
  where
    requested = \case
      Just body | Just v <- J.decode body -> either refuse signed (parseBody "selection" v >>= \SelectionRequest {srSigned, srReveal} -> (,srReveal) <$> signedFields srSigned)
      _ -> refuse $ ORBadRequest "a malformed selection"
    signed ((fields, timestamp, signature), reveal) = do
      now <- oeNow
      recoverAddress signature (personalDigest $ selectionMessage rid fields timestamp) >>= \case
        Left _ -> refuse $ ORBadRequest "the signature is not readable"
        Right owner -> either refuse (\() -> handler owner fields reveal) $ checkTimestamp now timestamp
    refuse = refused "POST /api/registration/:id/name"

orderOwner :: UTCTime -> LegacyOrderRequest -> IO (Either OrderRefusal Address)
orderOwner now LegacyOrderRequest {orOwner, orFields, orTimestamp, orSignature} =
  timely now orTimestamp orOwner <$> checkSigner orOwner (orderMessage orFields orTimestamp) orSignature

timely :: UTCTime -> Word64 -> Address -> Either OrderRefusal () -> Either OrderRefusal Address
timely now timestamp owner signed = owner <$ (signed >> checkTimestamp now timestamp)
