{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module StoreService.Web.Names (Route (..), namesRoutes, namesApp, NameRequest (..), NameCommand (..), sessionHandler, nameRequest) where

import Control.Logger.Simple (logNote)
import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson ((.:), (.:?), (.=))
import qualified Data.Aeson as J
import qualified Data.Aeson.Types as JT
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LB
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1)
import Data.Time.Clock (UTCTime)
import Data.Word (Word32)
import Network.HTTP.Types (Method, status200)
import Network.Wai (Request, ResponseReceived, pathInfo, rawPathInfo, requestHeaders)
import Simplex.Chat.PaymentService.Types (InvoiceId, ServicePaymentMethod)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Encoding.String (StrEncoding (..), strParseJSON, textParseJSON)
import Simplex.Messaging.Parsers (parseAll)
import Simplex.Messaging.Eth.Address (Address)
import Simplex.Messaging.Util (eitherToMaybe, tshow)
import StoreService.Names.Env (NamesEnv (..))
import StoreService.Names.Orders (SentFields, ordersEnv, textWith)
import StoreService.Names.Phases (RegistrationId (..))
import StoreService.Names.Reveal (RevealRequest)
import StoreService.Names.Signatures (NameCommandTag (..), RequestKeyBinding (..), checkBinding, parseChecksumAddress, requestMessage)
import StoreService.Store.Invoices (currentSecond)
import StoreService.Names.View (NameRefusal (..))
import StoreService.Web.Http (HttpEnv, Limit, Respond, codeLimit, createLimit, findLimit, holdMicros, jsonResponse, limitedWith, liveSession, nameBodyBytes, newSession, only, previewLimit, readBoundedBody, readLimit, recordsLimit, requestToken, searchLimit)
import StoreService.Web.Names.Codes (codeCheckHandler)
import StoreService.Web.Names.Orders (Requester (..), legacyCodeOrderHandler, refusalResponse)
import StoreService.Web.Names.Owner (legacyFindHandler, legacySelectNameHandler)
import StoreService.Web.Names.Records (recordsHandler)
import StoreService.Web.Names.Registration (legacyRegistrationHandler, legacyRevealHandler, retryHandler)
import StoreService.Web.Names.Search (previewHandler, searchHandler, signHandler, termsHandler)

data Route = Route
  { rMethod :: Method,
    rLimit :: Limit,
    rHandler :: Request -> Respond -> IO ResponseReceived
  }

namesRoutes :: HttpEnv -> NamesEnv -> [Text] -> Maybe Route
namesRoutes http env@NamesEnv {neConfig, neStore, neContracts, neProfiles, neRecords, neWaiters, neProviders} = \case
  ["api", "name", "records"] -> Just Route {rMethod = "POST", rLimit = recordsLimit, rHandler = recordsHandler neRecords}
  ["api", "name", "register"] -> Just Route {rMethod = "POST", rLimit = codeLimit, rHandler = legacyCodeOrderHandler (ordersEnv env) neProviders neWaiters}
  ["api", "code", "check"] -> Just Route {rMethod = "POST", rLimit = codeLimit, rHandler = codeCheckHandler neStore}
  ["api", "link", "preview"] -> Just Route {rMethod = "POST", rLimit = previewLimit, rHandler = previewHandler neProfiles}
  ["api", "terms", hash] -> Just Route {rMethod = "GET", rLimit = searchLimit, rHandler = termsHandler neContracts hash}
  -- below every fixed /api/name/<word> route, which it would otherwise match
  ["api", "name", hash] -> Just Route {rMethod = "GET", rLimit = searchLimit, rHandler = searchHandler neConfig http neStore neContracts neProfiles currentSecond hash}
  ["api", "name", hash, "sign"] -> Just Route {rMethod = "GET", rLimit = searchLimit, rHandler = signHandler neContracts hash}
  -- above /api/registration/:id, which it would otherwise match
  ["api", "registration", "find"] -> Just Route {rMethod = "POST", rLimit = findLimit, rHandler = legacyFindHandler (ordersEnv env)}
  ["api", "registration", rid] -> Just Route {rMethod = "GET", rLimit = readLimit, rHandler = legacyRegistrationHandler (ordersEnv env) http holdMicros (RegistrationId rid)}
  ["api", "registration", rid, "name"] -> Just Route {rMethod = "POST", rLimit = createLimit, rHandler = legacySelectNameHandler (ordersEnv env) neProviders neWaiters (RegistrationId rid)}
  ["api", "registration", rid, "reveal"] -> Just Route {rMethod = "POST", rLimit = readLimit, rHandler = legacyRevealHandler (ordersEnv env) (RegistrationId rid)}
  ["api", "registration", rid, "retry"] -> Just Route {rMethod = "POST", rLimit = createLimit, rHandler = const $ retryHandler (ordersEnv env) RUnsigned (RegistrationId rid)}
  _ -> Nothing

-- | Nothing for a path no route knows. The limit is taken only once the route and the method match.
namesApp :: HttpEnv -> ([Text] -> Maybe Route) -> Request -> Respond -> Maybe (IO ResponseReceived)
namesApp http routes req respond = serve <$> routes (pathInfo req)
  where
    serve Route {rMethod, rLimit, rHandler} =
      only rMethod req respond $ limitedWith (refusalResponse . NRRateLimited) http rLimit req respond $ rHandler req respond

sessionHandler :: HttpEnv -> Request -> Respond -> IO ResponseReceived
sessionHandler http _ respond = newSession http >>= \session -> respond $ jsonResponse status200 $ J.object ["session" .= decodeLatin1 (strEncode session)]

data NameRequest = NameRequest
  { owner :: Address,
    binding :: RequestKeyBinding,
    command :: NameCommand
  }

data NameCommand
  = NCOrder {order :: SentFields, method :: ServicePaymentMethod, price :: Word32, reveal :: RevealRequest}
  | NCCodeOrder {order :: SentFields, code :: Text, reveal :: RevealRequest}
  | NCFind
  | NCReadRegistration {registrationId :: RegistrationId, seenVersion :: Maybe Int64}
  | NCReadInvoice {invoiceId :: InvoiceId, wait :: Maybe Text, seenVersion :: Maybe Int64, seenPaid :: Maybe Text, seenFull :: Maybe Bool}
  | NCSelectName {registrationId :: RegistrationId, order :: SentFields, reveal :: RevealRequest}
  | NCReveal {registrationId :: RegistrationId, reveal :: RevealRequest}
  | NCRetry {registrationId :: RegistrationId}
  | NCCancel {invoiceId :: InvoiceId}

instance J.FromJSON NameRequest where
  parseJSON = J.withObject "names request" $ \o ->
    NameRequest
      <$> JT.explicitParseField (textWith $ first show . parseChecksumAddress) o "owner"
      <*> JT.explicitParseField (strParseJSON "binding") o "binding"
      <*> o .: "command"

instance J.FromJSON NameCommand where
  parseJSON = J.withObject "names command" $ \o ->
    o .: "type" >>= \case
      "order" -> NCOrder <$> o .: "order" <*> JT.explicitParseField (textParseJSON "payment method") o "method" <*> o .: "price" <*> o .: "reveal"
      "codeOrder" -> NCCodeOrder <$> o .: "order" <*> o .: "code" <*> o .: "reveal"
      "find" -> pure NCFind
      "readRegistration" -> NCReadRegistration <$> o .: "registrationId" <*> o .:? "seenVersion"
      "readInvoice" -> NCReadInvoice <$> o .: "invoiceId" <*> o .:? "wait" <*> o .:? "seenVersion" <*> o .:? "seenPaid" <*> o .:? "seenFull"
      "selectName" -> NCSelectName <$> o .: "registrationId" <*> o .: "order" <*> o .: "reveal"
      "reveal" -> NCReveal <$> o .: "registrationId" <*> o .: "reveal"
      "retry" -> NCRetry <$> o .: "registrationId"
      "cancel" -> NCCancel <$> o .: "invoiceId"
      t -> fail $ "unknown command " <> T.unpack t

commandScope :: NameCommand -> (NameCommandTag, Limit)
commandScope = \case
  NCOrder {} -> (NCTOrder, createLimit)
  NCCodeOrder {} -> (NCTCodeOrder, codeLimit)
  NCFind -> (NCTFind, findLimit)
  NCReadRegistration {} -> (NCTRead, readLimit)
  NCReadInvoice {} -> (NCTRead, readLimit)
  NCSelectName {} -> (NCTSelectName, createLimit)
  NCReveal {} -> (NCTReveal, readLimit)
  NCRetry {} -> (NCTRetry, createLimit)
  NCCancel {} -> (NCTCancel, createLimit)

nameRequest :: HttpEnv -> UTCTime -> Request -> IO (Either NameRefusal (Address, NameCommand))
nameRequest http now req = runExceptT $ do
  session <- maybe (throwError NRSessionExpired) liveOnly $ header "simplex-session" >>= eitherToMaybe . strDecode
  body <- liftIO (readBoundedBody nameBodyBytes req) >>= maybe (refuse "a body over its size limit") (pure . LB.toStrict)
  NameRequest {owner, binding = binding@RequestKeyBinding {owner = bound, key}, command} <- either (refuse . ("a malformed request: " <>) . tshow . take 120) pure $ J.eitherDecodeStrict body
  let (tag, limit) = commandScope command
  liftIO (requestToken http limit req) >>= mapM_ (throwError . NRRateLimited)
  liftIO (checkBinding now tag binding) >>= either refuse pure
  when (bound /= owner) $ refuse "the binding names another owner"
  signature <- maybe (refuse "an unreadable signature") pure $ header "simplex-signature" >>= eitherToMaybe . parseAll strP
  unless (C.verify' key signature $ requestMessage session (rawPathInfo req) body) $ refuse "the signature is not the request key's"
  pure (owner, command)
  where
    header name = lookup name (requestHeaders req)
    liveOnly :: ByteString -> ExceptT NameRefusal IO ByteString
    liveOnly session = liftIO (liveSession http session) >>= \live -> if live then pure session else throwError NRSessionExpired
    refuse :: Text -> ExceptT NameRefusal IO a
    refuse why = liftIO (logNote $ "POST /api/names refused: " <> why) >> throwError NRBadRequest
