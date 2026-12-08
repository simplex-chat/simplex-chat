{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module StoreService.Web.Names (Route (..), namesRoutes, namesApp, nameCheckApp, NameRequest (..), NameCommand (..), sessionHandler, nameRequest) where

import Control.Logger.Simple (logNote)
import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson ((.=))
import qualified Data.Aeson as J
import qualified Data.Aeson.TH as JQ
import qualified Data.ByteString.Lazy as LB
import Data.Either (isRight)
import Data.Int (Int32, Int64)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1)
import Data.Time.Clock (UTCTime)
import Data.Word (Word32)
import Network.HTTP.Types (Method, status200, status403)
import Network.Wai (Application, Request, ResponseReceived, mapResponseHeaders, pathInfo, rawPathInfo, requestHeaders)
import Simplex.Chat.Badges.Code (maxNameLength)
import Simplex.Chat.PaymentService.Types (InvoiceId, InvoiceStatus, ServicePaymentMethod)
import Simplex.Messaging.Agent.Store.Common (withTransaction)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Encoding.String (StrEncoding (..))
import Simplex.Messaging.Eth.Address (Address)
import Simplex.Messaging.Parsers (defaultJSON, dropPrefix, parseAll, taggedObjectJSON)
import Simplex.Messaging.SimplexName (labelHash)
import Simplex.Messaging.SystemTime (SystemSeconds)
import Simplex.Messaging.Util (anyM, eitherToMaybe, tshow)
import StoreService.Config (NamesConfig (..))
import StoreService.Names.Env (NamesEnv (..))
import StoreService.Names.Label (validLabel)
import StoreService.Names.Orders (OrdersEnv (..), SentFields, ordersEnv)
import StoreService.Names.Phases (RegistrationId (..))
import StoreService.Names.Reveal (RevealRequest)
import StoreService.Names.Signatures (NameCommandTag (..), RequestKeyBinding (..), checkBinding, requestMessage)
import StoreService.Names.Store (DeclarationVersion, labelHolder, recordNameCheck)
import StoreService.Names.Unavailable (unavailableName)
import StoreService.Store.Invoices (currentSecond)
import StoreService.Names.View (NameRefusal (..))
import StoreService.Sanctions (Screening (..), screenOwner)
import StoreService.Web.Http (HttpEnv, Limit, Respond, badRequest, codeLimit, createLimit, findLimit, holdMicros, jsonError, jsonResponse, limited, limitedWith, liveSession, maxBodyBytes, nameBodyBytes, nameCheckLimit, newSession, only, previewLimit, readBoundedBody, readLimit, recordsLimit, requestToken, searchLimit)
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

data NameCheck = NameCheck {ncLabel :: Text, ncWallet :: Address, ncDeclaration :: Int32}

data NameCheckAnswer = NameCheckAnswer {ncaUnavailable :: Bool, ncaWalletRefused :: Bool}

$(JQ.deriveFromJSON defaultJSON {J.fieldLabelModifier = dropPrefix "nc"} ''NameCheck)

$(JQ.deriveToJSON defaultJSON {J.fieldLabelModifier = dropPrefix "nca"} ''NameCheckAnswer)

nameCheckApp :: HttpEnv -> OrdersEnv -> Application
nameCheckApp http OrdersEnv {oeStore, oeConfig = NamesConfig {nTLD}, oeNow, oeUnavailable, oeSanctions} req respond = case lookup "Origin" (requestHeaders req) of
  Just origin | origin /= dappOrigin -> answer $ jsonError status403 "forbidden"
  _ -> only "POST" req answer $ limited http nameCheckLimit req answer $ do
    body <- readBoundedBody maxBodyBytes req
    case body >>= J.decode of
      Just NameCheck {ncLabel, ncWallet, ncDeclaration} | ncDeclaration >= 1 -> do
        unavailable <- if T.length ncLabel > maxNameLength then pure True else listedOrHeld ncLabel
        let recorded = not unavailable && isRight (validLabel nTLD ncLabel)
        walletRefused <-
          screenOwner oeSanctions ncWallet >>= \case
            Listed _ -> pure True
            Screened listsAt -> False <$ when recorded (oeNow >>= \now -> withTransaction oeStore $ \db -> recordNameCheck db ncWallet ncLabel ncDeclaration listsAt now)
        answer $ jsonResponse status200 NameCheckAnswer {ncaUnavailable = unavailable, ncaWalletRefused = walletRefused}
      _ -> answer badRequest
  where
    dappOrigin = "https://app.simplex.domains"
    answer = respond . mapResponseHeaders (("Access-Control-Allow-Origin", dappOrigin) :)
    listedOrHeld label = anyM [unavailableName oeUnavailable label, isJust <$> withTransaction oeStore (`labelHolder` labelHash label)]

sessionHandler :: HttpEnv -> Request -> Respond -> IO ResponseReceived
sessionHandler http _ respond = newSession http >>= \session -> respond $ jsonResponse status200 $ J.object ["session" .= decodeLatin1 (strEncode session)]

data NameRequest = NameRequest
  { binding :: RequestKeyBinding,
    command :: NameCommand
  }

data NameCommand
  = NCOrder {order :: SentFields, method :: ServicePaymentMethod, price :: Word32, reveal :: RevealRequest, declaration :: DeclarationVersion, testingToken :: Maybe Text, testingOpensAt :: Maybe SystemSeconds}
  | NCCodeOrder {order :: SentFields, code :: Text, reveal :: RevealRequest, declaration :: DeclarationVersion}
  | NCFind
  | NCReadRegistration {registrationId :: RegistrationId, seenVersion :: Maybe Int64}
  | NCReadInvoice {invoiceId :: InvoiceId, wait :: Maybe InvoiceStatus, seenVersion :: Maybe Int64, seenPaid :: Maybe Text, seenFull :: Maybe Bool}
  | NCSelectName {registrationId :: RegistrationId, order :: SentFields, reveal :: RevealRequest, declaration :: DeclarationVersion}
  | NCReveal {registrationId :: RegistrationId, reveal :: RevealRequest}
  | NCRetry {registrationId :: RegistrationId}
  | NCCancel {invoiceId :: InvoiceId}
  | NCCancelWaiting {registrationId :: RegistrationId}

$(JQ.deriveFromJSON (taggedObjectJSON $ dropPrefix "NC") ''NameCommand)

$(JQ.deriveFromJSON defaultJSON ''NameRequest)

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
  NCCancelWaiting {} -> (NCTCancel, createLimit)

nameRequest :: HttpEnv -> UTCTime -> Request -> IO (Either NameRefusal (Address, NameCommand))
nameRequest http now req = runExceptT $ do
  session <- maybe (throwError NRSessionExpired) pure $ header "simplex-session" >>= eitherToMaybe . strDecode
  liftIO (liveSession http session) >>= (`unless` throwError NRSessionExpired)
  body <- liftIO (readBoundedBody nameBodyBytes req) >>= maybe (refuse "a body over its size limit") (pure . LB.toStrict)
  NameRequest {binding = binding@RequestKeyBinding {key}, command} <- either (refuse . ("a malformed request: " <>) . tshow . take 120) pure $ J.eitherDecodeStrict body
  let (tag, limit) = commandScope command
  liftIO (requestToken http limit req) >>= mapM_ (throwError . NRRateLimited)
  owner <- liftIO (checkBinding now tag binding) >>= either refuse pure
  signature <- maybe (refuse "an unreadable signature") pure $ header "simplex-signature" >>= eitherToMaybe . parseAll strP
  unless (C.verify' key signature $ requestMessage session (rawPathInfo req) body) $ refuse "the signature is not the request key's"
  pure (owner, command)
  where
    header name = lookup name (requestHeaders req)
    refuse :: Text -> ExceptT NameRefusal IO a
    refuse why = liftIO (logNote $ "POST /api/names refused: " <> why) >> throwError NRBadRequest
