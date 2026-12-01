{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module StoreService.Web.Names (Route (..), namesRoutes, namesApp, nameCheckApp) where

import Data.Aeson ((.:), (.=))
import qualified Data.Aeson as J
import qualified Data.Aeson.Types as JT
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Types (Method, status200)
import Network.Wai (Application, Request, ResponseReceived, mapResponseHeaders, pathInfo)
import Simplex.Chat.Badges.Code (maxNameLength)
import StoreService.Names.Env (NamesEnv (..))
import StoreService.Names.Orders (ordersEnv)
import StoreService.Names.Phases (RegistrationId (..))
import StoreService.Names.Unavailable (Unavailable, unavailableName)
import StoreService.Store.Invoices (currentSecond)
import StoreService.Names.View (NameRefusal (..))
import StoreService.Web.Http (HttpEnv, Limit, Respond, badRequest, checkLimit, codeLimit, createLimit, findLimit, holdMicros, jsonResponse, limited, limitedWith, maxBodyBytes, only, previewLimit, readBoundedBody, readLimit, recordsLimit, searchLimit)
import StoreService.Web.Names.Codes (codeCheckHandler)
import StoreService.Web.Names.Orders (legacyCodeOrderHandler, refusalResponse)
import StoreService.Web.Names.Owner (legacyFindHandler, legacySelectNameHandler)
import StoreService.Web.Names.Records (recordsHandler)
import StoreService.Web.Names.Registration (registrationHandler, retryHandler, revealHandler)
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
  ["api", "registration", rid] -> Just Route {rMethod = "GET", rLimit = readLimit, rHandler = registrationHandler (ordersEnv env) http holdMicros (RegistrationId rid)}
  ["api", "registration", rid, "name"] -> Just Route {rMethod = "POST", rLimit = createLimit, rHandler = legacySelectNameHandler (ordersEnv env) neProviders neWaiters (RegistrationId rid)}
  ["api", "registration", rid, "reveal"] -> Just Route {rMethod = "POST", rLimit = readLimit, rHandler = revealHandler (ordersEnv env) (RegistrationId rid)}
  ["api", "registration", rid, "retry"] -> Just Route {rMethod = "POST", rLimit = createLimit, rHandler = retryHandler (ordersEnv env) (RegistrationId rid)}
  _ -> Nothing

-- | Nothing for a path no route knows. The limit is taken only once the route and the method match.
namesApp :: HttpEnv -> ([Text] -> Maybe Route) -> Request -> Respond -> Maybe (IO ResponseReceived)
namesApp http routes req respond = serve <$> routes (pathInfo req)
  where
    serve Route {rMethod, rLimit, rHandler} =
      only rMethod req respond $ limitedWith (refusalResponse . NRRateLimited) http rLimit req respond $ rHandler req respond

nameCheckApp :: HttpEnv -> Unavailable -> Application
nameCheckApp http unavailable req respond =
  only "POST" req answer $ limited http checkLimit req answer $ do
    body <- readBoundedBody maxBodyBytes req
    case body >>= J.decode >>= JT.parseMaybe (.: "label") of
      Nothing -> answer badRequest
      Just label -> do
        listed <- if T.length label > maxNameLength then pure True else unavailableName unavailable label
        answer $ jsonResponse status200 $ J.object ["unavailable" .= listed]
  where
    answer = respond . mapResponseHeaders (("Access-Control-Allow-Origin", "https://app.simplex.domains") :)
