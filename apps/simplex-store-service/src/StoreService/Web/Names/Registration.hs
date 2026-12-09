{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

module StoreService.Web.Names.Registration
  ( legacyRegistrationHandler,
    registrationHandler,
    legacyRevealHandler,
    revealHandler,
    retryHandler,
    cancelWaitingHandler,
    registrationChanged,
    registrationRefusal,
    heldFor,
    versionParam,
  )
where

import Control.Concurrent.STM (atomically)
import qualified Control.Exception as E
import Control.Logger.Simple (logNote)
import Control.Monad (join)
import qualified Data.Aeson as J
import Data.Int (Int64)
import Data.Maybe (maybeToList)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime, diffUTCTime)
import Network.HTTP.Types (status200)
import Network.Wai (Request, ResponseReceived, queryString)
import Simplex.Messaging.Agent.Store.Common (withTransaction)
import Simplex.Messaging.Parsers (parseAll)
import Simplex.Messaging.SystemTime (roundedToUTCTime)
import Simplex.Messaging.Util (eitherToMaybe, tshow)
import StoreService.Config (boundedDecimal)
import StoreService.Names.Orders (OrderRefusal (..), OrdersEnv (..), WriteRefusal (..), noteRead, orderFieldsOf, versionWritten)
import StoreService.Names.Phases (RegistrationId (..), awaitChange, publish)
import StoreService.Names.Reveal (RevealRequest, checkReveal, isRepeat)
import StoreService.Names.Store (BrokenInvariant (..), Commit (..), FailReason (..), InvoiceClose (..), NameRegistrationOrder (..), OrderPhase (..), getRegistration, noHistory, updateRegistration)
import StoreService.Names.Turns (withRegistrationTurn)
import StoreService.Names.View (NameRefusal (..), RegistrationView, lapseMoment, lapsedAt, registrationVersion, registrationView)
import StoreService.Names.Worker (Retried (..), RetryRefusal (..), retryRegistration)
import StoreService.Web.Http (HttpEnv, Respond, holdsFullSeconds, jsonResponse, maxBodyBytes, readBoundedBody, withHoldSlot)
import StoreService.Orders (closeWaiting)
import StoreService.Web.Names.Orders (Requester (..), orderRefusal, ownedRegistration, refusalResponse, registrationAnswer)

legacyRegistrationHandler :: OrdersEnv -> HttpEnv -> Int -> RegistrationId -> Request -> Respond -> IO ResponseReceived
legacyRegistrationHandler env http hold rid req = registrationHandler env http hold RUnsigned rid (versionParam req)

-- | GET /api/registration/:id, held while its version is seenVersion.
registrationHandler :: OrdersEnv -> HttpEnv -> Int -> Requester -> RegistrationId -> Maybe Int64 -> Respond -> IO ResponseReceived
registrationHandler env@OrdersEnv {oeStore, oeConfig, oeContracts, oePhases, oeNow} http hold requester rid seenVersion respond =
  readNow >>= \case
    Nothing -> respond $ refusalResponse NRNotFound
    Just (now, r@NameRegistrationOrder {nrVersion})
      | seenVersion == Just nrVersion ->
          withHoldSlot http (awaitChange oePhases rid (registrationVersion oeStore rid) nrVersion (heldFor hold now $ maybeToList $ lapseMoment r))
            >>= maybe (respond $ refusalResponse $ NRRateLimited holdsFullSeconds) (const $ readNow >>= maybe (respond $ refusalResponse NRNotFound) answer)
      | otherwise -> answer (now, r)
  where
    readNow = oeNow >>= \now -> ownedRegistration env requester rid >>= traverse (\r -> (now, r) <$ noteRead oeStore now r)
    answer (now, r) = respond . jsonResponse status200 . J.toJSON =<< registrationView oeStore oeConfig oeContracts now r

-- | What a reveal decided in the name's turn, with the version it wrote; the publish and the answer come after the turn.
data RevealDecision
  = RDAccepted (Maybe Int64)
  | RDRefused OrderRefusal
  | RDChanged
  | RDGone

legacyRevealHandler :: OrdersEnv -> RegistrationId -> Request -> Respond -> IO ResponseReceived
legacyRevealHandler env rid req respond =
  readBoundedBody maxBodyBytes req >>= \case
    Just body -> case J.eitherDecode body of
      Right request -> revealHandler env RUnsigned rid request respond
      Left e -> logNote ("POST /api/registration/:id/reveal refused: a malformed reveal: " <> T.pack e) >> respond (refusalResponse NRBadRequest)
    Nothing -> logNote "POST /api/registration/:id/reveal refused: the body is over its size limit" >> respond (refusalResponse NRBadRequest)

-- | POST /api/registration/:id/reveal, its checks in the contract's order, from the stored commitment in the name's turn.
revealHandler :: OrdersEnv -> Requester -> RegistrationId -> RevealRequest -> Respond -> IO ResponseReceived
revealHandler env@OrdersEnv {oeStore, oeConfig, oeContracts, oeTurns, oePhases, oeNow} requester rid@(RegistrationId ridText) request respond =
  ownedRegistration env requester rid >>= \case
    Nothing -> respond $ refusalResponse NRNotFound
    Just r -> withRegistrationTurn oeStore oeTurns r decide >>= answer . maybe RDGone (either (const RDChanged) id)
  where
    decide r@NameRegistrationOrder {nrReveal} = do
      now <- oeNow
      case nrReveal of
        Just stored -> pure $ if isRepeat request stored then RDAccepted Nothing else RDRefused (ORBadRequest "another reveal is stored")
        Nothing -> case nrPhase r of
          OCommitted Commit {cmRevealBefore}
            | lapsedAt now r -> pure $ RDRefused (ORBadRequest "the commitment lapsed")
            | otherwise -> signed now (roundedToUTCTime cmRevealBefore) $ \rv -> r {nrReveal = Just rv}
          OFailed _ FRUnread -> signed now now $ \rv -> r {nrPhase = OQueued, nrHistory = noHistory, nrReveal = Just rv}
          _ -> pure $ RDRefused (ORBadRequest "the order is not committed")
      where
        signed now earliest accept =
          checkReveal oeConfig oeContracts now (nrOwner r) (orderFieldsOf r) (nrDisputeDays r) earliest request >>= \case
            Left refusal -> pure $ RDRefused refusal
            Right rv -> write now (RDAccepted . Just) (accept rv)
    write now decided r =
      withTransaction oeStore (\db -> versionWritten <$> updateRegistration db r now) >>= \case
        Right v -> pure $ decided v
        Left WRChanged -> pure RDChanged
        Left (WRRefused refusal) -> E.throwIO $ BrokenInvariant $ "registration " <> ridText <> " is live while it waits for its owner, yet its reveal was refused: " <> tshow refusal
    answer = \case
      RDAccepted v -> published v >> respond (jsonResponse status200 $ J.object [])
      RDRefused refusal -> do
        logNote ("POST /api/registration/:id/reveal refused: " <> tshow refusal)
        respond $ refusalResponse $ case refusal of
          ORNameCheckUnavailable -> NRProviderUnavailable
          _ -> orderRefusal refusal
      RDChanged -> respond . refusalResponse =<< registrationChanged env rid
      RDGone -> respond $ refusalResponse NRNotFound
    published = mapM_ (atomically . publish oePhases rid)

-- | POST /api/registration/:id/retry, a lapsed order committed again, in the name's turn; the publish and the answer come after the turn.
retryHandler :: OrdersEnv -> Requester -> RegistrationId -> Respond -> IO ResponseReceived
retryHandler env@OrdersEnv {oeStore, oeTurns, oePhases} requester rid respond =
  ownedRegistration env requester rid >>= \case
    Nothing -> respond $ refusalResponse NRNotFound
    Just r -> withRegistrationTurn oeStore oeTurns r (retryRegistration env) >>= maybe (respond $ refusalResponse NRNotFound) (answer . either (const RTChanged) id)
  where
    answer = \case
      RTWritten v -> do
        atomically $ publish oePhases rid v
        respond . maybe (refusalResponse NRNotFound) (jsonResponse status200 . J.toJSON) =<< currentView env rid
      RTChanged -> respond . refusalResponse =<< registrationChanged env rid
      RTRefused refusal -> do
        logNote ("POST /api/registration/:id/retry refused: " <> tshow refusal)
        respond $ refusalResponse $ retryRefusal refusal

cancelWaitingHandler :: OrdersEnv -> Requester -> RegistrationId -> Respond -> IO ResponseReceived
cancelWaitingHandler env@OrdersEnv {oeStore, oeTurns, oePhases, oeNow} requester rid respond =
  ownedRegistration env requester rid >>= \case
    Nothing -> respond $ refusalResponse NRNotFound
    Just r ->
      withRegistrationTurn oeStore oeTurns r cancel >>= \case
        Just (Right (Just v)) -> atomically (publish oePhases rid v) >> respond (registrationAnswer rid)
        Just _ -> respond . refusalResponse =<< registrationChanged env rid
        Nothing -> respond $ refusalResponse NRNotFound
  where
    cancel = \case
      current@NameRegistrationOrder {nrPhase = OWaiting} -> oeNow >>= \now -> withTransaction oeStore (\db -> closeWaiting db ICCancelled now current)
      _ -> pure Nothing

retryRefusal :: RetryRefusal -> NameRefusal
retryRefusal = \case
  RFNotLapsed -> NRBadRequest

-- | The registration's current view, for a request that lost the race to change it.
registrationChanged :: OrdersEnv -> RegistrationId -> IO NameRefusal
registrationChanged env = registrationRefusal env NRRegistrationChanged
{-# INLINE registrationChanged #-}

-- | A refusal with the registration's current view, so the page follows its state.
registrationRefusal :: OrdersEnv -> (RegistrationView -> NameRefusal) -> RegistrationId -> IO NameRefusal
registrationRefusal env refusal rid = maybe NRNotFound refusal <$> currentView env rid
{-# INLINE registrationRefusal #-}

-- | The registration's view as it reads now.
currentView :: OrdersEnv -> RegistrationId -> IO (Maybe RegistrationView)
currentView OrdersEnv {oeStore, oeConfig, oeContracts, oeNow} rid =
  withTransaction oeStore (`getRegistration` rid) >>= traverse (\r -> oeNow >>= \now -> registrationView oeStore oeConfig oeContracts now r)

-- | The hold, cut to end just past the next moment at which the answer changes with time alone.
heldFor :: Int -> UTCTime -> [UTCTime] -> Int
heldFor hold now moments = fromInteger $ minimum $ toInteger hold : [ceiling (diffUTCTime moment now * microsPerSecond) + 1 | moment <- moments, moment >= now]
  where
    microsPerSecond = 1000000

-- | Nothing unless seenVersion is a decimal version, so any other value answers at once.
versionParam :: Request -> Maybe Int64
versionParam req = join (lookup "seenVersion" $ queryString req) >>= eitherToMaybe . parseAll (boundedDecimal 0 maxBound)
{-# INLINE versionParam #-}
