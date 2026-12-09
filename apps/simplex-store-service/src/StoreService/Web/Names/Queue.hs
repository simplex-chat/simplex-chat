{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module StoreService.Web.Names.Queue (QueueStep (..), runInvoiceQueue, queuePass) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.STM (atomically, modifyTVar', readTVar, readTVarIO, writeTVar)
import Control.Logger.Simple (logError, logWarn)
import Control.Monad (forM_, forever)
import Data.Functor ((<&>))
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing)
import Data.Time.Clock (addUTCTime)
import Simplex.Messaging.Agent.Store.Common (withTransaction)
import Simplex.Messaging.Encoding.String (textEncode)
import Simplex.Messaging.Util (catchOwn', tshow)
import StoreService.Config (NamesConfig (..), SaleConfig (..), ServiceConfig)
import StoreService.Names.Orders (OrdersEnv (..))
import StoreService.Names.Phases (RegistrationId (..))
import StoreService.Names.Sale (SaleState (..), keptRetrySeconds, saleOpen)
import StoreService.Names.Store (NameRegistrationOrder (..), OrderPayment (..), OrderPhase (..), getRegistration, getSaleOn, nextWaiting, testOrdersDue, waitingByMethod)
import StoreService.Names.Turns (withRegistrationTurn)
import StoreService.Providers (Methods (..), Provider (..), providerMethods)
import StoreService.Web.Http (HttpEnv)
import StoreService.Web.Names.Orders (Invoicing (..), invoiceWaiting)

data QueueStep = QSDone Invoicing | QSGone
  deriving (Eq, Show)

passMicros :: Int
passMicros = 1000000

keptMicros :: Int
keptMicros = 5000000

runInvoiceQueue :: OrdersEnv -> HttpEnv -> ServiceConfig -> [Provider] -> SaleConfig -> IO ()
runInvoiceQueue env http cfg providers sale =
  forever $
    (queuePass env http cfg providers sale >>= threadDelay . nextPass)
      `catchOwn'` \e -> logError ("names queue: the pass failed; the next pass will run: " <> tshow e) >> threadDelay keptMicros
  where
    nextPass steps
      | null steps = passMicros
      | otherwise = case [seconds | QSDone (INLimited seconds) <- steps] of
          seconds : _ -> seconds * 1000000
          []
            | any moved steps -> 0
            | otherwise -> keptMicros
    moved = \case
      QSDone INKept -> False
      _ -> True

queuePass :: OrdersEnv -> HttpEnv -> ServiceConfig -> [Provider] -> SaleConfig -> IO [QueueStep]
queuePass env@OrdersEnv {oeStore, oeNow, oeReport, oeConfig = NamesConfig {nSale}, oeSale = SaleState {ssKept, ssView, ssUnprovided}, oeMethods = Methods {msAvailable}} http cfg providers sale@SaleConfig {scInvoicesAtOnce, scTestingToken} = do
  now <- oeNow
  kept <- M.filter (> now) <$> readTVarIO ssKept
  listed <- readTVarIO msAvailable
  let due = take scInvoicesAtOnce . filter (`M.notMember` kept)
  (byMethod, batch) <- withTransaction oeStore $ \db -> do
    saleOn <- getSaleOn db
    waiting <- waitingByMethod db
    atomically $ writeTVar ssView $ Just (saleOn, sum (map snd waiting))
    (,) waiting
      <$> if
        | saleOpen sale (saleOn || isNothing nSale) now -> due <$> nextWaiting db listed (scInvoicesAtOnce + M.size kept)
        | isNothing scTestingToken -> pure []
        | otherwise -> due <$> testOrdersDue db now
  alertUnprovided byMethod
  steps <- forConcurrently batch $ \rid -> queueStep env http cfg providers rid `catchOwn'` \e -> QSDone INKept <$ logError ("names queue: order " <> ridText rid <> " failed: " <> tshow e)
  atomically $ modifyTVar' ssKept $ \m -> foldr (keep now) (M.filter (> now) m) (zip batch steps)
  pure steps
  where
    keep now (rid, step) = case step of
      QSDone INKept -> M.insert rid (addUTCTime keptRetrySeconds now)
      QSDone (INLimited _) -> id
      _ -> M.delete rid
    ridText (RegistrationId t) = t
    alertUnprovided byMethod = do
      let provided = concatMap (providerMethods . pProvider) providers
          unprovided = [(m, n) | (Just m, n) <- byMethod, m `notElem` provided]
      new <- atomically $ do
        alerted <- readTVar ssUnprovided
        writeTVar ssUnprovided $ map fst unprovided
        pure $ filter ((`notElem` alerted) . fst) unprovided
      forM_ new $ \(m, n) -> do
        let alert = "names queue: " <> tshow n <> " waiting orders of " <> textEncode m <> " are passed over, as no provider is configured for it"
        logWarn alert
        oeReport alert

queueStep :: OrdersEnv -> HttpEnv -> ServiceConfig -> [Provider] -> RegistrationId -> IO QueueStep
queueStep env@OrdersEnv {oeStore, oeTurns} http cfg providers rid =
  withTransaction oeStore (`getRegistration` rid) >>= \case
    Just r@NameRegistrationOrder {nrPhase = OWaiting, nrPayment = OPAwaiting _} ->
      withRegistrationTurn oeStore oeTurns r inTurn <&> \case
        Just (Right (Just done)) -> QSDone done
        _ -> QSGone
    _ -> pure QSGone
  where
    inTurn = \case
      r@NameRegistrationOrder {nrPhase = OWaiting, nrPayment = OPAwaiting method} -> Just <$> invoiceWaiting env http cfg providers method r
      _ -> pure Nothing
