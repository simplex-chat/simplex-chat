{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module StoreService.Web.Names.Queue (QueueStep (..), runInvoiceQueue, queuePass) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO, writeTVar)
import Control.Logger.Simple (logError)
import Control.Monad (forever)
import Data.Functor ((<&>))
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing)
import Data.Time.Clock (addUTCTime)
import Simplex.Messaging.Agent.Store.Common (withTransaction)
import Simplex.Messaging.Util (catchOwn', tshow)
import StoreService.Config (NamesConfig (..), SaleConfig (..), ServiceConfig)
import StoreService.Names.Orders (OrdersEnv (..))
import StoreService.Names.Phases (RegistrationId (..))
import StoreService.Names.Sale (SaleState (..), keptRetrySeconds, saleOpen)
import StoreService.Names.Store (NamePhase (..), NameRegistrationOrder (..), OrderPayment (..), OrderPhase (..), getRegistration, getSaleOn, nextWaiting, phaseCount, testOrdersDue)
import StoreService.Names.Turns (withRegistrationTurn)
import StoreService.Providers (Methods (..), Provider)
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
queuePass env@OrdersEnv {oeStore, oeNow, oeConfig = NamesConfig {nSale}, oeSale = SaleState {ssKept, ssView}, oeMethods = Methods {msAvailable}} http cfg providers sale@SaleConfig {scInvoicesAtOnce, scTestingToken} = do
  now <- oeNow
  kept <- M.filter (> now) <$> readTVarIO ssKept
  listed <- readTVarIO msAvailable
  let due = take scInvoicesAtOnce . filter (`M.notMember` kept)
  batch <- withTransaction oeStore $ \db -> do
    saleOn <- getSaleOn db
    waiting <- phaseCount db PWaiting
    atomically $ writeTVar ssView $ Just (saleOn, waiting)
    if
      | saleOpen sale (saleOn || isNothing nSale) now -> due <$> nextWaiting db listed (scInvoicesAtOnce + M.size kept)
      | isNothing scTestingToken -> pure []
      | otherwise -> due <$> testOrdersDue db now
  steps <- forConcurrently batch $ \rid -> queueStep env http cfg providers rid `catchOwn'` \e -> QSDone INKept <$ logError ("names queue: order " <> ridText rid <> " failed: " <> tshow e)
  atomically $ modifyTVar' ssKept $ \m -> foldr (keep now) (M.filter (> now) m) (zip batch steps)
  pure steps
  where
    keep now (rid, step) = case step of
      QSDone INKept -> M.insert rid (addUTCTime keptRetrySeconds now)
      QSDone (INLimited _) -> id
      _ -> M.delete rid
    ridText (RegistrationId t) = t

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
