{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module StoreService.Web.Names.Queue (QueueStep (..), runInvoiceQueue, queuePass) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (forConcurrently)
import Control.Logger.Simple (logError)
import Control.Monad (forever)
import Data.Functor ((<&>))
import Simplex.Messaging.Agent.Store.Common (withTransaction)
import Simplex.Messaging.Util (catchOwn', tshow)
import StoreService.Config (SaleConfig (..), ServiceConfig)
import StoreService.Names.Orders (OrdersEnv (..))
import StoreService.Names.Phases (RegistrationId)
import StoreService.Names.Sale (invoiceableTester, saleOpen)
import StoreService.Names.Store (NameRegistrationOrder (..), OrderPayment (..), OrderPhase (..), getRegistration, getSaleOn, nextWaiting, testersDue)
import StoreService.Names.Turns (withRegistrationTurn)
import StoreService.Providers (Provider)
import StoreService.Web.Http (HttpEnv, invoicesLimit, takeToken)
import StoreService.Web.Names.Orders (Invoicing (..), invoiceWaiting)

data QueueStep = QSDone Invoicing | QSGone | QSLimited Int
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
      | otherwise = case [seconds | QSLimited seconds <- steps] of
          seconds : _ -> seconds * 1000000
          []
            | any moved steps -> 0
            | otherwise -> keptMicros
    moved = \case
      QSDone INKept -> False
      QSLimited _ -> False
      _ -> True

queuePass :: OrdersEnv -> HttpEnv -> ServiceConfig -> [Provider] -> SaleConfig -> IO [QueueStep]
queuePass env@OrdersEnv {oeStore, oeNow} http cfg providers sale@SaleConfig {scInvoicesAtOnce, scTestingTokens} = do
  now <- oeNow
  batch <- withTransaction oeStore $ \db -> do
    saleOn <- getSaleOn db
    if
      | saleOpen sale saleOn now -> nextWaiting db scInvoicesAtOnce
      | null scTestingTokens -> pure []
      | otherwise -> take scInvoicesAtOnce . map fst . filter (invoiceableTester sale . snd) <$> testersDue db now
  forConcurrently batch $ queueStep env http cfg providers

queueStep :: OrdersEnv -> HttpEnv -> ServiceConfig -> [Provider] -> RegistrationId -> IO QueueStep
queueStep env@OrdersEnv {oeStore, oeTurns} http cfg providers rid =
  withTransaction oeStore (`getRegistration` rid) >>= \case
    Just r@NameRegistrationOrder {nrPhase = OWaiting, nrPayment = OPAwaiting method} ->
      takeToken http (invoicesLimit method) "" >>= \case
        Just seconds -> pure $ QSLimited seconds
        Nothing ->
          withRegistrationTurn oeStore oeTurns r inTurn <&> \case
            Just (Right (Just done)) -> QSDone done
            _ -> QSGone
    _ -> pure QSGone
  where
    inTurn = \case
      r@NameRegistrationOrder {nrPhase = OWaiting, nrPayment = OPAwaiting method} -> Just <$> invoiceWaiting env cfg providers method r
      _ -> pure Nothing
