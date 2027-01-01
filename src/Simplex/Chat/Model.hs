{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}

module Simplex.Chat.Model where

import Control.Concurrent.STM (retry)
import Control.Monad (forM_, unless)
import Control.Monad.Except (liftEither, runExceptT, throwError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.IO.Unlift (MonadUnliftIO (..))
import Control.Monad.Reader (ask, runReaderT)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Simplex.Chat.Controller
import Simplex.Chat.Remote (getRemoteHostClient, liftRH)
import Simplex.Chat.Remote.API (RemoteReply (RPInitialData, RPUserSubs), RemoteRequest (RQInitialData, RQUserSubs))
import Simplex.Chat.Remote.Protocol (remoteRequest)
import Simplex.Chat.Remote.Types
import Simplex.Chat.Types (User (..), aUserId)
import Simplex.Core.Interface.Types
import Simplex.Core.UI.Model (newUIController, runUI)
import Simplex.Messaging.Agent.Protocol (UserId)
import Simplex.Messaging.Util (tshow)
import UnliftIO.Async (async, uninterruptibleCancel)
import qualified UnliftIO.Exception as E
import UnliftIO.STM

newtype CoreM a = CoreM {runCoreM :: CM' a}
  deriving (Functor, Applicative, Monad, MonadIO)

instance MonadUnliftIO CoreM where
  withRunInIO inner = CoreM $ withRunInIO $ \run -> inner (run . runCoreM)

instance CoreApi CoreM where
  initialData zone = CoreM $ case zone of
    Nothing -> do
      cc@ChatController {coreUI} <- ask
      atomically $
        readTVar coreUI >>= \case
          Just CoreUI {ownEvents} -> ownInitialData cc <* writeTVar ownEvents True
          Nothing -> retry
    Just rhId -> runOrThrow $ do
      c@RemoteHostClient {modelEventsStarted} <- getRemoteHostClient rhId
      remoteReply rhId c RQInitialData >>= \case
        RPInitialData d -> d <$ atomically (writeTVar modelEventsStarted True)
        r -> throwError $ unexpectedReply rhId r
  userSubsTotals zone known = CoreM $ case zone of
    Nothing -> ask >>= \cc -> liftIO $ waitSubsTotals cc known
    Just rhId -> runOrThrow $ do
      c <- getRemoteHostClient rhId
      remoteReply rhId c (RQUserSubs known) >>= \case
        RPUserSubs totals -> pure totals
        r -> throwError $ unexpectedReply rhId r

remoteReply :: RemoteHostId -> RemoteHostClient -> RemoteRequest -> CM RemoteReply
remoteReply rhId c req = liftEither =<< liftRH rhId (remoteRequest c req)

unexpectedReply :: RemoteHostId -> RemoteReply -> ChatError
unexpectedReply rhId r = ChatErrorRemoteHost (RHId rhId) $ RHEProtocolError $ RPEUnexpectedResponse $ tshow r

runOrThrow :: CM a -> CM' a
runOrThrow action = runExceptT action >>= either E.throwIO pure

startModel :: CM' ()
startModel = do
  ChatController {coreUI, remoteHostSessions, currentRemoteHost} <- ask
  E.mask $ \restore -> do
    uiController <- liftIO newUIController
    ownEvents <- newTVarIO False
    registered <- newEmptyTMVarIO
    uiRunner <- async . restore $ atomically (readTMVar registered) >> runCoreM (runReaderT runUI uiController)
    started <- atomically $
      readTVar coreUI >>= \case
        Just _ -> pure False
        Nothing -> do
          writeTVar coreUI $ Just CoreUI {uiController, uiRunner, ownEvents}
          sessions <- readTVar remoteHostSessions
          forM_ [rhId | (RHId rhId, (_, RHSessionConnected {})) <- M.assocs sessions] $ onZoneStarted uiController . Just
          readTVar currentRemoteHost >>= onShownZone uiController
          True <$ putTMVar registered ()
    unless started $ uninterruptibleCancel uiRunner

stopModel :: ChatController -> IO ()
stopModel ChatController {coreUI} = atomically (swapTVar coreUI Nothing) >>= mapM_ (uninterruptibleCancel . uiRunner)

hiddenEntry :: User -> (UserId, Bool)
hiddenEntry u@User {viewPwdHash} = (aUserId u, isJust viewPwdHash)
