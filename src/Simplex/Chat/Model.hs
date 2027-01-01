{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}

module Simplex.Chat.Model where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (orElse, retry)
import Control.Logger.Simple (logError)
import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Word (Word32)
import Foreign.C.Types (CInt (..))
import Language.Haskell.TH.Syntax (ForeignSrcLang (LangC), addDependentFile, addForeignFilePath)
import Simplex.Chat.Controller (CM', ChatController (..), ModelWriters (..))
import Simplex.Chat.Model.Types
import Simplex.Chat.Remote.API (HostData (..))
import Simplex.Chat.Remote.Types (RHKey (..), RemoteHostClient (..), RemoteHostId, RemoteHostSession (..))
import Simplex.Chat.Types (User (..), aUserId)
import Simplex.Messaging.Agent.Client (SMPServerSubs (..), getAgentSubsTotal)
import Simplex.Messaging.Agent.Protocol (UserId)
import qualified Simplex.Messaging.TMap as TM
import Simplex.Messaging.Util (tshow)
import UnliftIO.Async (async, uninterruptibleCancel)
import qualified UnliftIO.Exception as E
import UnliftIO.STM

$( do
     addForeignFilePath LangC "src/Simplex/Chat/Model/chat_model.c"
     mapM_ addDependentFile ["src/Simplex/Chat/Model/chat_model.c", "src/Simplex/Chat/Model/chat_model.h"]
     pure []
 )

data ModelWriter = SubsTotalWriter
  deriving (Eq, Show, Enum, Bounded)

startModel :: CM' ()
startModel = do
  ChatController {modelWriters} <- ask
  E.mask $ \restore ->
    readTVarIO modelWriters >>= \case
      Just _ -> pure ()
      Nothing ->
        liftIO (c_chat_model_open rootTypeCount) >>= \case
          0 -> do
            ws <- mapM (async . restore . runModelWriter) [minBound .. maxBound]
            atomically $ writeTVar modelWriters $ Just $ ModelWriters ws
          -1 -> logError "chat model is open by another controller"
          r -> logError ("chat model has another count of types: " <> tshow r)

stopModel :: ChatController -> IO ()
stopModel ChatController {modelWriters} =
  atomically (swapTVar modelWriters Nothing) >>= mapM_ (\(ModelWriters ws) -> mapM_ uninterruptibleCancel ws >> c_chat_model_close)

runModelWriter :: ModelWriter -> CM' ()
runModelWriter = \case
  SubsTotalWriter -> do
    cc <- ask
    liftIO $ followChanges cc (readSubsTotal cc) (uncurry $ writeSubsTotal 0) `E.catch` (\(e :: E.SomeException) -> logError $ "model writer stopped: " <> tshow e)

readSubsTotal :: ChatController -> STM (Maybe RemoteHostId, SubsTotal)
readSubsTotal cc@ChatController {currentRemoteHost} = do
  rhId_ <- readTVar currentRemoteHost
  d <- maybe (localData cc) (remoteData cc) rhId_
  pure (rhId_, countedSubsTotal d)

followChanges :: Eq a => ChatController -> STM a -> (a -> IO ()) -> IO ()
followChanges ChatController {currentRemoteHost} source write = follow Nothing
  where
    follow last_ = do
      (rhId_, v) <- atomically $ do
        rhId_ <- readTVar currentRemoteHost
        v <- source
        when (Just v == last_) retry
        pure (rhId_, v)
      write v >> pause rhId_ >> follow (Just v)
    pause rhId_ = do
      expired <- registerDelay 100000
      atomically $ (readTVar expired >>= checkSTM) `orElse` (readTVar currentRemoteHost >>= checkSTM . (/= rhId_))

localData :: ChatController -> STM HostData
localData ChatController {smpAgent, currentUser, usersHidden} = do
  activeId <- fmap aUserId <$> readTVar currentUser
  hidden <- readTVar usersHidden
  let userIds = maybe id S.insert activeId $ M.keysSet hidden
  subs <- sequence $ M.fromSet (\uId -> uncurry SubsTotal <$> getAgentSubsTotal smpAgent [uId]) userIds
  pure $ HostData activeId hidden subs

remoteData :: ChatController -> RemoteHostId -> STM HostData
remoteData ChatController {remoteHostSessions} rhId =
  TM.lookup (RHId rhId) remoteHostSessions >>= \case
    Just (_, RHSessionConnected {rhClient = RemoteHostClient {hostData}}) -> readTVar hostData >>= maybe retry pure
    _ -> retry

countedSubsTotal :: HostData -> SubsTotal
countedSubsTotal (HostData activeId hidden subs) =
  M.foldl' addSubsTotal (SubsTotal (SMPServerSubs 0 0) False) $ M.restrictKeys subs $ countedUserIds activeId hidden
  where
    addSubsTotal (SubsTotal (SMPServerSubs a p) s) (SubsTotal (SMPServerSubs a' p') s') = SubsTotal (SMPServerSubs (a + a') (p + p')) (s || s')

writeSubsTotal :: Int64 -> Maybe RemoteHostId -> SubsTotal -> IO ()
writeSubsTotal eid rhId_ SubsTotal {subs = SMPServerSubs {ssActive, ssPending}, hasSession} = tryPut 1000
  where
    tryPut pause = do
      r <- c_chat_model_put_subs_total eid (fromIntegral ssActive) (fromIntegral ssPending) (if hasSession then 1 else 0) (fromMaybe 0 rhId_)
      when (r < 0) $ E.throwIO $ userError $ "chat_model_put_subs_total returned " <> show r
      when (r == 0) $ threadDelay pause >> tryPut (min 16000 $ 2 * pause)

currentSubsTotal :: ChatController -> Maybe UserId -> STM SubsTotal
currentSubsTotal cc activeId = do
  HostData _ hidden subs <- localData cc
  pure $ countedSubsTotal $ HostData activeId hidden subs

countedUserIds :: Maybe UserId -> Map UserId Bool -> Set UserId
countedUserIds activeId = maybe id S.insert activeId . M.keysSet . M.filter not

hiddenEntry :: User -> (UserId, Bool)
hiddenEntry u@User {viewPwdHash} = (aUserId u, isJust viewPwdHash)

foreign import ccall unsafe "chat_model_open" c_chat_model_open :: Word32 -> IO CInt

foreign import ccall unsafe "chat_model_close" c_chat_model_close :: IO ()

foreign import capi safe "chat_model.h chat_model_put_subs_total" c_chat_model_put_subs_total :: Int64 -> Int64 -> Int64 -> CInt -> Int64 -> IO CInt
