{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeOperators #-}

module Simplex.Chat.Model where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (orElse, retry, throwSTM)
import Control.Logger.Simple (logError)
import Control.Monad (foldM_, forM_, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import Control.Monad.State.Strict (StateT, lift, modify', runStateT)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import Data.Functor (($>))
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Type.Equality (testEquality, (:~:) (Refl))
import Data.Word (Word32, Word8)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytesAligned)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (Storable (..))
import Language.Haskell.TH.Syntax (ForeignSrcLang (LangC), addDependentFile, addForeignFilePath)
import Simplex.Chat.Controller (CM', ChatController (..), ModelWriters (..))
import Simplex.Chat.Model.Types
import Simplex.Chat.Remote.API (ACallValue (..), ADataCall (..), DataCall (..), RemoteRequest (..))
import Simplex.Chat.Remote.Types (CallReplica (..), RHKey (..), RemoteHostClient (..), RemoteHostId, RemoteHostSession (..))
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

type CallsRead = Set (RemoteHostId, ADataCall)

data CallNotObserved = CallNotObserved RemoteHostId ADataCall
  deriving (Show)

instance E.Exception CallNotObserved

runModelWriter :: ModelWriter -> CM' ()
runModelWriter = \case
  SubsTotalWriter -> do
    cc <- ask
    liftIO $ followChanges cc (readSubsTotal cc) (writeSubsTotal 0) `E.catch` (\(e :: E.SomeException) -> logError $ "model writer stopped: " <> tshow e)

readSubsTotal :: ChatController -> StateT CallsRead STM SubsTotal
readSubsTotal cc = callData cc =<< subsTotalCall <$> callData cc DCActiveUser <*> callData cc DCHiddenUsers

followChanges :: Eq a => ChatController -> StateT CallsRead STM a -> (a -> IO ()) -> IO ()
followChanges cc@ChatController {currentRemoteHost} source write = follow Nothing S.empty
  where
    follow last_ callsRead =
      E.try (atomically change) >>= \case
        Left (CallNotObserved rhId call) -> observeRemoteCall cc rhId call >> follow last_ (S.insert (rhId, call) callsRead)
        Right (rhId_, v, callsRead')
          | Just v == last_ -> follow last_ callsRead'
          | otherwise -> write v >> pause rhId_ >> follow (Just v) callsRead'
      where
        change = do
          rhId_ <- readTVar currentRemoteHost
          (v, callsRead') <- runStateT source S.empty
          when (Just v == last_ && callsRead' == callsRead) retry
          updateCallReaders cc callsRead callsRead'
          pure (rhId_, v, callsRead')
    pause rhId_ = do
      expired <- registerDelay 100000
      atomically $ (readTVar expired >>= checkSTM) `orElse` (readTVar currentRemoteHost >>= checkSTM . (/= rhId_))

callData :: ChatController -> DataCall a -> StateT CallsRead STM a
callData cc@ChatController {currentRemoteHost} call =
  lift (readTVar currentRemoteHost) >>= \case
    Nothing -> lift $ callLocal cc call
    Just rhId -> do
      v <- lift $ callReplica cc rhId call
      v <$ modify' (S.insert (rhId, ADataCall call))

callLocal :: ChatController -> DataCall a -> STM a
callLocal ChatController {smpAgent, currentUser, usersHidden} = \case
  DCActiveUser -> fmap aUserId <$> readTVar currentUser
  DCHiddenUsers -> readTVar usersHidden
  DCSubsTotal userIds -> uncurry SubsTotal <$> getAgentSubsTotal smpAgent (S.toList userIds)

callReplica :: ChatController -> RemoteHostId -> DataCall a -> STM a
callReplica cc rhId call =
  connectedClient cc rhId >>= \case
    Nothing -> retry
    Just RemoteHostClient {callReplicas} ->
      TM.lookup (ADataCall call) callReplicas >>= \case
        Nothing -> throwSTM $ CallNotObserved rhId $ ADataCall call
        Just CallReplica {replicaValue} ->
          readTVar replicaValue >>= \case
            Nothing -> retry
            Just (ACallValue call' v) -> case testEquality call call' of
              Just Refl -> pure v
              Nothing -> throwSTM $ userError $ "replica of " <> show call <> " holds the value of " <> show call'

connectedClient :: ChatController -> RemoteHostId -> STM (Maybe RemoteHostClient)
connectedClient ChatController {remoteHostSessions} rhId =
  TM.lookup (RHId rhId) remoteHostSessions >>= \case
    Just (_, RHSessionConnected {rhClient}) -> pure $ Just rhClient
    _ -> pure Nothing

observeRemoteCall :: ChatController -> RemoteHostId -> ADataCall -> IO ()
observeRemoteCall cc rhId call = atomically $ do
  client_ <- connectedClient cc rhId
  forM_ client_ $ \RemoteHostClient {callReplicas, callRequests} ->
    TM.lookup call callReplicas >>= \case
      Just CallReplica {replicaReaders} -> modifyTVar' replicaReaders (+ 1)
      Nothing -> do
        replica <- CallReplica <$> newTVar Nothing <*> newTVar 1
        TM.insert call replica callReplicas
        writeTQueue callRequests $ RQObserve call

updateCallReaders :: ChatController -> CallsRead -> CallsRead -> STM ()
updateCallReaders cc old new = do
  mapM_ (addCallReader cc) $ S.difference new old
  mapM_ (removeCallReader cc) $ S.difference old new

addCallReader :: ChatController -> (RemoteHostId, ADataCall) -> STM ()
addCallReader cc (rhId, call) = do
  client_ <- connectedClient cc rhId
  forM_ client_ $ \RemoteHostClient {callReplicas} ->
    TM.lookup call callReplicas >>= mapM_ (\CallReplica {replicaReaders} -> modifyTVar' replicaReaders (+ 1))

removeCallReader :: ChatController -> (RemoteHostId, ADataCall) -> STM ()
removeCallReader cc (rhId, call) = do
  client_ <- connectedClient cc rhId
  forM_ client_ $ \RemoteHostClient {callReplicas, callRequests} -> do
    replica_ <- TM.lookup call callReplicas
    forM_ replica_ $ \CallReplica {replicaReaders} -> do
      modifyTVar' replicaReaders (subtract 1)
      readers <- readTVar replicaReaders
      when (readers == 0) $ do
        TM.delete call callReplicas
        writeTQueue callRequests $ RQDrop call

writeSubsTotal :: Int64 -> SubsTotal -> IO ()
writeSubsTotal eid SubsTotal {subs = SMPServerSubs {ssActive, ssPending}, hasSession} = tryPut 1000
  where
    tryPut pause = do
      r <- c_chat_model_put_subs_total eid (fromIntegral ssActive) (fromIntegral ssPending) (if hasSession then 1 else 0)
      when (r < 0) $ E.throwIO $ userError $ "chat_model_put_subs_total returned " <> show r
      when (r == 0) $ threadDelay pause >> tryPut (min 16000 $ 2 * pause)

currentSubsTotal :: ChatController -> Maybe UserId -> STM SubsTotal
currentSubsTotal cc activeId = callLocal cc . subsTotalCall activeId =<< callLocal cc DCHiddenUsers

subsTotalCall :: Maybe UserId -> Map UserId Bool -> DataCall SubsTotal
subsTotalCall activeId = DCSubsTotal . countedUserIds activeId

countedUserIds :: Maybe UserId -> Map UserId Bool -> Set UserId
countedUserIds activeId = maybe id S.insert activeId . M.keysSet . M.filter not

hiddenEntry :: User -> (UserId, Bool)
hiddenEntry u@User {viewPwdHash} = (aUserId u, isJust viewPwdHash)

applyWrites :: [ModelWrite] -> IO Int
applyWrites ws =
  allocaBytesAligned (24 * length ws) 8 $ \wp ->
    allocaBytesAligned (max 16 $ sum [B.length b | MWPut _ _ b <- ws]) 16 $ \bp -> do
      foldM_ (pokeWrite wp bp) 0 (zip [0 ..] ws)
      r <- c_chat_model_apply wp (fromIntegral $ length ws) bp
      when (r < 0) $ E.throwIO $ userError $ "chat_model_apply returned " <> show r
      pure $ fromIntegral r
  where
    pokeWrite :: Ptr Word8 -> Ptr Word8 -> Int -> (Int, ModelWrite) -> IO Int
    pokeWrite wp bp off (i, w) = case w of
      MWPut t eid b -> do
        pokeEntry t 1 eid off (B.length b)
        BU.unsafeUseAsCString b $ \s -> copyBytes (bp `plusPtr` off) (castPtr s) (B.length b)
        pure $ off + B.length b
      MWDelete t eid -> pokeEntry t 2 eid 0 0 $> off
      where
        pokeEntry :: Word32 -> Word32 -> Int64 -> Int -> Int -> IO ()
        pokeEntry t op eid o n = do
          let p = wp `plusPtr` (24 * i) :: Ptr Word8
          pokeByteOff p 0 t
          pokeByteOff p 4 op
          pokeByteOff p 8 eid
          pokeByteOff p 16 (fromIntegral o :: Word32)
          pokeByteOff p 20 (fromIntegral n :: Word32)

foreign import ccall unsafe "chat_model_open" c_chat_model_open :: Word32 -> IO CInt

foreign import ccall unsafe "chat_model_close" c_chat_model_close :: IO ()

foreign import ccall safe "chat_model_apply" c_chat_model_apply :: Ptr Word8 -> Word32 -> Ptr Word8 -> IO CInt

foreign import capi safe "chat_model.h chat_model_put_subs_total" c_chat_model_put_subs_total :: Int64 -> Int64 -> Int64 -> CInt -> IO CInt
