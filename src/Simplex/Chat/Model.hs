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
import Control.Concurrent.STM (retry, throwSTM)
import Control.Logger.Simple (logError)
import Control.Monad (foldM_, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import Data.Functor (($>))
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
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
import Simplex.Chat.Remote.API (ACallValue (..), ADataCall (..), DataCall (..), RemoteRequest (..), callKey)
import Simplex.Chat.Remote.Protocol (remoteRequest)
import Simplex.Chat.Remote.Types (RHKey (..), RemoteHostClient (..), RemoteHostId, RemoteHostSession (..))
import Simplex.Chat.Types (User (..), aUserId)
import Simplex.Messaging.Agent.Client (AgentClient, SMPServerSubs (..), getAgentSubsTotal)
import Simplex.Messaging.Agent.Protocol (UserId)
import qualified Simplex.Messaging.TMap as TM
import Simplex.Messaging.Util (tryAllErrors', tshow)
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

data CallNotObserved = CallNotObserved RemoteHostId ADataCall
  deriving (Show)

instance E.Exception CallNotObserved

runModelWriter :: ModelWriter -> CM' ()
runModelWriter = \case
  SubsTotalWriter -> do
    cc <- ask
    liftIO $ followChanges cc (readSubsTotal cc) (writeSubsTotal 0) `E.catch` (\(e :: E.SomeException) -> logError $ "model writer stopped: " <> tshow e)

readSubsTotal :: ChatController -> STM SubsTotal
readSubsTotal cc = do
  activeId <- callData cc DCActiveUser
  hidden <- callData cc DCHiddenUsers
  uncurry SubsTotal <$> callData cc (DCSubsTotal $ countedUserIds activeId hidden)

followChanges :: Eq a => ChatController -> STM a -> (a -> IO ()) -> IO ()
followChanges cc source write = follow Nothing
  where
    follow last_ =
      E.try (atomically $ source >>= \v -> if Just v == last_ then retry else pure v) >>= \case
        Left (CallNotObserved rhId call) -> observeRemoteCall cc rhId call >> follow last_
        Right v -> do
          write v
          threadDelay 100000
          follow (Just v)

callData :: ChatController -> DataCall a -> STM a
callData cc@ChatController {currentRemoteHost, remoteHostSessions} call =
  readTVar currentRemoteHost >>= \case
    Nothing -> callLocal cc call
    Just rhId ->
      TM.lookup (RHId rhId) remoteHostSessions >>= \case
        Just (_, RHSessionConnected {rhClient = RemoteHostClient {callReplicas}}) ->
          TM.lookup (callKey call) callReplicas >>= \case
            Nothing -> throwSTM $ CallNotObserved rhId $ ADataCall call
            Just replica ->
              readTVar replica >>= \case
                Just (ACallValue call' v) | Just Refl <- testEquality call call' -> pure v
                _ -> retry
        _ -> retry

callLocal :: ChatController -> DataCall a -> STM a
callLocal ChatController {smpAgent, currentUser, usersHidden} = \case
  DCActiveUser -> fmap aUserId <$> readTVar currentUser
  DCHiddenUsers -> readTVar usersHidden
  DCSubsTotal userIds -> getAgentSubsTotal smpAgent userIds

observeRemoteCall :: ChatController -> RemoteHostId -> ADataCall -> IO ()
observeRemoteCall ChatController {remoteHostSessions} rhId (ADataCall call) =
  atomically (TM.lookup (RHId rhId) remoteHostSessions) >>= \case
    Just (_, RHSessionConnected {rhClient = c@RemoteHostClient {callReplicas}}) -> do
      void $ TM.lookupOrInsertIO (callKey call) (newTVar Nothing) callReplicas
      tryAllErrors' (remoteRequest c $ RQObserve $ ADataCall call) >>= either (logError . ("remote call not observed: " <>) . tshow) pure
    _ -> pure ()

writeSubsTotal :: Int64 -> SubsTotal -> IO ()
writeSubsTotal eid SubsTotal {subs = SMPServerSubs {ssActive, ssPending}, hasSession} = tryPut 1000
  where
    tryPut pause = do
      r <- c_chat_model_put_subs_total eid (fromIntegral ssActive) (fromIntegral ssPending) (if hasSession then 1 else 0)
      when (r < 0) $ E.throwIO $ userError $ "chat_model_put_subs_total returned " <> show r
      when (r == 0) $ threadDelay pause >> tryPut (min 16000 $ 2 * pause)

currentSubsTotal :: AgentClient -> TVar (Map UserId Bool) -> Maybe UserId -> STM SubsTotal
currentSubsTotal a hiddenVar activeId = do
  hidden <- readTVar hiddenVar
  uncurry SubsTotal <$> getAgentSubsTotal a (countedUserIds activeId hidden)

countedUserIds :: Maybe UserId -> Map UserId Bool -> [UserId]
countedUserIds activeId hidden = maybe id (:) activeId [uId | (uId, False) <- M.assocs hidden, Just uId /= activeId]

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
