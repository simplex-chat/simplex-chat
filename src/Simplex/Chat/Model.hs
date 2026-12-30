{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}

module Simplex.Chat.Model where

import Control.Concurrent (myThreadId, threadDelay)
import Control.Concurrent.STM (retry)
import Control.Logger.Simple (logError)
import Control.Monad (foldM_, forever, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.Functor (($>))
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Data.Word (Word32, Word8)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca, allocaBytesAligned)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (Storable (..))
import Language.Haskell.TH.Syntax (ForeignSrcLang (LangC), addDependentFile, addForeignFilePath)
import Simplex.Chat.Controller (CM', ChatController (..))
import Simplex.Chat.Model.Types
import Simplex.Chat.Types (User (..), aUserId)
import Simplex.Messaging.Agent.Client (AgentClient, getAgentSubsTotal)
import Simplex.Messaging.Agent.Protocol (UserId)
import Simplex.Messaging.Util (tshow)
import UnliftIO.Async (asyncThreadId)
import qualified UnliftIO.Exception as E
import UnliftIO.STM

$( do
     addForeignFilePath LangC "src/Simplex/Chat/Model/chat_model.c"
     mapM_ addDependentFile ["src/Simplex/Chat/Model/chat_model.c", "src/Simplex/Chat/Model/chat_model.h"]
     pure []
 )

runModelWriter :: CM' ()
runModelWriter = do
  ChatController {smpAgent, currentUser, usersHidden, modelWriterAsync} <- ask
  let writeChange = do
        last_ <- lookupSubsTotal
        t <- atomically $ do
          activeId <- fmap aUserId <$> readTVar currentUser
          totals <- currentSubsTotal smpAgent usersHidden activeId
          if Just totals == last_ then retry else pure totals
        applyWrites . (: []) . MWPut (rootTypeId RTSubsTotal) 0 =<< encodeBlock t
        threadDelay 100000
      stopped = do
        tid <- myThreadId
        atomically $ readTVar modelWriterAsync >>= mapM_ (\w -> when (asyncThreadId w == tid) $ writeTVar modelWriterAsync Nothing)
  liftIO $ E.bracket (c_chat_model_open rootTypeCount) (\r -> when (r == 0) c_chat_model_close >> stopped) $ \case
    0 -> forever writeChange `E.catch` (\(e :: E.SomeException) -> logError $ "model writer stopped: " <> tshow e)
    r -> logError ("chat model is open by another writer: " <> tshow r)

currentSubsTotal :: AgentClient -> TVar (Map UserId Bool) -> Maybe UserId -> STM SubsTotal
currentSubsTotal a hiddenVar activeId = do
  hidden <- readTVar hiddenVar
  uncurry SubsTotal <$> getAgentSubsTotal a (countedUserIds activeId hidden)

countedUserIds :: Maybe UserId -> Map UserId Bool -> [UserId]
countedUserIds activeId hidden = maybe id (:) activeId [uId | (uId, False) <- M.assocs hidden, Just uId /= activeId]

hiddenEntry :: User -> (UserId, Bool)
hiddenEntry u@User {viewPwdHash} = (aUserId u, isJust viewPwdHash)

lookupSubsTotal :: IO (Maybe SubsTotal)
lookupSubsTotal = alloca $ \sizePtr -> do
  p <- c_chat_model_lookup (rootTypeId RTSubsTotal) 0 sizePtr
  if p == nullPtr then pure Nothing else Just <$> peek (castPtr p)

encodeBlock :: Storable a => a -> IO ByteString
encodeBlock v = BI.create n $ \p -> fillBytes p 0 n >> poke (castPtr p) v
  where
    n = (sizeOf v + 15) `div` 16 * 16

applyWrites :: [ModelWrite] -> IO ()
applyWrites ws =
  allocaBytesAligned (24 * length ws) 8 $ \wp ->
    allocaBytesAligned (max 16 $ sum [B.length b | MWPut _ _ b <- ws]) 16 $ \bp -> do
      foldM_ (pokeWrite wp bp) 0 (zip [0 ..] ws)
      r <- c_chat_model_apply wp (fromIntegral $ length ws) bp
      unless (r == 0) $ E.throwIO $ userError $ "chat_model_apply returned " <> show r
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

foreign import ccall unsafe "chat_model_lookup" c_chat_model_lookup :: Word32 -> Int64 -> Ptr Word32 -> IO (Ptr Word8)
