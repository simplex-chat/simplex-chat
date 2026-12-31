{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}

module Simplex.Chat.Model.Types where

import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.Word (Word32, Word8)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Storable (Storable (..))
import Simplex.Messaging.Agent.Client (SMPServerSubs (..))

#include "chat_model.h"

data SubsTotal = SubsTotal
  { subs :: SMPServerSubs,
    hasSession :: Bool
  }
  deriving (Eq, Show)

instance Storable SubsTotal where
  sizeOf _ = #{size chat_model_subs_total}
  alignment _ = #{alignment chat_model_subs_total}
  peek p = do
    ssActive <- fromIntegral <$> (#{peek chat_model_subs_total, subs.active} p :: IO Int64)
    ssPending <- fromIntegral <$> (#{peek chat_model_subs_total, subs.pending} p :: IO Int64)
    hasSession <- (/= (0 :: Word8)) <$> #{peek chat_model_subs_total, has_session} p
    pure SubsTotal {subs = SMPServerSubs {ssActive, ssPending}, hasSession}
  poke p SubsTotal {subs = SMPServerSubs {ssActive, ssPending}, hasSession} = do
    fillBytes p 0 #{size chat_model_subs_total}
    #{poke chat_model_subs_total, subs.active} p (fromIntegral ssActive :: Int64)
    #{poke chat_model_subs_total, subs.pending} p (fromIntegral ssPending :: Int64)
    #{poke chat_model_subs_total, has_session} p (if hasSession then 1 else 0 :: Word8)

data RootType = RTSubsTotal
  deriving (Eq, Show, Enum, Bounded)

rootTypeId :: RootType -> Word32
rootTypeId = \case
  RTSubsTotal -> #{const CHAT_MODEL_TYPE_SUBS_TOTAL}

rootTypeCount :: Word32
rootTypeCount = #{const CHAT_MODEL_TYPE_COUNT}

data ModelWrite
  = MWPut Word32 Int64 ByteString
  | MWDelete Word32 Int64
