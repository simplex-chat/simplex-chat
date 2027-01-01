{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}

module Simplex.Chat.Model.Types where

import Control.Concurrent.STM (TVar, newTVarIO)
import qualified Data.Aeson.TH as JQ
import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.Word (Word32)
import Simplex.Messaging.Agent.Client (SMPServerSubs (..))
import Simplex.Messaging.Parsers (defaultJSON)

data SubsTotal = SubsTotal
  { subs :: SMPServerSubs,
    hasSession :: Bool
  }
  deriving (Eq, Show)

data RootType = RTSubsTotal
  deriving (Eq, Show, Enum, Bounded)

rootTypeId :: RootType -> Word32
rootTypeId = \case
  RTSubsTotal -> typeSubsTotal

data ModelWrite
  = MWPut Word32 Int64 ByteString
  | MWDelete Word32 Int64

data ModelSource a where
  MSSubsTotal :: ModelSource SubsTotal

deriving instance Show (ModelSource a)

newtype SourceVars = SourceVars {subsTotalVar :: TVar (Maybe SubsTotal)}

newSourceVars :: IO SourceVars
newSourceVars = SourceVars <$> newTVarIO Nothing

sourceVar :: SourceVars -> ModelSource a -> TVar (Maybe a)
sourceVar SourceVars {subsTotalVar} = \case
  MSSubsTotal -> subsTotalVar

foreign import capi "chat_model.h value CHAT_MODEL_TYPE_SUBS_TOTAL" typeSubsTotal :: Word32

foreign import capi "chat_model.h value CHAT_MODEL_TYPE_COUNT" rootTypeCount :: Word32

$(JQ.deriveJSON defaultJSON ''SubsTotal)
