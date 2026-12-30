module Simplex.Chat.Model.Types where

import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.Word (Word32)
import Simplex.Messaging.Agent.Client (SMPServerSubs)

data SubsTotal = SubsTotal
  { subs :: SMPServerSubs,
    hasSession :: Bool
  }
  deriving (Eq, Show)

data ModelWrite
  = MWPut Word32 Int64 ByteString
  | MWDelete Word32 Int64
