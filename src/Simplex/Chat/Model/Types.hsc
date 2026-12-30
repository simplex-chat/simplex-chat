module Simplex.Chat.Model.Types where

import Simplex.Messaging.Agent.Client (SMPServerSubs)

data SubsTotal = SubsTotal
  { subs :: SMPServerSubs,
    hasSession :: Bool
  }
  deriving (Eq, Show)
