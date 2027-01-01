{-# LANGUAGE TemplateHaskell #-}

module Simplex.Chat.Remote.API where

import qualified Data.Aeson.TH as J
import Data.Map.Strict (Map)
import Data.Set (Set)
import Simplex.Chat.Model.Types (SubsTotal)
import Simplex.Messaging.Agent.Protocol (UserId)
import Simplex.Messaging.Parsers (dropPrefix, taggedObjectJSON)

data DataCall
  = DCActiveUser
  | DCHiddenUsers
  | DCSubsTotal {userIds :: Set UserId}
  deriving (Eq, Ord, Show)

data DataValue
  = DVActiveUser {activeUserId :: Maybe UserId}
  | DVHiddenUsers {hiddenUsers :: Map UserId Bool}
  | DVSubsTotal {subsTotal :: SubsTotal}
  deriving (Eq, Show)

data RemoteRequest
  = RQObserve {call :: DataCall}
  | RQDrop {call :: DataCall}
  deriving (Show)

data RemoteReply
  = RPObserving
  | RPDropped
  deriving (Show)

$(J.deriveJSON (taggedObjectJSON $ dropPrefix "DC") ''DataCall)

$(J.deriveJSON (taggedObjectJSON $ dropPrefix "DV") ''DataValue)

$(J.deriveJSON (taggedObjectJSON $ dropPrefix "RQ") ''RemoteRequest)

$(J.deriveJSON (taggedObjectJSON $ dropPrefix "RP") ''RemoteReply)
