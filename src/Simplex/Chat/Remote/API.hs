{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}

module Simplex.Chat.Remote.API where

import qualified Data.Aeson.TH as J
import Data.Map.Strict (Map)
import Simplex.Chat.Model.Types (SubsTotal)
import Simplex.Messaging.Agent.Protocol (UserId)
import Simplex.Messaging.Parsers (defaultJSON, dropPrefix, taggedObjectJSON)

data RemoteRequest = RQInitialData
  deriving (Show)

data RemoteReply = RPInitialData {initialData :: HostData}
  deriving (Show)

data HostData = HostData
  { activeUserId :: Maybe UserId,
    hiddenUsers :: Map UserId Bool,
    userSubs :: Map UserId SubsTotal
  }
  deriving (Eq, Show)

data DataUpdate
  = DUActiveUser {activeUserId :: Maybe UserId}
  | DUHiddenUsers {hiddenUsers :: Map UserId Bool}
  | DUUserSubs {userSubs :: Map UserId SubsTotal}
  deriving (Eq, Show)

dataUpdates :: HostData -> HostData -> [DataUpdate]
dataUpdates (HostData a h s) (HostData a' h' s') =
  [DUActiveUser a' | a /= a'] <> [DUHiddenUsers h' | h /= h'] <> [DUUserSubs s' | s /= s']

applyUpdate :: HostData -> DataUpdate -> HostData
applyUpdate (HostData a h s) = \case
  DUActiveUser a' -> HostData a' h s
  DUHiddenUsers h' -> HostData a h' s
  DUUserSubs s' -> HostData a h s'

$(J.deriveJSON (taggedObjectJSON $ dropPrefix "RQ") ''RemoteRequest)

$(J.deriveJSON defaultJSON ''HostData)

$(J.deriveJSON (taggedObjectJSON $ dropPrefix "RP") ''RemoteReply)

$(J.deriveJSON (taggedObjectJSON $ dropPrefix "DU") ''DataUpdate)
