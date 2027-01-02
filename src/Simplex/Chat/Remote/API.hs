{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TemplateHaskell #-}

module Simplex.Chat.Remote.API where

import Control.Concurrent.STM (STM, TQueue, writeTQueue)
import qualified Data.Aeson.TH as J
import Data.Map.Strict (Map)
import Simplex.Core.Interface.Types (CoreEvents (..), InitialData, SubsTotal, Zone)
import Simplex.Messaging.Agent.Protocol (UserId)
import Simplex.Messaging.Parsers (dropPrefix, taggedObjectJSON)

data RemoteRequest
  = RQInitialData
  | RQUserSubs {known :: Map UserId SubsTotal}
  deriving (Show)

data RemoteReply
  = RPInitialData {initialData :: InitialData}
  | RPUserSubs {userSubs :: Map UserId SubsTotal}
  deriving (Show)

data ModelEvent
  = MEActiveUser {activeUserId :: Maybe UserId}
  | MEUserHidden {userId :: UserId, hidden :: Bool}
  | MEUserDeleted {userId :: UserId}
  deriving (Eq, Show)

newtype ControllerQueue = ControllerQueue (TQueue ModelEvent)

instance CoreEvents ControllerQueue where
  onActiveUser (ControllerQueue q) _ activeUserId = writeTQueue q MEActiveUser {activeUserId}
  onUserHidden (ControllerQueue q) _ userId hidden = writeTQueue q MEUserHidden {userId, hidden}
  onUserDeleted (ControllerQueue q) _ userId = writeTQueue q MEUserDeleted {userId}
  onZoneStarted _ _ = pure ()
  onZoneEnded _ _ = pure ()
  onShownZone _ _ = pure ()

modelEvent :: CoreEvents f => f -> Zone -> ModelEvent -> STM ()
modelEvent f zone = \case
  MEActiveUser {activeUserId} -> onActiveUser f zone activeUserId
  MEUserHidden {userId, hidden} -> onUserHidden f zone userId hidden
  MEUserDeleted {userId} -> onUserDeleted f zone userId

$(J.deriveJSON (taggedObjectJSON $ dropPrefix "RQ") ''RemoteRequest)

$(J.deriveJSON (taggedObjectJSON $ dropPrefix "RP") ''RemoteReply)

$(J.deriveJSON (taggedObjectJSON $ dropPrefix "ME") ''ModelEvent)
