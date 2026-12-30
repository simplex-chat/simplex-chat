{-# LANGUAGE NamedFieldPuns #-}

module Simplex.Chat.Model where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Simplex.Chat.Model.Types
import Simplex.Chat.Types (User (..), aUserId)
import Simplex.Messaging.Agent.Client (AgentClient, getAgentSubsTotal)
import Simplex.Messaging.Agent.Protocol (UserId)
import UnliftIO.STM

currentSubsTotal :: AgentClient -> TVar (Map UserId Bool) -> Maybe UserId -> STM SubsTotal
currentSubsTotal a hiddenVar activeId = do
  hidden <- readTVar hiddenVar
  uncurry SubsTotal <$> getAgentSubsTotal a (countedUserIds activeId hidden)

countedUserIds :: Maybe UserId -> Map UserId Bool -> [UserId]
countedUserIds activeId hidden = maybe id (:) activeId [uId | (uId, False) <- M.assocs hidden, Just uId /= activeId]

hiddenEntry :: User -> (UserId, Bool)
hiddenEntry u@User {viewPwdHash} = (aUserId u, isJust viewPwdHash)
