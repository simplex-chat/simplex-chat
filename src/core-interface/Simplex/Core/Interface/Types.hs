{-# LANGUAGE TemplateHaskell #-}

module Simplex.Core.Interface.Types where

import Control.Concurrent.STM (STM)
import Control.Monad.IO.Unlift (MonadUnliftIO)
import qualified Data.Aeson.TH as J
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Simplex.Messaging.Agent.Client (SMPServerSubs)
import Simplex.Messaging.Agent.Protocol (UserId)
import Simplex.Messaging.Parsers (defaultJSON)

type Zone = Maybe Int64

class CoreEvents f where
  onActiveUser :: f -> Zone -> Maybe UserId -> STM ()
  onUserHidden :: f -> Zone -> UserId -> Bool -> STM ()
  onUserDeleted :: f -> Zone -> UserId -> STM ()
  onZoneStarted, onZoneEnded :: f -> Zone -> STM ()
  onShownZone :: f -> Zone -> STM ()

class MonadUnliftIO m => CoreApi m where
  initialData :: Zone -> m InitialData
  userSubsTotals :: Zone -> Map UserId SubsTotal -> m (Map UserId SubsTotal)

data InitialData = InitialData
  { activeUserId :: Maybe UserId,
    hiddenUsers :: Map UserId Bool
  }
  deriving (Eq, Show)

data SubsTotal = SubsTotal
  { subs :: SMPServerSubs,
    hasSession :: Bool
  }
  deriving (Eq, Show)

$(J.deriveJSON defaultJSON ''InitialData)

$(J.deriveJSON defaultJSON ''SubsTotal)
