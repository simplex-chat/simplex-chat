{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeOperators #-}

module Simplex.Chat.Remote.API where

import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.=))
import qualified Data.Aeson as J
import qualified Data.Aeson.TH as JQ
import Data.Map.Strict (Map)
import Data.Type.Equality (TestEquality (..), (:~:) (Refl))
import Simplex.Messaging.Agent.Client (SMPServerSubs)
import Simplex.Messaging.Agent.Protocol (UserId)
import Simplex.Messaging.Parsers (dropPrefix, taggedObjectJSON)

data DataCall a where
  DCActiveUser :: DataCall (Maybe UserId)
  DCHiddenUsers :: DataCall (Map UserId Bool)
  DCSubsTotal :: [UserId] -> DataCall (SMPServerSubs, Bool)

deriving instance Show (DataCall a)

instance TestEquality DataCall where
  testEquality DCActiveUser DCActiveUser = Just Refl
  testEquality DCHiddenUsers DCHiddenUsers = Just Refl
  testEquality (DCSubsTotal _) (DCSubsTotal _) = Just Refl
  testEquality _ _ = Nothing

data ADataCall = forall a. ADataCall (DataCall a)

deriving instance Show ADataCall

data ACallValue = forall a. ACallValue (DataCall a) a

data DataCallKey
  = DCKActiveUser
  | DCKHiddenUsers
  | DCKSubsTotal {userIds :: [UserId]}
  deriving (Eq, Ord, Show)

callKey :: DataCall a -> DataCallKey
callKey = \case
  DCActiveUser -> DCKActiveUser
  DCHiddenUsers -> DCKHiddenUsers
  DCSubsTotal userIds -> DCKSubsTotal {userIds}

keyCall :: DataCallKey -> ADataCall
keyCall = \case
  DCKActiveUser -> ADataCall DCActiveUser
  DCKHiddenUsers -> ADataCall DCHiddenUsers
  DCKSubsTotal {userIds} -> ADataCall $ DCSubsTotal userIds

withCallResult :: DataCall a -> ((Eq a, Show a, ToJSON a, FromJSON a) => r) -> r
withCallResult call r = case call of
  DCActiveUser -> r
  DCHiddenUsers -> r
  DCSubsTotal _ -> r

data RemoteRequest r where
  RQObserve :: ADataCall -> RemoteRequest ()
  RQDrop :: ADataCall -> RemoteRequest ()

deriving instance Show (RemoteRequest r)

data ARemoteRequest = forall r. ToJSON r => ARemoteRequest (RemoteRequest r)

deriving instance Show ARemoteRequest

data JSONRemoteRequest
  = JRQObserve {call :: ADataCall}
  | JRQDrop {call :: ADataCall}

jsonRemoteRequest :: RemoteRequest r -> JSONRemoteRequest
jsonRemoteRequest = \case
  RQObserve call -> JRQObserve {call}
  RQDrop call -> JRQDrop {call}

jsonARemoteRequest :: JSONRemoteRequest -> ARemoteRequest
jsonARemoteRequest = \case
  JRQObserve {call} -> ARemoteRequest $ RQObserve call
  JRQDrop {call} -> ARemoteRequest $ RQDrop call

instance Show ACallValue where
  showsPrec d (ACallValue call v) = withCallResult call $ showParen (d > 10) $ showString "ACallValue " . showsPrec 11 call . showChar ' ' . showsPrec 11 v

$(JQ.deriveJSON (taggedObjectJSON $ dropPrefix "DCK") ''DataCallKey)

instance FromJSON ADataCall where
  parseJSON v = keyCall <$> J.parseJSON v

instance ToJSON ADataCall where
  toJSON (ADataCall call) = J.toJSON $ callKey call
  toEncoding (ADataCall call) = J.toEncoding $ callKey call

instance FromJSON ACallValue where
  parseJSON = J.withObject "ACallValue" $ \o -> do
    ADataCall call <- o .: "call"
    withCallResult call $ ACallValue call <$> o .: "value"

instance ToJSON ACallValue where
  toJSON (ACallValue call v) = withCallResult call $ J.object ["call" .= ADataCall call, "value" .= v]
  toEncoding (ACallValue call v) = withCallResult call $ J.pairs ("call" .= ADataCall call <> "value" .= v)

$(JQ.deriveJSON (taggedObjectJSON $ dropPrefix "JRQ") ''JSONRemoteRequest)

instance FromJSON ARemoteRequest where
  parseJSON v = jsonARemoteRequest <$> J.parseJSON v

instance ToJSON ARemoteRequest where
  toJSON (ARemoteRequest r) = J.toJSON $ jsonRemoteRequest r
  toEncoding (ARemoteRequest r) = J.toEncoding $ jsonRemoteRequest r
