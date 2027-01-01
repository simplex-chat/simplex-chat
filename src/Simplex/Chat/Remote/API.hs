{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeOperators #-}

module Simplex.Chat.Remote.API where

import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.=))
import qualified Data.Aeson as J
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Type.Equality (TestEquality (..), (:~:) (Refl))
import Simplex.Chat.Model.Types (SubsTotal)
import Simplex.Messaging.Agent.Protocol (UserId)

data DataCall a where
  DCActiveUser :: DataCall (Maybe UserId)
  DCHiddenUsers :: DataCall (Map UserId Bool)
  DCSubsTotal :: Set UserId -> DataCall SubsTotal

deriving instance Show (DataCall a)

instance TestEquality DataCall where
  testEquality DCActiveUser DCActiveUser = Just Refl
  testEquality DCHiddenUsers DCHiddenUsers = Just Refl
  testEquality (DCSubsTotal _) (DCSubsTotal _) = Just Refl
  testEquality _ _ = Nothing

data ADataCall = forall a. ADataCall (DataCall a)

deriving instance Show ADataCall

instance Eq ADataCall where
  call == call' = compare call call' == EQ

instance Ord ADataCall where
  compare (ADataCall call) (ADataCall call') = case (call, call') of
    (DCActiveUser, DCActiveUser) -> EQ
    (DCActiveUser, _) -> LT
    (_, DCActiveUser) -> GT
    (DCHiddenUsers, DCHiddenUsers) -> EQ
    (DCHiddenUsers, _) -> LT
    (_, DCHiddenUsers) -> GT
    (DCSubsTotal userIds, DCSubsTotal userIds') -> compare userIds userIds'

data ACallValue = forall a. ACallValue (DataCall a) a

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

instance Show ACallValue where
  showsPrec d (ACallValue call v) = withCallResult call $ showParen (d > 10) $ showString "ACallValue " . showsPrec 11 call . showChar ' ' . showsPrec 11 v

instance FromJSON ADataCall where
  parseJSON = J.withObject "ADataCall" $ \o ->
    o .: "type" >>= \case
      ("activeUser" :: Text) -> pure $ ADataCall DCActiveUser
      "hiddenUsers" -> pure $ ADataCall DCHiddenUsers
      "subsTotal" -> ADataCall . DCSubsTotal <$> o .: "userIds"
      t -> fail $ "unknown data call: " <> T.unpack t

instance ToJSON ADataCall where
  toJSON (ADataCall call) = case call of
    DCActiveUser -> J.object ["type" .= ("activeUser" :: Text)]
    DCHiddenUsers -> J.object ["type" .= ("hiddenUsers" :: Text)]
    DCSubsTotal userIds -> J.object ["type" .= ("subsTotal" :: Text), "userIds" .= userIds]

instance FromJSON ACallValue where
  parseJSON = J.withObject "ACallValue" $ \o -> do
    ADataCall call <- o .: "call"
    withCallResult call $ ACallValue call <$> o .: "value"

instance ToJSON ACallValue where
  toJSON (ACallValue call v) = withCallResult call $ J.object ["call" .= ADataCall call, "value" .= v]

instance FromJSON ARemoteRequest where
  parseJSON = J.withObject "ARemoteRequest" $ \o ->
    o .: "type" >>= \case
      ("observe" :: Text) -> ARemoteRequest . RQObserve <$> o .: "call"
      "drop" -> ARemoteRequest . RQDrop <$> o .: "call"
      t -> fail $ "unknown remote request: " <> T.unpack t

instance ToJSON ARemoteRequest where
  toJSON (ARemoteRequest request) = case request of
    RQObserve call -> J.object ["type" .= ("observe" :: Text), "call" .= call]
    RQDrop call -> J.object ["type" .= ("drop" :: Text), "call" .= call]
