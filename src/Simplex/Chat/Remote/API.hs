{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}

module Simplex.Chat.Remote.API where

import Control.Concurrent.STM
import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.=))
import qualified Data.Aeson as J
import qualified Data.Aeson.TH as JQ
import Data.Maybe (catMaybes)
import Simplex.Chat.Model.Types
import Simplex.Messaging.Encoding.String (TextEncoding (..), textParseJSON, textToEncoding, textToJSON)
import Simplex.Messaging.Parsers (dropPrefix, taggedObjectJSON)

data RemoteRequest r where
  RQObserve :: [ASource] -> RemoteRequest ()

deriving instance Show (RemoteRequest r)

data ARemoteRequest = forall r. ToJSON r => ARemoteRequest (RemoteRequest r)

deriving instance Show ARemoteRequest

data JSONRemoteRequest = JRQObserve {sources :: [ASource]}

jsonRemoteRequest :: RemoteRequest r -> JSONRemoteRequest
jsonRemoteRequest = \case
  RQObserve sources -> JRQObserve {sources}

jsonARemoteRequest :: JSONRemoteRequest -> ARemoteRequest
jsonARemoteRequest = \case
  JRQObserve {sources} -> ARemoteRequest $ RQObserve sources

data ASource = forall a. ASource (ModelSource a)

deriving instance Show ASource

data ASourceValue = forall a. ASourceValue (ModelSource a) a

allSources :: [ASource]
allSources = [ASource MSSubsTotal]

withSourceValue :: ModelSource a -> ((Eq a, Show a, ToJSON a, FromJSON a) => r) -> r
withSourceValue s r = case s of
  MSSubsTotal -> r

takeSourceValues :: SourceVars -> STM [ASourceValue]
takeSourceValues vars = catMaybes <$> mapM takeValue allSources
  where
    takeValue (ASource s) = fmap (ASourceValue s) <$> swapTVar (sourceVar vars s) Nothing

writeSourceValues :: SourceVars -> [ASourceValue] -> STM ()
writeSourceValues vars = mapM_ $ \(ASourceValue s v) -> writeTVar (sourceVar vars s) (Just v)

instance TextEncoding ASource where
  textEncode (ASource s) = case s of
    MSSubsTotal -> "subsTotal"
  textDecode = \case
    "subsTotal" -> Just $ ASource MSSubsTotal
    _ -> Nothing

instance FromJSON ASource where
  parseJSON = textParseJSON "ASource"

instance ToJSON ASource where
  toJSON = textToJSON
  toEncoding = textToEncoding

instance Show ASourceValue where
  showsPrec d (ASourceValue s v) = withSourceValue s $ showParen (d > 10) $ showString "ASourceValue " . showsPrec 11 s . showChar ' ' . showsPrec 11 v

instance FromJSON ASourceValue where
  parseJSON = J.withObject "ASourceValue" $ \o -> do
    ASource s <- o .: "source"
    withSourceValue s $ ASourceValue s <$> o .: "value"

instance ToJSON ASourceValue where
  toJSON (ASourceValue s v) = withSourceValue s $ J.object ["source" .= ASource s, "value" .= v]
  toEncoding (ASourceValue s v) = withSourceValue s $ J.pairs ("source" .= ASource s <> "value" .= v)

$(JQ.deriveJSON (taggedObjectJSON $ dropPrefix "JRQ") ''JSONRemoteRequest)

instance FromJSON ARemoteRequest where
  parseJSON v = jsonARemoteRequest <$> J.parseJSON v

instance ToJSON ARemoteRequest where
  toJSON (ARemoteRequest r) = J.toJSON $ jsonRemoteRequest r
  toEncoding (ARemoteRequest r) = J.toEncoding $ jsonRemoteRequest r
