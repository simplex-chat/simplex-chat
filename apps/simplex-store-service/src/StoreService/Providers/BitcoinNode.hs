{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module StoreService.Providers.BitcoinNode
  ( scriptHash,
    payerHashes,
    maxBlocksBack,
  )
where

import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Crypto.Hash (Digest, RIPEMD160 (..), SHA256 (..), hashWith)
import Data.Aeson ((.:), (.:?), (.=))
import qualified Data.Aeson as J
import qualified Data.Aeson.Types as JT
import qualified Data.ByteArray as BA
import qualified Data.ByteArray.Encoding as BAE
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (catMaybes, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Network.HTTP.Client (Manager, Request (..), RequestBody (..), applyBasicAuth)
import Simplex.Messaging.Util (tshow)
import StoreService.Config (NodeConfig (..))
import StoreService.Providers (ProviderError (..), decodeAnswer, providerCall)
import StoreService.Sanctions (ListedHash (..))

scriptHash :: ByteString -> Maybe ListedHash
scriptHash s
  | len == 25, B.take 3 s == B.pack [0x76, 0xa9, 0x14], B.drop 23 s == B.pack [0x88, 0xac] = Just $ LHBtc $ B.take 20 $ B.drop 3 s
  | len == 23, B.take 2 s == B.pack [0xa9, 0x14], B.drop 22 s == B.pack [0x87] = Just $ LHBtc $ B.take 20 $ B.drop 2 s
  | len >= 4, witnessVersion (B.index s 0), fromIntegral (B.index s 1) == len - 2, len - 2 <= 40 = Just $ LHBtc $ B.drop 2 s
  | len == 35, B.index s 0 == 0x21, B.last s == 0xac = Just $ LHBtc $ hash160 $ B.take 33 $ B.drop 1 s
  | len == 67, B.index s 0 == 0x41, B.last s == 0xac = Just $ LHBtc $ hash160 $ B.take 65 $ B.drop 1 s
  | otherwise = Nothing
  where
    len = B.length s
    witnessVersion v = v == 0 || (v >= 0x51 && v <= 0x60)
    hash160 :: ByteString -> ByteString
    hash160 = BA.convert . (hashWith RIPEMD160 :: ByteString -> Digest RIPEMD160) . BA.convert . (hashWith SHA256 :: ByteString -> Digest SHA256)

payerHashes :: Manager -> Int -> NodeConfig -> [Text] -> IO (Either ProviderError [ListedHash])
payerHashes manager micros node txids = runExceptT $ concat <$> mapM inputHashes (nubOrd txids)
  where
    call :: Text -> [J.Value] -> ExceptT ProviderError IO J.Value
    call rpcMethod params = ExceptT $ rpc manager micros node rpcMethod params
    parsed :: Text -> (J.Value -> JT.Parser a) -> J.Value -> ExceptT ProviderError IO a
    parsed what p = either (\e -> throwError $ ProviderError $ "bitcoin node " <> what <> ": " <> T.pack e) pure . JT.parseEither p
    inputHashes txid = do
      tip <- call "getbestblockhash" [] >>= parsed "getbestblockhash" J.parseJSON
      block <- blockOf txid tip maxBlocksBack
      tx <- call "getrawtransaction" [J.String txid, J.Number 2, J.String block]
      scripts <- parsed "getrawtransaction" prevoutScripts tx
      mapMaybe scriptHash <$> mapM hexScript scripts
    blockOf txid hash n
      | n <= 0 = throwError $ ProviderError $ "bitcoin node: transaction " <> txid <> " is in none of the last " <> tshow maxBlocksBack <> " blocks"
      | otherwise = do
          (txs, previous) <- call "getblock" [J.String hash, J.Number 1] >>= parsed "getblock" blockTxs
          if txid `elem` txs
            then pure hash
            else maybe (throwError $ ProviderError $ "bitcoin node: transaction " <> txid <> " is in no block") (\p -> blockOf txid p (n - 1 :: Int)) previous
    blockTxs :: J.Value -> JT.Parser ([Text], Maybe Text)
    blockTxs = J.withObject "block" $ \o -> (,) <$> o .: "tx" <*> o .:? "previousblockhash"
    prevoutScripts = J.withObject "transaction" $ \o -> o .: "vin" >>= fmap catMaybes . mapM vinScript
    vinScript = J.withObject "input" $ \i ->
      (i .:? "coinbase" :: JT.Parser (Maybe J.Value)) >>= \case
        Just _ -> pure Nothing
        Nothing -> Just <$> (i .: "prevout" >>= J.withObject "prevout" (\p -> p .: "scriptPubKey" >>= J.withObject "scriptPubKey" (.: "hex")))
    hexScript :: Text -> ExceptT ProviderError IO ByteString
    hexScript h = case BAE.convertFromBase BAE.Base16 (encodeUtf8 h) of
      Right (b :: ByteString) -> pure b
      Left _ -> throwError $ ProviderError "bitcoin node getrawtransaction: a script that is not hex"

rpc :: Manager -> Int -> NodeConfig -> Text -> [J.Value] -> IO (Either ProviderError J.Value)
rpc manager micros NodeConfig {ncUrl, ncUser, ncPassword} rpcMethod params =
  (>>= answer) . snd <$> providerCall manager micros what ncUrl prepare
  where
    what = "bitcoin node " <> rpcMethod
    prepare req =
      applyBasicAuth (encodeUtf8 ncUser) (encodeUtf8 ncPassword) $
        req
          { method = "POST",
            requestHeaders = [("Content-Type", "application/json")],
            requestBody = RequestBodyLBS $ J.encode $ J.object ["jsonrpc" .= ("1.0" :: Text), "id" .= ("store" :: Text), "method" .= rpcMethod, "params" .= params]
          }
    answer body = decodeAnswer what body >>= \o -> case JT.parseEither reply o of
      Right (Just result, _) -> Right result
      Right (Nothing, err) -> Left $ ProviderError $ what <> " failed: " <> maybe "no result" tshow err
      Left e -> Left $ ProviderError $ what <> ": " <> T.pack e
    reply = J.withObject "reply" $ \o -> (,) <$> o .:? "result" <*> (o .:? "error" :: JT.Parser (Maybe J.Value))

maxBlocksBack :: Int
maxBlocksBack = 50
