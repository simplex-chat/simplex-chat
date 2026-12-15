{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module StoreService.Providers.BitcoinNode
  ( NodeState (..),
    scriptHash,
    nodeState,
    payerHashes,
    payerHashesOf,
  )
where

import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Crypto.Hash (Digest, RIPEMD160 (..), SHA256 (..), hashWith)
import Data.Aeson ((.:), (.:?), (.=))
import qualified Data.Aeson as J
import qualified Data.Aeson.Types as JT
import qualified Data.ByteArray as BA
import qualified Data.ByteArray.Encoding as BAE
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Containers.ListUtils (nubOrd)
import Data.Int (Int64)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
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

data NodeState = NodeState {nsPrunedBelow :: Maybe Int64, nsTxIndex :: Bool}

nodeState :: Manager -> Int -> NodeConfig -> IO (Either ProviderError NodeState)
nodeState manager micros node = runExceptT $ do
  prunedBelow <- nodeCall manager micros node "getblockchaininfo" [] >>= parsedAnswer "getblockchaininfo" chainInfo
  txIndex <- nodeCall manager micros node "getindexinfo" [] >>= parsedAnswer "getindexinfo" indexInfo
  pure NodeState {nsPrunedBelow = prunedBelow, nsTxIndex = txIndex}
  where
    chainInfo = J.withObject "chain" $ \o ->
      o .: "pruned" >>= \case
        True -> o .:? "pruneheight"
        False -> pure Nothing
    indexInfo = J.withObject "indexes" $ \o -> o .:? "txindex" >>= maybe (pure False) (J.withObject "txindex" (.: "synced"))

payerHashesOf :: Manager -> Int -> NodeConfig -> [(UTCTime, [Text])] -> IO [Either ProviderError (Maybe [ListedHash])]
payerHashesOf manager micros node invoices =
  nodeState manager micros node >>= \case
    Left e -> pure $ map (const $ Left e) invoices
    Right NodeState {nsTxIndex = True} -> mapM byIds invoices
    Right NodeState {nsPrunedBelow} -> do
      (found, stopped) <- walkFor nsPrunedBelow (minimum $ map fst invoices) (nubOrd $ concatMap snd invoices)
      mapM (inBlocks found stopped) invoices
  where
    byIds (since, txids) = payerHashes manager micros node since txids
    inBlocks found stopped invoice@(_, txids) = case mapM (`M.lookup` found) txids of
      Just blocks -> runExceptT $ Just . concat <$> mapM (uncurry $ blockHashes manager micros node) (zip txids blocks)
      Nothing -> maybe (byIds invoice) (pure . Left) stopped
    walkFor prunedBelow since txids =
      runExceptT (nodeCall manager micros node "getbestblockhash" [] >>= parsedAnswer "getbestblockhash" J.parseJSON) >>= \case
        Left e -> pure (M.empty, Just e)
        Right tip -> walk blocksPastBound tip M.empty
      where
        wanted = S.fromList txids
        earliest = floor (utcTimeToPOSIXSeconds since) - blockTimeSlack
        walk left hash found
          | M.size found == S.size wanted || left <= 0 = pure (found, Nothing)
          | otherwise =
              runExceptT (nodeCall manager micros node "getblock" [J.String hash, J.Number 1] >>= parsedAnswer "getblock" blockAt) >>= \case
                Left e -> pure (found, Just e)
                Right (txs, time, height, previous) ->
                  let found' = M.union found $ M.fromList [(t, hash) | t <- txs, S.member t wanted]
                      left' = if time < earliest then left - 1 else blocksPastBound
                   in case (prunedBelow, previous) of
                        (Just below, Just _) | height <= below && M.size found' < S.size wanted && left' > 0 -> pure (found', Just $ ProviderError $ "bitcoin node: the blocks below " <> tshow below <> " are pruned")
                        (_, Just hash') -> walk left' hash' found'
                        (_, Nothing) -> pure (found', Nothing)
    blockAt :: J.Value -> JT.Parser ([Text], Int64, Int64, Maybe Text)
    blockAt = J.withObject "block" $ \o -> (,,,) <$> o .: "tx" <*> o .: "time" <*> o .: "height" <*> o .:? "previousblockhash"

nodeCall :: Manager -> Int -> NodeConfig -> Text -> [J.Value] -> ExceptT ProviderError IO J.Value
nodeCall manager micros node rpcMethod params = ExceptT $ rpc manager micros node rpcMethod params

parsedAnswer :: Text -> (J.Value -> JT.Parser a) -> J.Value -> ExceptT ProviderError IO a
parsedAnswer what p = either (\e -> throwError $ ProviderError $ "bitcoin node " <> what <> ": " <> T.pack e) pure . JT.parseEither p

blockHashes :: Manager -> Int -> NodeConfig -> Text -> Text -> ExceptT ProviderError IO [ListedHash]
blockHashes manager micros node txid block =
  nodeCall manager micros node "getrawtransaction" [J.String txid, J.Number 2, J.String block] >>= parsedAnswer "getrawtransaction" prevoutScripts >>= fmap (mapMaybe scriptHash) . mapM hexScript
  where
    prevoutScripts = J.withObject "transaction" $ \o -> o .: "vin" >>= fmap catMaybes . mapM vinScript
    vinScript = J.withObject "input" $ \i ->
      (i .:? "coinbase" :: JT.Parser (Maybe J.Value)) >>= \case
        Just _ -> pure Nothing
        Nothing -> Just <$> (i .: "prevout" >>= J.withObject "prevout" (\p -> p .: "scriptPubKey" >>= J.withObject "scriptPubKey" (.: "hex")))

hexScript :: Text -> ExceptT ProviderError IO ByteString
hexScript h = case BAE.convertFromBase BAE.Base16 (encodeUtf8 h) of
  Right (b :: ByteString) -> pure b
  Left _ -> throwError $ ProviderError "bitcoin node getrawtransaction: a script that is not hex"

payerHashes :: Manager -> Int -> NodeConfig -> UTCTime -> [Text] -> IO (Either ProviderError (Maybe [ListedHash]))
payerHashes manager micros node since txids = runExceptT $ fmap concat . sequence <$> mapM inputHashes (nubOrd txids)
  where
    call :: Text -> [J.Value] -> ExceptT ProviderError IO J.Value
    call = nodeCall manager micros node
    parsed :: Text -> (J.Value -> JT.Parser a) -> J.Value -> ExceptT ProviderError IO a
    parsed = parsedAnswer
    inputHashes txid = do
      known <- liftIO $ rpc manager micros node "getrawtransaction" [J.String txid, J.Number 1]
      case known of
        Right tx | Right (block_, inputs) <- JT.parseEither knownTx tx -> maybe (sequence <$> mapM spentScript inputs >>= mapM (fmap (mapMaybe scriptHash) . mapM hexScript)) (fmap Just . blockHashes manager micros node txid) block_
        _ -> call "getbestblockhash" [] >>= parsed "getbestblockhash" J.parseJSON >>= blockOf txid blocksPastBound >>= fmap Just . blockHashes manager micros node txid
    spentScript (spent, n) =
      call "gettxout" [J.String spent, J.Number (fromIntegral n), J.Bool False] >>= \case
        J.Null -> pure Nothing
        out -> Just <$> parsed "gettxout" (J.withObject "output" $ \o -> o .: "scriptPubKey" >>= J.withObject "scriptPubKey" (.: "hex")) out
    blockOf txid left hash = do
      (txs, time, previous) <- call "getblock" [J.String hash, J.Number 1] >>= parsed "getblock" blockTxs
      if
        | txid `elem` txs -> pure hash
        | left <= 0 -> throwError $ ProviderError $ "bitcoin node: transaction " <> txid <> " is in no block since its invoice was created"
        | otherwise -> maybe (throwError $ ProviderError $ "bitcoin node: transaction " <> txid <> " is in no block") (blockOf txid (if time < earliest then left - 1 else blocksPastBound)) previous
    earliest = floor (utcTimeToPOSIXSeconds since) - blockTimeSlack
    knownTx :: J.Value -> JT.Parser (Maybe Text, [(Text, Int)])
    knownTx = J.withObject "transaction" $ \o -> (,) <$> o .:? "blockhash" <*> (o .: "vin" >>= mapM (J.withObject "input" $ \i -> (,) <$> i .: "txid" <*> i .: "vout"))
    blockTxs :: J.Value -> JT.Parser ([Text], Int64, Maybe Text)
    blockTxs = J.withObject "block" $ \o -> (,,) <$> o .: "tx" <*> o .: "time" <*> o .:? "previousblockhash"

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
      Right (Just err, _) -> Left $ ProviderError $ what <> " failed: " <> tshow err
      Right (Nothing, result) -> Right result
      Left e -> Left $ ProviderError $ what <> ": " <> T.pack e
    reply = J.withObject "reply" $ \o -> (,) <$> (o .:? "error" :: JT.Parser (Maybe J.Value)) <*> (fromMaybe J.Null <$> o .:? "result")

blockTimeSlack :: Int64
blockTimeSlack = 2 * 3600

blocksPastBound :: Int
blocksPastBound = 11
