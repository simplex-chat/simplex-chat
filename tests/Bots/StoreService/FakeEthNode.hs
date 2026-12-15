{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Bots.StoreService.FakeEthNode
  ( FakeEthNode (..),
    FakeLog (..),
    addLog,
    setSender,
    setFinalized,
    address,
    unhex,
    CallAnswer (..),
    TextAnswer (..),
    Fault (..),
    Gate,
    withFakeEthNode,
    fakeChainConfig,
    fakeChainClient,
    answerCall,
    answerCallOnce,
    answerCallFrom,
    forgetCall,
    setFault,
    clearFault,
    releaseGate,
    pausedAt,
    setBlock,
    nextBlock,
    setFees,
    revertDryRun,
    mine,
    dropTransaction,
    pruneReceipt,
    useNextNonce,
    sentTransactions,
    awaitSent,
    revertFault,
    fakeChainId,
    fakeController,
    fakeNamePolicy,
    listCommunityName,
    answerListing,
    setGeneralTerms,
    setCommunityTerms,
    linkTermsOnNode,
    answerText,
    servedText,
    fetchedTexts,
    fakeTermsLink,
    fakeTermsPath,
    fakeTermsHash,
    plainTerms,
    fakeGeneralTerms,
    fakeGeneralTermsText,
    fakeNewGeneralTermsText,
    fakeNewGeneralTerms,
    fakeCommunityTerms,
    fakeCommunityTermsText,
    fakeNewCommunityTermsText,
    fakeNewCommunityTerms,
    fakeSponsor,
    fakeBaseRegistrar,
    fakeResolver,
    fakeRegistrarKey,
    fakeGas,
    fakeTip,
    fakeBaseFee,
    fakeMaxFeePerGas,
    genesisTime,
  )
where

import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async, async, cancel)
import Control.Concurrent.STM
import Control.Exception (finally)
import Crypto.Random (ChaChaDRG)
import Data.Aeson ((.:), (.=))
import qualified Data.Aeson as J
import qualified Data.Aeson.Types as JT
import qualified Data.ByteArray as BA
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Word (Word64)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types (ResponseHeaders, Status, badGateway502, badRequest400, hContentType, methodGet, notFound404, ok200)
import Network.Wai (Application, rawPathInfo, requestMethod, responseLBS, strictRequestBody)
import qualified Network.Wai.Handler.Warp as Warp
import Numeric (readHex, showHex)
import Simplex.Messaging.Crypto (keccak256, sha256Hash)
import qualified Simplex.Messaging.Crypto.Secp256k1 as S
import Simplex.Messaging.Encoding.String (strDecode)
import Simplex.Messaging.Eth.Address (Address, unAddress)
import Simplex.Messaging.Eth.Transaction (Eip1559Tx (..))
import Simplex.Messaging.SimplexName (LabelHash (..))
import Simplex.Messaging.Util (eitherToMaybe)
import StoreService.Config (ChainConfig (..))
import StoreService.Names.Abi (AbiValue (..), abiBytes, abiTuple, addressWord, hex, selector, uint256)
import StoreService.Names.Chain (ChainClient (..), decodeSignedTx, newChainClient)
import System.Timeout (timeout)

data FakeEthNode = FakeEthNode
  { fnUrl :: String,
    fnPort :: Int,
    fnState :: TVar FakeState
  }

data CallAnswer = Returns ByteString | Reverts ByteString

data TextAnswer = TextAnswer Status ResponseHeaders LB.ByteString

data Fault
  = RpcError Int Text (Maybe J.Value)
  | -- | answers only once the node is closed
    Hang
  | HttpFailure
  | -- | a 200 page that is not JSON, as a proxy may answer
    NotJson
  | Answers J.Value
  | -- | answers as usual after this many microseconds
    Slow Int
  | -- | the next request waits at the gate until it is released, then answers as usual; later ones pass
    Gated Gate

data Gate = Gate {gArrived :: TMVar (), gRelease :: TMVar ()}

data FakeState = FakeState
  { fsCalls :: Map (ByteString, ByteString) CallAnswer,
    -- | answered once, before 'fsCalls'
    fsCallsOnce :: Map (ByteString, ByteString) CallAnswer,
    -- | answered from the block on, before 'fsCalls'
    fsCallsFrom :: Map (ByteString, ByteString) (Word64, CallAnswer),
    fsFaults :: Map Text Fault,
    -- | every raw transaction received, newest first
    fsSent :: [ByteString],
    -- | the transactions the node knows and has not mined, by nonce
    fsPool :: Map Word64 ByteString,
    fsReceipts :: Map ByteString (Bool, Word64),
    -- | the revert data of the dry runs of these calldata
    fsDryRuns :: Map ByteString ByteString,
    -- | the key's transaction count at the latest block
    fsUsed :: Word64,
    fsBlock :: (Word64, Word64),
    -- | the times of the blocks mined or set, by number
    fsBlockTimes :: Map Word64 Word64,
    -- | the suggested tip and the base fee
    fsFees :: (Word64, Word64),
    fsTexts :: Map Text TextAnswer,
    fsFetched :: [Text],
    fsClosed :: Bool,
    fsLogs :: [FakeLog],
    fsSenders :: Map ByteString Address,
    fsFinalized :: Maybe Word64
  }

data FakeLog = FakeLog
  { flAddress :: Address,
    flTopics :: [ByteString],
    flData :: ByteString,
    flBlock :: Word64,
    flTx :: ByteString,
    flIndex :: Word64
  }

addLog :: FakeEthNode -> FakeLog -> IO ()
addLog FakeEthNode {fnState} l = atomically $ modifyTVar' fnState $ \s -> s {fsLogs = fsLogs s <> [l]}

setSender :: FakeEthNode -> ByteString -> Address -> IO ()
setSender FakeEthNode {fnState} tx from = atomically $ modifyTVar' fnState $ \s -> s {fsSenders = M.insert tx from $ fsSenders s}

setFinalized :: FakeEthNode -> Word64 -> IO ()
setFinalized FakeEthNode {fnState} n = atomically $ modifyTVar' fnState $ \s -> s {fsFinalized = Just n}

fakeGas, fakeTip, fakeBaseFee, fakeMaxFeePerGas :: Num a => a
fakeGas = 200000
fakeTip = 1000000000
fakeBaseFee = 2000000000
fakeMaxFeePerGas = 100000000000

fakeChainId :: Word64
fakeChainId = 31337

fakeController, fakeSponsor, fakeBaseRegistrar, fakeResolver :: Address
fakeController = address "0x0165878a594ca255338adfa4d48449f69242eb8f"
fakeSponsor = address "0x9a676e781a523b5d0c0e43731313a708cb607508"
fakeBaseRegistrar = address "0xe7f1725e7734ce288f8367e1bb143e90bb3f0512"
fakeResolver = address "0x2279b7a0a67db372996a5fab50d91eaa73d2ebe6"

-- | The controller's name policy; it lists no community name unless a test answers otherwise, and links the terms texts the node serves.
fakeNamePolicy :: Address
fakeNamePolicy = address "0x5fc8d32690cc91d4c39d9d3abcbd16989f875707"

fakeGeneralTermsText, fakeNewGeneralTermsText, fakeCommunityTermsText, fakeNewCommunityTermsText :: ByteString
fakeGeneralTermsText = "SimpleX general terms v1"
fakeNewGeneralTermsText = "SimpleX general terms v2"
fakeCommunityTermsText = "SimpleX community terms v1"
fakeNewCommunityTermsText = "SimpleX community terms v2"

fakeGeneralTerms, fakeNewGeneralTerms, fakeCommunityTerms, fakeNewCommunityTerms :: ByteString
fakeGeneralTerms = fakeTermsHash fakeGeneralTermsText
fakeNewGeneralTerms = fakeTermsHash fakeNewGeneralTermsText
fakeCommunityTerms = fakeTermsHash fakeCommunityTermsText
fakeNewCommunityTerms = fakeTermsHash fakeNewCommunityTermsText

fakeTermsLink :: ByteString -> Text
fakeTermsLink = fakeTermsLinkAt "https://git.simplex.chat"

fakeTermsLinkAt :: Text -> ByteString -> Text
fakeTermsLinkAt host text = host <> fakeTermsPath text <> "#sha256=" <> T.drop 2 (hex $ sha256Hash text)

fakeTermsPath :: ByteString -> Text
fakeTermsPath text = "/simplex-chat/simplex-chat/raw/commit/" <> T.take 40 (T.drop 2 $ hex $ keccak256 text) <> "/docs/terms.md"

fakeTermsHash :: ByteString -> ByteString
fakeTermsHash = keccak256 . encodeUtf8 . fakeTermsLink

plainTerms :: Text
plainTerms = T.drop 2 $ hex fakeGeneralTerms

-- | The policy lists the name as a community name.
listCommunityName :: FakeEthNode -> LabelHash -> IO ()
listCommunityName node lh = answerListing node lh $ Returns $ uint256 (1 :: Int)

-- | The policy's answer to whether the name is a community name.
answerListing :: FakeEthNode -> LabelHash -> CallAnswer -> IO ()
answerListing node (LabelHash lh) = answerCall node fakeNamePolicy (selector "communityNames(bytes32)" <> lh)

-- | The policy links this text, which the node serves; an empty text is a link not set.
setGeneralTerms, setCommunityTerms :: FakeEthNode -> ByteString -> IO ()
setGeneralTerms node = setTerms node "generalTermsLink()"
setCommunityTerms node = setTerms node "communityTermsLink()"

-- | In a block of its own, as a policy change is, since the service reads the terms links once per block.
setTerms :: FakeEthNode -> ByteString -> ByteString -> IO ()
setTerms node getter text = do
  answerText node (fakeTermsPath text) (servedText text)
  answerCall node fakeNamePolicy (selector getter) $ Returns $ linkAnswer $ if B.null text then "" else fakeTermsLink text
  nextBlock node

linkTermsOnNode :: FakeEthNode -> IO ()
linkTermsOnNode node@FakeEthNode {fnUrl} = mapM_ linkOnNode [("generalTermsLink()", fakeGeneralTermsText), ("communityTermsLink()", fakeCommunityTermsText)]
  where
    linkOnNode (getter, text) =
      answerCall node fakeNamePolicy (selector getter) $ Returns $ linkAnswer $ fakeTermsLinkAt (T.pack fnUrl) text

-- | The next block, at the same time.
nextBlock :: FakeEthNode -> IO ()
nextBlock FakeEthNode {fnState} = atomically $ modifyTVar' fnState $ \s@FakeState {fsBlock = (number, time)} ->
  s {fsBlock = (number + 1, time), fsBlockTimes = M.insert (number + 1) time $ fsBlockTimes s}

servedText :: ByteString -> TextAnswer
servedText text = TextAnswer ok200 [(hContentType, "text/markdown; charset=utf-8")] (LB.fromStrict text)

answerText :: FakeEthNode -> Text -> TextAnswer -> IO ()
answerText FakeEthNode {fnState} path a = atomically $ modifyTVar' fnState $ \s -> s {fsTexts = M.insert path a $ fsTexts s}

fetchedTexts :: FakeEthNode -> IO [Text]
fetchedTexts FakeEthNode {fnState} = fsFetched <$> readTVarIO fnState

linkAnswer :: Text -> ByteString
linkAnswer link = abiTuple [Dynamic $ abiBytes $ encodeUtf8 link]

defaultCall :: (ByteString, ByteString) -> Maybe CallAnswer
defaultCall (to, calldata)
  | to == unAddress fakeBaseRegistrar && selector "disputeUntil(uint256)" `B.isPrefixOf` calldata = Just $ Returns $ uint256 (0 :: Int)
  | to == unAddress fakeController && calldata == selector "namePolicy()" = Just $ Returns $ addressWord fakeNamePolicy
  | to == unAddress fakeController && calldata == selector "MIN_DISPUTE_DAYS()" = Just $ Returns $ uint256 (14 :: Int)
  | to == unAddress fakeNamePolicy && selector "communityNames(bytes32)" `B.isPrefixOf` calldata = Just $ Returns $ uint256 (0 :: Int)
  | to == unAddress fakeNamePolicy && calldata == selector "generalTermsLink()" = Just $ Returns $ linkAnswer $ fakeTermsLink fakeGeneralTermsText
  | to == unAddress fakeNamePolicy && calldata == selector "communityTermsLink()" = Just $ Returns $ linkAnswer $ fakeTermsLink fakeCommunityTermsText
  | to == unAddress fakeNamePolicy && selector "acceptedTerms(bytes32,address)" `B.isPrefixOf` calldata = Just $ Returns $ B.replicate 32 0
  | to == unAddress fakeNamePolicy && selector "nonces(address)" `B.isPrefixOf` calldata = Just $ Returns $ uint256 (0 :: Int)
  | to == unAddress fakeSponsor && selector "nonces(address)" `B.isPrefixOf` calldata = Just $ Returns $ uint256 (0 :: Int)
  | otherwise = Nothing

fakeRegistrarKey :: S.Secp256k1PrivateKey
fakeRegistrarKey = either error id $ S.mkPrivateKey $ BA.replicate 32 0x46

-- | 2026-01-01, block 1 after the genesis block 0; each mined block is this many seconds later.
genesisTime, blockSeconds :: Word64
genesisTime = 1767225600
blockSeconds = 12

withFakeEthNode :: (FakeEthNode -> IO a) -> IO a
withFakeEthNode action = do
  fnState <-
    newTVarIO
      FakeState
        { fsCalls = M.empty,
          fsCallsOnce = M.empty,
          fsCallsFrom = M.empty,
          fsFaults = M.empty,
          fsSent = [],
          fsPool = M.empty,
          fsReceipts = M.empty,
          fsDryRuns = M.empty,
          fsUsed = 0,
          fsBlock = (1, genesisTime),
          fsBlockTimes = M.fromList [(0, genesisTime - blockSeconds), (1, genesisTime)],
          fsFees = (fakeTip, fakeBaseFee),
          fsTexts = M.fromList [(fakeTermsPath t, servedText t) | t <- [fakeGeneralTermsText, fakeNewGeneralTermsText, fakeCommunityTermsText, fakeNewCommunityTermsText]],
          fsFetched = [],
          fsClosed = False,
          fsLogs = [],
          fsSenders = M.empty,
          fsFinalized = Nothing
        }
  Warp.testWithApplication (pure $ fakeApp fnState) $ \fnPort ->
    action FakeEthNode {fnUrl = "http://127.0.0.1:" <> show fnPort, fnPort, fnState}
      `finally` atomically (modifyTVar' fnState $ \s -> s {fsClosed = True})

fakeChainConfig :: FakeEthNode -> ChainConfig
fakeChainConfig FakeEthNode {fnUrl} =
  ChainConfig
    { cRpcUrl = fnUrl,
      cChainId = fakeChainId,
      cController = fakeController,
      cSponsor = fakeSponsor,
      cBaseRegistrar = fakeBaseRegistrar,
      cResolver = fakeResolver,
      cServiceKey = fakeRegistrarKey,
      cConfirmations = 3,
      cGasLimitCap = 8000000,
      cMaxFeePerGas = fakeMaxFeePerGas,
      cPaymentsFrom = 0,
      cEarlierControllers = [],
      cLogBlocks = 1000
    }

fakeChainClient :: TVar ChaChaDRG -> FakeEthNode -> IO ChainClient
fakeChainClient g node@FakeEthNode {fnPort} = do
  c <- newChainClient g $ fakeChainConfig node
  connect <- HTTP.managerRawConnection HTTP.defaultManagerSettings
  let toNode hostAddress _ _ = connect hostAddress "127.0.0.1" fnPort
  ccManager <- HTTP.newManager HTTP.defaultManagerSettings {HTTP.managerRawConnection = pure toNode, HTTP.managerTlsConnection = pure toNode}
  pure c {ccManager}

answerCall :: FakeEthNode -> Address -> ByteString -> CallAnswer -> IO ()
answerCall FakeEthNode {fnState} to calldata a = atomically $ modifyTVar' fnState $ \s -> s {fsCalls = M.insert (unAddress to, calldata) a $ fsCalls s}

-- | The next call only is answered this way, then the call answers as before.
answerCallOnce :: FakeEthNode -> Address -> ByteString -> CallAnswer -> IO ()
answerCallOnce FakeEthNode {fnState} to calldata a = atomically $ modifyTVar' fnState $ \s -> s {fsCallsOnce = M.insert (unAddress to, calldata) a $ fsCallsOnce s}

-- | At this block and later ones the call answers this way, at earlier blocks as before.
answerCallFrom :: FakeEthNode -> Word64 -> Address -> ByteString -> CallAnswer -> IO ()
answerCallFrom FakeEthNode {fnState} block to calldata a = atomically $ modifyTVar' fnState $ \s -> s {fsCallsFrom = M.insert (unAddress to, calldata) (block, a) $ fsCallsFrom s}

-- | The call has no answer any more, as if the node failed it.
forgetCall :: FakeEthNode -> Address -> ByteString -> IO ()
forgetCall FakeEthNode {fnState} to calldata = atomically $ modifyTVar' fnState $ \s -> s {fsCalls = M.delete (unAddress to, calldata) $ fsCalls s}

-- | Every request for the method fails this way until 'clearFault'.
setFault :: FakeEthNode -> Text -> Fault -> IO ()
setFault FakeEthNode {fnState} method f = atomically $ modifyTVar' fnState $ \s -> s {fsFaults = M.insert method f $ fsFaults s}

clearFault :: FakeEthNode -> Text -> IO ()
clearFault FakeEthNode {fnState} method = atomically $ modifyTVar' fnState $ \s -> s {fsFaults = M.delete method $ fsFaults s}

-- | The next request for the method stops at the gate it returns.
gateNext :: FakeEthNode -> Text -> IO Gate
gateNext node method = do
  gate <- Gate <$> newEmptyTMVarIO <*> newEmptyTMVarIO
  gate <$ setFault node method (Gated gate)

-- | Returns once a request is held at the gate.
awaitGate :: Gate -> IO ()
awaitGate Gate {gArrived} = atomically $ readTMVar gArrived

releaseGate :: Gate -> IO ()
releaseGate Gate {gRelease} = atomically $ putTMVar gRelease ()

-- | Far longer than a request takes to reach its first chain read.
gateArrival :: Int
gateArrival = 5000000

-- | The action, run until its first request for the method is held at the gate.
pausedAt :: FakeEthNode -> Text -> IO a -> IO (Async a, Gate)
pausedAt node method action = do
  gate <- gateNext node method
  inFlight <- async action
  timeout gateArrival (awaitGate gate) >>= maybe (cancel inFlight >> fail ("no " <> T.unpack method <> " reached the gate")) (const $ pure (inFlight, gate))

revertFault :: ByteString -> Fault
revertFault = RpcError 3 "execution reverted" . Just . J.String . hex

-- | Sets the latest block's number and time.
setBlock :: FakeEthNode -> Word64 -> Word64 -> IO ()
setBlock FakeEthNode {fnState} number time = atomically $ modifyTVar' fnState $ \s -> s {fsBlock = (number, time), fsBlockTimes = M.insert number time $ fsBlockTimes s}

-- | The dry run of this calldata reverts with this data, or passes again with Nothing.
revertDryRun :: FakeEthNode -> ByteString -> Maybe ByteString -> IO ()
revertDryRun FakeEthNode {fnState} calldata revertData = atomically $ modifyTVar' fnState $ \s -> s {fsDryRuns = M.alter (const revertData) calldata $ fsDryRuns s}

setFees :: FakeEthNode -> Word64 -> Word64 -> IO ()
setFees FakeEthNode {fnState} tip baseFee = atomically $ modifyTVar' fnState $ \s -> s {fsFees = (tip, baseFee)}

-- | Mines a new block with these transaction hashes and receipt statuses, and returns its number.
-- A mined transaction of the pool uses its nonce, and the pool loses every transaction below it.
mine :: FakeEthNode -> [(ByteString, Bool)] -> IO Word64
mine FakeEthNode {fnState} txs = atomically $ do
  s@FakeState {fsBlock = (number, time), fsReceipts, fsPool, fsUsed} <- readTVar fnState
  let number' = number + 1
      mined = M.fromList [(h, (ok, number')) | (h, ok) <- txs]
      used = maximum $ fsUsed : [nonce + 1 | (nonce, raw) <- M.toList fsPool, keccak256 raw `M.member` mined]
  writeTVar fnState s {fsBlock = (number', time + blockSeconds), fsBlockTimes = M.insert number' (time + blockSeconds) $ fsBlockTimes s, fsReceipts = M.union mined fsReceipts, fsPool = M.dropWhileAntitone (< used) fsPool, fsUsed = used}
  pure number'

-- | The node forgets a transaction it has not mined, as after its own restart.
dropTransaction :: FakeEthNode -> ByteString -> IO ()
dropTransaction FakeEthNode {fnState} hash = atomically $ modifyTVar' fnState $ \s -> s {fsPool = M.filter ((/= hash) . keccak256) $ fsPool s}

-- | The node forgets a receipt, as a pruned node does; the nonce stays used.
pruneReceipt :: FakeEthNode -> ByteString -> IO ()
pruneReceipt FakeEthNode {fnState} hash = atomically $ modifyTVar' fnState $ \s -> s {fsReceipts = M.delete hash $ fsReceipts s}

-- | The key's next nonce goes to a transaction the node shows nothing of, and the pool loses its own at that nonce.
useNextNonce :: FakeEthNode -> IO ()
useNextNonce FakeEthNode {fnState} = atomically $ modifyTVar' fnState $ \s@FakeState {fsUsed, fsPool} -> s {fsUsed = fsUsed + 1, fsPool = M.delete fsUsed fsPool}

-- | The raw transactions in the order they were sent.
sentTransactions :: FakeEthNode -> IO [ByteString]
sentTransactions FakeEthNode {fnState} = reverse . fsSent <$> readTVarIO fnState

-- | Waits until the node has received at least this many raw transactions, and returns them in the order they were sent.
awaitSent :: FakeEthNode -> Int -> IO [ByteString]
awaitSent FakeEthNode {fnState} n = atomically $ do
  sent <- fsSent <$> readTVar fnState
  check $ length sent >= n
  pure $ reverse sent

fakeApp :: TVar FakeState -> Application
fakeApp st req respond = do
  body <- strictRequestBody req
  case JT.parseMaybe request =<< J.decode body of
    Just (method, params) ->
      fault method >>= \case
        Just HttpFailure -> respond $ responseLBS badGateway502 [] "bad gateway"
        Just Hang -> do
          atomically $ readTVar st >>= check . fsClosed
          reply $ rpcError (-32000) "node closed" Nothing
        Just (RpcError code message revertData) -> reply $ rpcError code message revertData
        Just NotJson -> respond $ responseLBS ok200 [] "<html>Sign in to provider-api-key</html>"
        Just (Answers v) -> reply ["result" .= v]
        Just (Slow delay) -> threadDelay delay >> answered method params
        Just (Gated Gate {gArrived, gRelease}) -> do
          atomically $ putTMVar gArrived ()
          atomically $ takeTMVar gRelease `orElse` (readTVar st >>= check . fsClosed)
          answered method params
        Nothing -> answered method params
    Nothing
      | requestMethod req == methodGet ->
          fault "GET" >>= \case
            Just (Slow delay) -> threadDelay delay >> text
            _ -> text
      | otherwise -> respond $ responseLBS badRequest400 [] "not a JSON-RPC request"
  where
    text = do
      let path = decodeUtf8 $ rawPathInfo req
      answer_ <- atomically $ do
        s@FakeState {fsTexts, fsFetched} <- readTVar st
        writeTVar st s {fsFetched = path : fsFetched}
        pure $ M.lookup path fsTexts
      respond $ case answer_ of
        Just (TextAnswer status headers body) -> responseLBS status headers body
        Nothing -> responseLBS notFound404 [] ""
    request = J.withObject "request" $ \o -> (,) <$> o .: "method" <*> o .: "params"
    -- a gate holds one request only
    fault method = atomically $ do
      s <- readTVar st
      case M.lookup method $ fsFaults s of
        f@(Just Gated {}) -> f <$ writeTVar st s {fsFaults = M.delete method $ fsFaults s}
        f -> pure f
    answered method params = reply =<< atomically (answer st method params)
    reply r = respond $ responseLBS ok200 [(hContentType, "application/json")] $ J.encode $ J.object $ ["jsonrpc" .= ("2.0" :: Text), "id" .= (1 :: Int)] <> r

answer :: TVar FakeState -> Text -> [J.Value] -> STM [JT.Pair]
answer st method params = do
  s@FakeState {fsCalls, fsCallsOnce, fsCallsFrom, fsSent, fsPool, fsReceipts, fsDryRuns, fsUsed, fsBlock = (number, time), fsBlockTimes, fsFees = (tip, baseFee), fsLogs, fsSenders, fsFinalized} <- readTVar st
  case (method, params) of
    ("eth_call", [call, J.String tag])
      | Just (to, calldata) <- JT.parseMaybe callTarget call,
        Just at <- if tag == "latest" then Just number else fromQuantity tag ->
          let key = (unAddress to, calldata)
              callAnswer = \case
                Just (Returns ret) -> result $ hex ret
                Just (Reverts revertData) -> rpcError 3 "execution reverted" (Just $ J.String $ hex revertData)
                Nothing -> rpcError (-32000) "no fake answer for this call" Nothing
           in case M.lookup key fsCallsOnce of
                Just a -> callAnswer (Just a) <$ writeTVar st s {fsCallsOnce = M.delete key fsCallsOnce}
                Nothing -> pure $ callAnswer $ case M.lookup key fsCallsFrom of
                  Just (from, a) | at >= from -> Just a
                  _ -> M.lookup key fsCalls <|> defaultCall key
    ("eth_estimateGas", call : _)
      | Just (_, calldata) <- JT.parseMaybe callTarget call,
        Just revertData <- M.lookup calldata fsDryRuns ->
          pure $ rpcError 3 "execution reverted" (Just $ J.String $ hex revertData)
    ("eth_estimateGas", _) -> pure $ result $ quantity fakeGas
    ("eth_getTransactionCount", [_, J.String "latest"]) -> pure $ result $ quantity $ toInteger fsUsed
    ("eth_getTransactionCount", [_, J.String "pending"]) ->
      pure $ result $ quantity $ toInteger $ fsUsed + fromIntegral (length $ takeWhile (`M.member` fsPool) [fsUsed ..])
    ("eth_feeHistory", _) -> pure $ result $ J.object ["reward" .= replicate 10 [quantity $ toInteger tip]]
    ("eth_chainId", _) -> pure $ result $ quantity $ toInteger fakeChainId
    ("eth_getBlockByNumber", [J.String "latest", _]) -> pure $ result $ blockJson baseFee number time
    ("eth_getBlockByNumber", [J.String "finalized", _]) -> pure $ result $ case fsFinalized of
      Just at | Just (_, t) <- M.lookupLE at fsBlockTimes -> blockJson baseFee at t
      _ -> blockJson baseFee number time
    -- a block not mined or set here has the time of the last one before it
    ("eth_getBlockByNumber", [J.String n, _])
      | Just at <- fromQuantity n -> pure $ result $ case M.lookupLE at fsBlockTimes of
          Just (_, t) | at <= number -> blockJson baseFee at t
          _ -> J.Null
    ("eth_getTransactionReceipt", [J.String h]) | Just hash <- fromHex h -> pure $ result $ case M.lookup hash fsReceipts of
      Just (ok, block) -> J.object ["transactionHash" .= h, "status" .= quantity (if ok then 1 else 0), "blockNumber" .= quantity (toInteger block)]
      Nothing -> J.Null
    ("eth_getLogs", [logFilter])
      | Just (addresses, topics, from, to) <- JT.parseMaybe logQuery logFilter ->
          pure $ result [logJson l | l@FakeLog {flAddress, flTopics, flBlock} <- fsLogs, flAddress `elem` addresses, flBlock >= from, flBlock <= to, length flTopics >= length topics, and (zipWith (\want t -> maybe True (elem t) want) topics flTopics)]
    ("eth_getTransactionByHash", [J.String h])
      | Just hash <- fromHex h,
        Just from <- M.lookup hash fsSenders ->
          pure $ result $ J.object ["hash" .= h, "from" .= from]
    ("eth_getTransactionByHash", [J.String h]) | Just hash <- fromHex h -> pure $ result $ case M.lookup hash fsReceipts of
      Just (_, block) -> J.object ["hash" .= h, "blockNumber" .= quantity (toInteger block)]
      Nothing
        | any ((== hash) . keccak256) fsPool -> J.object ["hash" .= h, "blockNumber" .= J.Null]
        | otherwise -> J.Null
    ("eth_sendRawTransaction", [J.String raw])
      | Just tx <- fromHex raw,
        Right Eip1559Tx {txNonce, txMaxFeePerGas, txMaxPriorityFeePerGas} <- decodeSignedTx tx -> do
          let accept = (result $ hex $ keccak256 tx) <$ writeTVar st s {fsSent = tx : fsSent, fsPool = M.insert txNonce tx fsPool}
          case M.lookup txNonce fsPool of
            _ | txNonce < fsUsed -> pure $ rpcError (-32000) "nonce too low" Nothing
            Just known
              | known == tx -> pure $ rpcError (-32000) "already known" Nothing
              -- geth and reth replace a pending transaction only when both its fees are at least 10% higher
              | Right Eip1559Tx {txMaxFeePerGas = knownMax, txMaxPriorityFeePerGas = knownTip} <- decodeSignedTx known,
                txMaxFeePerGas * 10 < knownMax * 11 || txMaxPriorityFeePerGas * 10 < knownTip * 11 ->
                  pure $ rpcError (-32000) "replacement transaction underpriced" Nothing
            _ -> accept
    _ -> pure $ rpcError (-32601) "method not found" Nothing
  where
    result v = ["result" .= v]
    callTarget = J.withObject "call" $ \o -> (,) <$> o .: "to" <*> (maybe (fail "not hex data") pure . fromHex =<< o .: "data")
    logQuery = J.withObject "filter" $ \o -> do
      addresses <- o .: "address"
      topics <- o .: "topics" >>= mapM (mapM (mapM (maybe (fail "not a hex topic") pure . fromHex)))
      from <- o .: "fromBlock" >>= maybe (fail "not a block") pure . fromQuantity
      to <- o .: "toBlock" >>= maybe (fail "not a block") pure . fromQuantity
      pure (addresses :: [Address], topics :: [Maybe [ByteString]], from, to)
    logJson FakeLog {flAddress, flTopics, flData, flBlock, flTx, flIndex} =
      J.object ["address" .= flAddress, "topics" .= map hex flTopics, "data" .= hex flData, "blockNumber" .= quantity (toInteger flBlock), "transactionHash" .= hex flTx, "logIndex" .= quantity (toInteger flIndex)]

blockJson :: Word64 -> Word64 -> Word64 -> J.Value
blockJson baseFee number time = J.object ["number" .= quantity (toInteger number), "timestamp" .= quantity (toInteger time), "baseFeePerGas" .= quantity (toInteger baseFee)]

rpcError :: Int -> Text -> Maybe J.Value -> [JT.Pair]
rpcError code message revertData = ["error" .= J.object (["code" .= code, "message" .= message] <> maybe [] (\d -> ["data" .= d]) revertData)]

quantity :: Integer -> Text
quantity n = "0x" <> T.pack (showHex n "")

fromQuantity :: Text -> Maybe Word64
fromQuantity t = case T.stripPrefix "0x" t of
  Just h | [(n, "")] <- readHex (T.unpack h) -> Just n
  _ -> Nothing

fromHex :: Text -> Maybe ByteString
fromHex t = T.stripPrefix "0x" t >>= eitherToMaybe . convertFromBase Base16 . encodeUtf8

address :: ByteString -> Address
address = either error id . strDecode

unhex :: ByteString -> ByteString
unhex = either error id . convertFromBase Base16
