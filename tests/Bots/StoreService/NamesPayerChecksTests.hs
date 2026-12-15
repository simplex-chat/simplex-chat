{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Bots.StoreService.NamesPayerChecksTests (namesPayerChecksTests) where

import Bots.StoreService.FakeEthNode
import Bots.StoreService.NamesContractsTests (minPriceCentsPerYear)
import Bots.StoreService.WebTests (withServiceStore)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Control.Monad (forM_)
import Crypto.Random (ChaChaDRG)
import Data.Aeson ((.=))
import qualified Data.Aeson as J
import Data.Aeson.Types (parseMaybe)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Data.Time.Clock (addUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Word (Word64)
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.HTTP.Types (hContentType, status200, status500)
import Network.Wai (Application, responseLBS, strictRequestBody)
import qualified Network.Wai.Handler.Warp as Warp
import Simplex.Messaging.Util (tshow)
import StoreService.Config (NodeConfig (..), providerTimeoutMicros)
import StoreService.Providers.BitcoinNode (payerHashesOf)
import Simplex.Messaging.Agent.Store.Common (DBStore, withTransaction)
import Simplex.Messaging.Crypto (keccak256)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Encoding.String (strEncode)
import Simplex.Messaging.Eth.Address (Address, unAddress)
import Simplex.Messaging.SimplexName (SimplexTLD (..))
import StoreService.Names.Abi (AbiValue (..), abiBytes, abiTuple, addressWord, selector, uint256)
import StoreService.Names.Chain (ChainClient (..), ChainConfig (..), Hex32 (..))
import StoreService.Names.Contracts (newContracts)
import StoreService.Names.PayerChecks
import StoreService.Names.Store (EthPayment (..), EthPaymentKind (..), ethPayments)
import StoreService.Sanctions (ListedAddress (..), ListedHash (..), Sanctions (..), SanctionsList (..))
import Test.Hspec

namesPayerChecksTests :: Spec
namesPayerChecksTests = describe "StoreService names: payer checks" $ do
  g <- runIO C.newRandom
  it "reads the ether payments past the cursor and tells a listed sender once per payment" $ testListedSender g
  it "takes a renewal's holder from the terms acceptance of its transaction" $ testRenewalHolder g
  it "keeps no registration without ether, as the store service's registrations are" $ testUnpaidRegistration g
  it "tells a listed holder once, and again only when the address's entries change" $ testListedHolder g
  it "reads an earlier controller from its own block, apart from the current one" $ testEarlierController g
  it "writes an amount of wei as ETH" testEthText
  it "splits the blocks into ranges of the configured size" testBlockRanges
  it "reads the payers of many invoices by one walk of the blocks, by id with a transaction index, and names the pruned blocks" testPayersOfMany

testPayersOfMany :: IO ()
testPayersOfMany = do
  manager <- newManager defaultManagerSettings
  forM_ [(False, Nothing), (True, Nothing), (False, Just 3)] $ \(txIndex, prunedBelow) -> do
    reads' <- newIORef []
    Warp.testWithApplication (pure $ fakeNode reads' txIndex prunedBelow) $ \port -> do
      let node = NodeConfig {ncUrl = "http://127.0.0.1:" <> tshow port, ncUser = "store", ncPassword = "secret"}
          since = posixSecondsToUTCTime 1796499000
      read' <- payerHashesOf manager providerTimeoutMicros node [(since, ["tx-a"]), (since, ["tx-b"]), (since, ["tx-a", "tx-b"])]
      blocks <- readIORef reads'
      case (txIndex, prunedBelow) of
        (False, Nothing) -> do
          read' `shouldBe` [Right (Just [hashA]), Right (Just [hashB]), Right (Just [hashA, hashB])]
          length blocks `shouldBe` length (S.fromList blocks)
        (True, _) -> do
          read' `shouldBe` [Right (Just [hashA]), Right (Just [hashB]), Right (Just [hashA, hashB])]
          blocks `shouldBe` []
        (False, Just _) -> map (either (const Nothing) Just) read' `shouldBe` [Nothing, Just (Just [hashB]), Nothing]
  where
    hashA = LHBtc $ BC.replicate 20 '\x11'
    hashB = LHBtc $ BC.replicate 20 '\x22'
    fakeNode :: IORef [Text] -> Bool -> Maybe Int -> Application
    fakeNode reads' txIndex prunedBelow req respond = do
      body <- strictRequestBody req
      let ok result = respond $ responseLBS status200 [(hContentType, "application/json")] $ J.encode $ J.object ["result" .= result, "error" .= J.Null, "id" .= ("store" :: Text)]
          unknown = respond $ responseLBS status500 [(hContentType, "application/json")] $ J.encode $ J.object ["result" .= J.Null, "error" .= J.object ["code" .= (-5 :: Int), "message" .= ("No such transaction" :: Text)], "id" .= ("store" :: Text)]
          spends scriptHex = ok $ J.object ["vin" .= [J.object ["prevout" .= J.object ["scriptPubKey" .= J.object ["hex" .= (scriptHex :: Text)]]]]]
      case J.decode body >>= parseMaybe (J.withObject "call" $ \o -> (,) <$> o J..: "method" <*> o J..: "params") :: Maybe (Text, [J.Value]) of
        Just ("getblockchaininfo", []) -> ok $ J.object $ ["pruned" .= isJust prunedBelow] <> maybe [] (\h -> ["pruneheight" .= h]) prunedBelow
        Just ("getindexinfo", []) -> ok $ J.object ["txindex" .= J.object ["synced" .= True] | txIndex]
        Just ("getbestblockhash", []) -> ok ("b5" :: Text)
        Just ("getblock", [J.String h, _]) | Just b <- lookup h chainBlocks -> modifyIORef' reads' (h :) >> ok b
        Just ("getrawtransaction", [J.String tx, J.Number 1]) | txIndex, Just b <- lookup tx inBlocks -> ok $ J.object ["blockhash" .= b, "vin" .= ([] :: [J.Value])]
        Just ("getrawtransaction", [J.String "tx-a", J.Number 2, J.String "b2"]) -> spends ("76a914" <> T.replicate 20 "11" <> "88ac")
        Just ("getrawtransaction", [J.String "tx-b", J.Number 2, J.String "b4"]) -> spends ("0014" <> T.replicate 20 "22")
        _ -> unknown
    inBlocks = [("tx-a", "b2" :: Text), ("tx-b", "b4")]
    chainBlocks = [("b" <> tshow n, block n) | n <- [1 .. 5 :: Int]]
    block n =
      J.object $
        ["time" .= (1796499000 - 4000 + 1000 * n), "height" .= n, "tx" .= [tx | (tx, b) <- inBlocks, b == "b" <> tshow n]]
          <> ["previousblockhash" .= ("b" <> tshow (n - 1)) | n > 1]

payer, owner, holder, other :: Address
payer = address "0x1111111111111111111111111111111111111111"
owner = address "0x2222222222222222222222222222222222222222"
holder = address "0x3333333333333333333333333333333333333333"
other = address "0x4444444444444444444444444444444444444444"

earlierController :: Address
earlierController = address "0x8005011c6e966656cdb9a222e9a4792600a37219"

data Checks = Checks {cStore :: DBStore, cChecks :: PayerChecks, cReports :: TVar [Text], cNode :: FakeEthNode}

withChecks :: TVar ChaChaDRG -> [(Address, Text)] -> (FakeEthNode -> IO ()) -> (Checks -> IO ()) -> IO ()
withChecks g listed setup test = withServiceStore $ \cStore -> withFakeEthNode $ \cNode -> do
  setup cNode
  answerCall cNode fakeBaseRegistrar (selector "totalSupply()") $ Returns $ uint256 (0 :: Int)
  ct <- newContracts cStore TLDSimplex minPriceCentsPerYear =<< fakeChainClient g cNode
  sanctions <- listing listed
  cReports <- newTVarIO []
  cChecks <- newPayerChecks ct cStore TLDSimplex (\r -> atomically $ modifyTVar' cReports (<> [r])) sanctions
  setBlock cNode 20 (genesisTime + 240)
  test Checks {cStore, cChecks, cReports, cNode}

listing :: [(Address, Text)] -> IO Sanctions
listing listed = do
  now <- getCurrentTime
  sList <- newTVarIO SanctionsList {slSources = [("ofac", now)], slHashes = M.fromList [(LHEvm $ unAddress a, [ListedAddress {laAddress = addressText a, laEntries = entries}]) | (a, entries) <- listed]}
  sFileTime <- newTVarIO (Just now)
  sAlerted <- newTVarIO S.empty
  pure Sanctions {sFile = "", sList, sFileTime, sAlerted}

addressText :: Address -> Text
addressText = decodeLatin1 . strEncode

sanctionReports :: Checks -> IO [Text]
sanctionReports Checks {cReports} = filter ("sanctions: " `T.isPrefixOf`) <$> readTVarIO cReports

registered :: FakeEthNode -> Address -> Word64 -> ByteString -> Text -> Address -> Address -> Integer -> IO ()
registered node controller block tx label nameOwner sender cost = do
  addLog node FakeLog {flAddress = controller, flTopics = [unHex32 registeredTopic, keccak256 (encodeUtf8 label), addressWord nameOwner], flData = abiTuple [Dynamic (abiBytes $ encodeUtf8 label), Static (uint256 cost), Static (uint256 (0 :: Int)), Static (uint256 (genesisTime + 2 * 365 * 86400)), Static (B.replicate 32 0)], flBlock = block, flTx = tx, flIndex = 0}
  setSender node tx sender

renewed :: FakeEthNode -> Word64 -> ByteString -> Text -> Address -> Address -> Integer -> IO ()
renewed node block tx label nameHolder sender cost = do
  addLog node FakeLog {flAddress = fakeController, flTopics = [unHex32 renewedTopic, keccak256 (encodeUtf8 label)], flData = abiTuple [Dynamic (abiBytes $ encodeUtf8 label), Static (uint256 cost), Static (uint256 (genesisTime + 3 * 365 * 86400)), Static (B.replicate 32 0)], flBlock = block, flTx = tx, flIndex = 1}
  addLog node FakeLog {flAddress = fakeNamePolicy, flTopics = [keccak256 "GeneralTermsAccepted(string,address,bytes32)", addressWord nameHolder], flData = abiTuple [Dynamic (abiBytes $ encodeUtf8 label), Static (B.replicate 32 1)], flBlock = block, flTx = tx, flIndex = 0}
  setSender node tx sender

txHash :: Int -> ByteString
txHash n = keccak256 $ encodeUtf8 $ T.pack $ show n

testListedSender :: TVar ChaChaDRG -> IO ()
testListedSender g = withChecks g [(payer, "OFAC SDN")] (\node -> registered node fakeController 5 (txHash 1) "alicebakery" owner payer (10 ^ (16 :: Int))) $ \c@Checks {cStore, cChecks, cNode} -> do
  payerChecksPass cChecks
  [p] <- withTransaction cStore ethPayments
  (epKind p, epRecorded p, epSender p, epCost p, epBlock p) `shouldBe` (EPRegistration, owner, payer, 10 ^ (16 :: Int), 5)
  [msg] <- sanctionReports c
  msg `shouldSatisfy` T.isPrefixOf "sanctions: alicebakery.simplex was paid from a listed address in transaction "
  msg `shouldSatisfy` T.isInfixOf ", a registration of 0.01 ETH: "
  msg `shouldSatisfy` T.isSuffixOf (addressText payer <> ": OFAC SDN")
  registered cNode fakeController 21 (txHash 2) "carolshop" other other (10 ^ (16 :: Int))
  setBlock cNode 30 (genesisTime + 360)
  payerChecksPass cChecks
  map epBlock <$> withTransaction cStore ethPayments `shouldReturn` [5, 21]
  length <$> sanctionReports c `shouldReturn` 1

testRenewalHolder :: TVar ChaChaDRG -> IO ()
testRenewalHolder g = withChecks g [(holder, "UK")] (\node -> renewed node 6 (txHash 3) "bobsbakery" holder other (5 * 10 ^ (15 :: Int))) $ \c@Checks {cStore, cChecks} -> do
  payerChecksPass cChecks
  [p] <- withTransaction cStore ethPayments
  (epKind p, epRecorded p, epSender p) `shouldBe` (EPRenewal, holder, other)
  [msg] <- sanctionReports c
  msg `shouldSatisfy` T.isInfixOf ", a renewal of 0.005 ETH: "

testUnpaidRegistration :: TVar ChaChaDRG -> IO ()
testUnpaidRegistration g = withChecks g [(owner, "SECO")] (\node -> registered node fakeController 7 (txHash 4) "davesgarage" owner fakeSponsor 0) $ \c@Checks {cStore, cChecks} -> do
  payerChecksPass cChecks
  withTransaction cStore ethPayments `shouldReturn` []
  sanctionReports c `shouldReturn` []

testListedHolder :: TVar ChaChaDRG -> IO ()
testListedHolder g = withChecks g [(holder, "OFAC SDN")] (const $ pure ()) $ \c@Checks {cChecks = pc@PayerChecks {pcSanctions = Sanctions {sList, sFileTime}}, cNode} -> do
  let tokenId = keccak256 "erinsbooks"
      answer signature args = answerCall cNode fakeBaseRegistrar (selector signature <> args) . Returns
  answer "totalSupply()" "" $ uint256 (1 :: Int)
  answer "tokenByIndex(uint256)" (uint256 (0 :: Int)) tokenId
  answer "nameExpires(uint256)" tokenId $ uint256 (genesisTime + 365 * 86400)
  answer "labelOf(uint256)" tokenId $ abiTuple [Dynamic (abiBytes "erinsbooks")]
  answer "ownerOf(uint256)" tokenId $ addressWord holder
  addLog cNode FakeLog {flAddress = fakeBaseRegistrar, flTopics = [unHex32 transferTopic, addressWord other, addressWord holder, tokenId], flData = "", flBlock = 9, flTx = txHash 5, flIndex = 0}
  payerChecksPass pc
  [msg] <- sanctionReports c
  msg `shouldSatisfy` T.isPrefixOf "sanctions: erinsbooks.simplex is held by a listed address since "
  msg `shouldSatisfy` T.isSuffixOf (addressText holder <> ": OFAC SDN")
  now <- getCurrentTime
  atomically $ writeTVar sFileTime $ Just $ addUTCTime 60 now
  payerChecksPass pc
  length <$> sanctionReports c `shouldReturn` 1
  atomically $ do
    modifyTVar' sList $ \l -> l {slHashes = M.fromList [(LHEvm $ unAddress holder, [ListedAddress {laAddress = addressText holder, laEntries = "OFAC SDN; UK"}])]}
    writeTVar sFileTime $ Just $ addUTCTime 120 now
  payerChecksPass pc
  map (T.isSuffixOf "OFAC SDN; UK") <$> sanctionReports c `shouldReturn` [False, True]

testEarlierController :: TVar ChaChaDRG -> IO ()
testEarlierController g = withServiceStore $ \st -> withFakeEthNode $ \node -> do
  answerCall node fakeBaseRegistrar (selector "totalSupply()") $ Returns $ uint256 (0 :: Int)
  registered node earlierController 3 (txHash 6) "frankfarm" payer payer (10 ^ (16 :: Int))
  registered node earlierController 1 (txHash 7) "olderfarm" payer payer (10 ^ (16 :: Int))
  client <- fakeChainClient g node
  ct <- newContracts st TLDSimplex minPriceCentsPerYear client
  sanctions <- listing []
  pc <- newPayerChecks ct st TLDSimplex (\_ -> pure ()) sanctions
  setBlock node 20 (genesisTime + 240)
  payerChecksPass pc
  withTransaction st ethPayments `shouldReturn` []
  ct' <- newContracts st TLDSimplex minPriceCentsPerYear =<< withEarlier client
  pc' <- newPayerChecks ct' st TLDSimplex (\_ -> pure ()) sanctions
  payerChecksPass pc'
  map (\p -> (epController p, epLabel p)) <$> withTransaction st ethPayments `shouldReturn` [(earlierController, "frankfarm")]
  where
    withEarlier client = pure client {ccConfig = (ccConfig client) {cEarlierControllers = [(earlierController, 2)]}}

testEthText :: IO ()
testEthText = do
  ethText (10 ^ (16 :: Int)) `shouldBe` "0.01"
  ethText (10 ^ (18 :: Int)) `shouldBe` "1"
  ethText 1 `shouldBe` "0.000000000000000001"
  ethText (15 * 10 ^ (17 :: Int)) `shouldBe` "1.5"

testBlockRanges :: IO ()
testBlockRanges = do
  blockRanges 1000 26456860 26458000 `shouldBe` [(26456860, 26457859), (26457860, 26458000)]
  blockRanges 10 5 5 `shouldBe` [(5, 5)]
  blockRanges 10 6 5 `shouldBe` []
