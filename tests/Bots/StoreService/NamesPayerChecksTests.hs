{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Bots.StoreService.NamesPayerChecksTests (namesPayerChecksTests) where

import Bots.StoreService.FakeEthNode
import Bots.StoreService.NamesContractsTests (minPriceCentsPerYear)
import Bots.StoreService.WebTests (withServiceStore)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Control.Monad (forM_, unless)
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
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.Word (Word64)
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.HTTP.Types (hContentType, status200, status500)
import Network.Wai (Application, responseLBS, strictRequestBody)
import qualified Network.Wai.Handler.Warp as Warp
import Simplex.Messaging.Agent.Store.Common (DBStore, withTransaction)
import Simplex.Messaging.Crypto (keccak256)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Encoding.String (strEncode)
import Simplex.Messaging.Eth.Address (Address, unAddress)
import Simplex.Messaging.SimplexName (SimplexTLD (..))
import Simplex.Messaging.Util (tshow)
import StoreService.Config (NodeConfig (..), providerTimeoutMicros)
import StoreService.Names.Abi (AbiValue (..), abiArray, abiBytes, abiTuple, addressWord, hex, selector, uint256)
import StoreService.Names.Chain (ChainClient (..), ChainConfig (..), Hex32 (..))
import StoreService.Names.Contracts (newContracts)
import StoreService.Names.PayerChecks
import StoreService.Names.Store (EthPayment (..), EthPaymentKind (..), ethPayments)
import StoreService.Providers.BitcoinNode (payerHashesOf)
import StoreService.Sanctions (ListedAddress (..), ListedHash (..), Sanctions (..), SanctionsList (..))
import Test.Hspec

namesPayerChecksTests :: Spec
namesPayerChecksTests = describe "StoreService names: payer checks" $ do
  g <- runIO C.newRandom
  it "reads the ether payments past the cursor up to the finalized block, and tells a listed payer once per payment with its dispute day" $ testListedSender g
  it "takes each renewal's holder from the terms acceptance of its transaction and label, at the name policy of its range" $ testRenewalHolder g
  it "keeps no registration or renewal without ether, as the store service's are" $ testUnpaidPayments g
  it "tells the listed holders of a live name with their roles, again only when they change, and again after a relisting; a name in its grace period or never registered is not checked" $ testListedHolder g
  it "reads an earlier controller from its own block, without a dispute day" $ testEarlierController g
  it "tells a failed read of the payments once while it lasts, with the controller and the blocks" $ testReadFailure g
  it "checks every payment again a day after the last full check, and tells it again after a relisting or with changed entries" $ testDailyCheck g
  it "writes an amount of wei as ETH" testEthText
  it "splits the blocks into ranges of the configured size" testBlockRanges
  it "reads the payers of many invoices by id, else by one walk of the blocks, and names the pruned blocks" testPayersOfMany

testPayersOfMany :: IO ()
testPayersOfMany = do
  manager <- newManager defaultManagerSettings
  forM_ [(False, Nothing), (True, Nothing), (False, Just 3)] $ \(byId, prunedBelow) -> do
    reads' <- newIORef []
    Warp.testWithApplication (pure $ fakeNode reads' byId prunedBelow) $ \port -> do
      let node = NodeConfig {ncUrl = "http://127.0.0.1:" <> tshow port, ncUser = "store", ncPassword = "secret"}
          since = posixSecondsToUTCTime 1796499000
      read' <- payerHashesOf manager providerTimeoutMicros node [(since, ["tx-a"]), (since, ["tx-b"]), (since, ["tx-a", "tx-b"])]
      blocks <- readIORef reads'
      case (byId, prunedBelow) of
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
    fakeNode reads' byId prunedBelow req respond = do
      body <- strictRequestBody req
      let ok result = respond $ responseLBS status200 [(hContentType, "application/json")] $ J.encode $ J.object ["result" .= result, "error" .= J.Null, "id" .= ("store" :: Text)]
          unknown = respond $ responseLBS status500 [(hContentType, "application/json")] $ J.encode $ J.object ["result" .= J.Null, "error" .= J.object ["code" .= (-5 :: Int), "message" .= ("No such transaction" :: Text)], "id" .= ("store" :: Text)]
          spends scriptHex = ok $ J.object ["vin" .= [J.object ["prevout" .= J.object ["scriptPubKey" .= J.object ["hex" .= (scriptHex :: Text)]]]]]
      case J.decode body >>= parseMaybe (J.withObject "call" $ \o -> (,) <$> o J..: "method" <*> o J..: "params") :: Maybe (Text, [J.Value]) of
        Just ("getblockchaininfo", []) -> ok $ J.object $ ["pruned" .= isJust prunedBelow] <> maybe [] (\h -> ["pruneheight" .= h]) prunedBelow
        Just ("getbestblockhash", []) -> ok ("b5" :: Text)
        Just ("getblock", [J.String h, _]) | Just b <- lookup h chainBlocks -> modifyIORef' reads' (h :) >> ok b
        Just ("getrawtransaction", [J.String tx, J.Number 1]) | byId, Just b <- lookup tx inBlocks -> ok $ J.object ["blockhash" .= b, "vin" .= ([] :: [J.Value])]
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

earlierController, newPolicy, censusRegistry, censusSubnames :: Address
earlierController = address "0x8005011c6e966656cdb9a222e9a4792600a37219"
newPolicy = address "0x5555555555555555555555555555555555555555"
censusRegistry = address "0x6666666666666666666666666666666666666666"
censusSubnames = address "0x7777777777777777777777777777777777777777"

censusBase :: ByteString
censusBase = B.replicate 32 0x11

data Checks = Checks {cStore :: DBStore, cChecks :: PayerChecks, cReports :: TVar [Text], cNode :: FakeEthNode}

withChecks :: TVar ChaChaDRG -> [(Address, Text)] -> (FakeEthNode -> IO ()) -> (Checks -> IO ()) -> IO ()
withChecks g listed setup test = withServiceStore $ \cStore -> withFakeEthNode $ \cNode -> do
  answerNames cNode []
  setup cNode
  client <- fakeChainClient g cNode
  ct <- newContracts cStore TLDSimplex minPriceCentsPerYear client {ccConfig = (ccConfig client) {cLogBlocks = 5}}
  sanctions <- listing listed
  cReports <- newTVarIO []
  cChecks <- newPayerChecks ct cStore TLDSimplex (\r -> atomically $ modifyTVar' cReports (<> [r])) sanctions
  setBlock cNode 20 (genesisTime + 240)
  test Checks {cStore, cChecks, cReports, cNode}
  sentTransactions cNode `shouldReturn` []

answerNames :: FakeEthNode -> [(Text, Word64, Address, Address, [(Text, Address)])] -> IO ()
answerNames node names = do
  answer fakeBaseRegistrar "ens()" "" $ addressWord censusRegistry
  answer fakeBaseRegistrar "subnameHook()" "" $ addressWord censusSubnames
  answer fakeBaseRegistrar "baseNode()" "" censusBase
  answer fakeBaseRegistrar "totalSupply()" "" $ uint256 (length names)
  forM_ (zip [0 :: Int ..] names) $ \(i, (label, expiry, tokenHolder, recordsOwner, subnames)) -> do
    let lh = keccak256 (encodeUtf8 label)
        n = keccak256 (censusBase <> lh)
    answer fakeBaseRegistrar "tokenByIndex(uint256)" (uint256 i) lh
    answer fakeBaseRegistrar "nameExpires(uint256)" lh (uint256 expiry)
    answer fakeBaseRegistrar "labelOf(uint256)" lh (abiTuple [Dynamic (abiBytes $ encodeUtf8 label)])
    answer fakeBaseRegistrar "ownerOf(uint256)" lh (addressWord tokenHolder)
    answer censusRegistry "owner(bytes32)" n (addressWord recordsOwner)
    answer censusSubnames "childrenLength(bytes32)" n (uint256 (length subnames))
    unless (null subnames) $
      answer censusSubnames "getChildren(bytes32,uint256,uint256)" (n <> uint256 (0 :: Int) <> uint256 (100 :: Int)) $
        abiTuple [Dynamic (uint256 (length subnames) <> B.concat [keccak256 (encodeUtf8 s) | (s, _) <- subnames]), Dynamic (abiArray [abiBytes (encodeUtf8 s) | (s, _) <- subnames])]
    forM_ subnames $ \(s, subnameHolder) -> do
      let sn = keccak256 (n <> keccak256 (encodeUtf8 s))
      answer censusSubnames "ownerOf(uint256)" sn (addressWord subnameHolder)
      answer censusSubnames "childrenLength(bytes32)" sn (uint256 (0 :: Int))
  where
    answer to signature args = answerCall node to (selector signature <> args) . Returns

listing :: [(Address, Text)] -> IO Sanctions
listing listed = do
  now <- getCurrentTime
  sList <- newTVarIO SanctionsList {slSources = [("ofac", now)], slHashes = M.fromList [(LHEvm $ unAddress a, [ListedAddress {laAddress = addressText a, laEntries = entries}]) | (a, entries) <- listed]}
  sFileTime <- newTVarIO (Just now)
  sAlerted <- newTVarIO S.empty
  pure Sanctions {sFile = "", sList, sFileTime, sAlerted}

listAddress :: TVar SanctionsList -> Address -> Text -> IO ()
listAddress sList a entries = atomically $ modifyTVar' sList $ \l -> l {slHashes = M.insert (LHEvm $ unAddress a) [ListedAddress {laAddress = addressText a, laEntries = entries}] (slHashes l)}

delistAddress :: TVar SanctionsList -> Address -> IO ()
delistAddress sList a = atomically $ modifyTVar' sList $ \l -> l {slHashes = M.delete (LHEvm $ unAddress a) (slHashes l)}

addressText :: Address -> Text
addressText = decodeLatin1 . strEncode

reportsWith :: Text -> Checks -> IO [Text]
reportsWith prefix Checks {cReports} = filter (prefix `T.isPrefixOf`) <$> readTVarIO cReports

sanctionReports :: Checks -> IO [Text]
sanctionReports = reportsWith "sanctions: "

registered :: FakeEthNode -> Address -> Word64 -> ByteString -> Text -> Address -> Address -> Integer -> IO ()
registered node controller block tx label nameOwner sender cost = do
  addLog node FakeLog {flAddress = controller, flTopics = [unHex32 registeredTopic, keccak256 (encodeUtf8 label), addressWord nameOwner], flData = abiTuple [Dynamic (abiBytes $ encodeUtf8 label), Static (uint256 cost), Static (uint256 (0 :: Int)), Static (uint256 (genesisTime + 2 * 365 * 86400)), Static (B.replicate 32 0)], flBlock = block, flTx = tx, flIndex = 0}
  setSender node tx sender

accepted :: FakeEthNode -> Address -> Word64 -> ByteString -> Word64 -> Text -> Address -> IO ()
accepted node policy block tx index label nameHolder =
  addLog node FakeLog {flAddress = policy, flTopics = [keccak256 "GeneralTermsAccepted(string,address,bytes32)", addressWord nameHolder], flData = abiTuple [Dynamic (abiBytes $ encodeUtf8 label), Static (B.replicate 32 1)], flBlock = block, flTx = tx, flIndex = index}

renewal :: FakeEthNode -> Word64 -> ByteString -> Word64 -> Text -> Integer -> IO ()
renewal node block tx index label cost =
  addLog node FakeLog {flAddress = fakeController, flTopics = [unHex32 renewedTopic, keccak256 (encodeUtf8 label)], flData = abiTuple [Dynamic (abiBytes $ encodeUtf8 label), Static (uint256 cost), Static (uint256 (genesisTime + 3 * 365 * 86400)), Static (B.replicate 32 0)], flBlock = block, flTx = tx, flIndex = index}

txHash :: Int -> ByteString
txHash n = keccak256 $ encodeUtf8 $ T.pack $ show n

isoAt :: Word64 -> Text
isoAt = T.pack . iso8601Show . posixSecondsToUTCTime . fromIntegral

testListedSender :: TVar ChaChaDRG -> IO ()
testListedSender g = withChecks g [(payer, "OFAC SDN")] (\node -> registered node fakeController 5 (txHash 1) "alicebakery" owner payer (10 ^ (16 :: Int))) $ \c@Checks {cStore, cChecks, cNode} -> do
  payerChecksPass cChecks
  [(p, _)] <- withTransaction cStore ethPayments
  (epKind p, epRecorded p, epSender p, epCost p, epBlock p, epDisputeUntil p) `shouldBe` (EPRegistration, owner, payer, 10 ^ (16 :: Int), 5, Just $ posixSecondsToUTCTime $ fromIntegral $ genesisTime + 14 * 86400)
  sanctionReports c
    `shouldReturn` ["sanctions: alicebakery.simplex was paid from a listed address in transaction " <> hex (txHash 1) <> " on 2026-01-01T00:00:00Z, a registration of 0.01 ETH; it could be ended until 2026-01-15T00:00:00Z: " <> addressText payer <> ": OFAC SDN"]
  registered cNode fakeController 21 (txHash 2) "carolshop" other other (10 ^ (16 :: Int))
  recent <- floor . utcTimeToPOSIXSeconds <$> getCurrentTime
  setBlock cNode 26 recent
  registered cNode fakeController 26 (txHash 3) "davesgarage" payer payer (2 * 10 ^ (16 :: Int))
  setFinalized cNode 25
  payerChecksPass cChecks
  map (epBlock . fst) <$> withTransaction cStore ethPayments `shouldReturn` [5, 21]
  setFinalized cNode 26
  payerChecksPass cChecks
  map (epBlock . fst) <$> withTransaction cStore ethPayments `shouldReturn` [5, 21, 26]
  drop 1 <$> sanctionReports c
    `shouldReturn` ["sanctions: davesgarage.simplex was paid from a listed address in transaction " <> hex (txHash 3) <> " on " <> isoAt recent <> ", a registration of 0.02 ETH; it can be ended until " <> isoAt (recent + 14 * 86400) <> ": " <> addressText payer <> ": OFAC SDN"]

testRenewalHolder :: TVar ChaChaDRG -> IO ()
testRenewalHolder g = withChecks g [(holder, "UK")] setup $ \c@Checks {cStore, cChecks} -> do
  payerChecksPass cChecks
  payments <- map fst <$> withTransaction cStore ethPayments
  [(epLabel p, epKind p, epRecorded p, epSender p, epDisputeUntil p) | p <- payments]
    `shouldBe` [("bobsbakery", EPRenewal, holder, other, Nothing), ("carolshop", EPRenewal, owner, other, Nothing), ("erinsbooks", EPRenewal, payer, other, Nothing)]
  [msg] <- sanctionReports c
  msg `shouldSatisfy` T.isPrefixOf "sanctions: bobsbakery.simplex was paid from a listed address in transaction "
  msg `shouldSatisfy` T.isSuffixOf (", a renewal of 0.005 ETH: " <> addressText holder <> ": UK")
  where
    setup node = do
      accepted node fakeNamePolicy 6 (txHash 3) 0 "bobsbakery" holder
      renewal node 6 (txHash 3) 1 "bobsbakery" (5 * 10 ^ (15 :: Int))
      accepted node fakeNamePolicy 6 (txHash 3) 2 "carolshop" owner
      renewal node 6 (txHash 3) 3 "carolshop" (5 * 10 ^ (15 :: Int))
      setSender node (txHash 3) other
      answerCallFrom node 10 fakeController (selector "namePolicy()") $ Returns $ addressWord newPolicy
      accepted node newPolicy 12 (txHash 4) 0 "erinsbooks" payer
      accepted node fakeNamePolicy 12 (txHash 4) 1 "erinsbooks" holder
      renewal node 12 (txHash 4) 2 "erinsbooks" (10 ^ (15 :: Int))
      setSender node (txHash 4) other

testUnpaidPayments :: TVar ChaChaDRG -> IO ()
testUnpaidPayments g = withChecks g [(owner, "SECO")] setup $ \c@Checks {cStore, cChecks} -> do
  payerChecksPass cChecks
  withTransaction cStore ethPayments `shouldReturn` []
  sanctionReports c `shouldReturn` []
  where
    setup node = do
      registered node fakeController 7 (txHash 4) "davesgarage" owner fakeSponsor 0
      accepted node fakeNamePolicy 8 (txHash 5) 0 "davesgarage" owner
      renewal node 8 (txHash 5) 1 "davesgarage" 0
      setSender node (txHash 5) fakeSponsor

testListedHolder :: TVar ChaChaDRG -> IO ()
testListedHolder g = withChecks g [(holder, "OFAC SDN"), (payer, "SECO")] (const $ pure ()) $ \c@Checks {cChecks = pc@PayerChecks {pcSanctions = Sanctions {sList, sFileTime}}, cNode} -> do
  let live = genesisTime + 365 * 86400
      erinsbooks entries = "sanctions: erinsbooks.simplex, registered until 2027-01-01T00:00:00Z, is held by a listed address: " <> addressText holder <> " (the name since 2026-01-01T00:00:00Z, its records, its subnames shop.erinsbooks.simplex): " <> entries
      newVersion seconds = getCurrentTime >>= \now -> atomically $ writeTVar sFileTime $ Just $ addUTCTime seconds now
  answerNames cNode [("erinsbooks", live, holder, holder, [("shop", holder)]), ("frankfarm", live, other, payer, []), ("gracename", genesisTime + 100, holder, holder, []), ("endedname", 0, holder, holder, []), ("carolshop", live, other, other, [])]
  addLog cNode FakeLog {flAddress = fakeBaseRegistrar, flTopics = [unHex32 transferTopic, addressWord other, addressWord holder, keccak256 "erinsbooks"], flData = "", flBlock = 9, flTx = txHash 5, flIndex = 0}
  payerChecksPass pc
  sanctionReports c
    `shouldReturn` [erinsbooks "OFAC SDN", "sanctions: frankfarm.simplex, registered until 2027-01-01T00:00:00Z, is held by a listed address: " <> addressText payer <> " (its records): SECO"]
  newVersion 60
  payerChecksPass pc
  length <$> sanctionReports c `shouldReturn` 2
  listAddress sList holder "OFAC SDN; UK"
  newVersion 120
  payerChecksPass pc
  drop 2 <$> sanctionReports c `shouldReturn` [erinsbooks "OFAC SDN; UK"]
  delistAddress sList holder
  newVersion 180
  payerChecksPass pc
  length <$> sanctionReports c `shouldReturn` 3
  listAddress sList holder "OFAC SDN; UK"
  newVersion 240
  payerChecksPass pc
  drop 3 <$> sanctionReports c `shouldReturn` [erinsbooks "OFAC SDN; UK"]

testEarlierController :: TVar ChaChaDRG -> IO ()
testEarlierController g = withServiceStore $ \st -> withFakeEthNode $ \node -> do
  answerNames node []
  answerCall node earlierController (selector "namePolicy()") $ Returns $ B.replicate 32 0
  answerCall node earlierController (selector "MIN_DISPUTE_DAYS()") $ Reverts ""
  registered node earlierController 3 (txHash 6) "frankfarm" payer payer (10 ^ (16 :: Int))
  registered node earlierController 1 (txHash 7) "olderfarm" payer payer (10 ^ (16 :: Int))
  client <- fakeChainClient g node
  ct <- newContracts st TLDSimplex minPriceCentsPerYear client
  sanctions <- listing []
  pc <- newPayerChecks ct st TLDSimplex (\_ -> pure ()) sanctions
  setBlock node 20 (genesisTime + 240)
  payerChecksPass pc
  withTransaction st ethPayments `shouldReturn` []
  ct' <- newContracts st TLDSimplex minPriceCentsPerYear client {ccConfig = (ccConfig client) {cEarlierControllers = [(earlierController, 2)]}}
  pc' <- newPayerChecks ct' st TLDSimplex (\_ -> pure ()) sanctions
  payerChecksPass pc'
  map (\(p, _) -> (epController p, epLabel p, epDisputeUntil p)) <$> withTransaction st ethPayments `shouldReturn` [(earlierController, "frankfarm", Nothing)]

testReadFailure :: TVar ChaChaDRG -> IO ()
testReadFailure g = withChecks g [] (\node -> registered node fakeController 5 (txHash 9) "henryshop" owner payer (10 ^ (16 :: Int))) $ \c@Checks {cStore, cChecks, cNode} -> do
  setFault cNode "eth_getLogs" (RpcError (-32005) "query limit exceeded" Nothing)
  payerChecksPass cChecks
  [failure] <- reportsWith "names: " c
  failure `shouldSatisfy` T.isPrefixOf ("names: the payer checks could not read the payments to controller " <> addressText fakeController <> " in blocks 0-4: ")
  payerChecksPass cChecks
  length <$> reportsWith "names: " c `shouldReturn` 1
  clearFault cNode "eth_getLogs"
  payerChecksPass cChecks
  map (epLabel . fst) <$> withTransaction cStore ethPayments `shouldReturn` ["henryshop"]
  length <$> reportsWith "names: " c `shouldReturn` 1

testDailyCheck :: TVar ChaChaDRG -> IO ()
testDailyCheck g = withChecks g [] (\node -> registered node fakeController 5 (txHash 10) "irisbooks" owner payer (10 ^ (16 :: Int))) $ \c@Checks {cChecks = pc@PayerChecks {pcSanctions = Sanctions {sList, sFileTime}, pcCheckedAt}} -> do
  payerChecksPass pc
  sanctionReports c `shouldReturn` []
  listAddress sList payer "OFAC SDN"
  payerChecksPass pc
  sanctionReports c `shouldReturn` []
  atomically $ modifyTVar' pcCheckedAt $ fmap $ \(checkedAt, version) -> (addUTCTime (-86401) checkedAt, version)
  payerChecksPass pc
  length <$> sanctionReports c `shouldReturn` 1
  now <- getCurrentTime
  delistAddress sList payer
  atomically $ writeTVar sFileTime $ Just $ addUTCTime 60 now
  payerChecksPass pc
  length <$> sanctionReports c `shouldReturn` 1
  listAddress sList payer "OFAC SDN"
  atomically $ writeTVar sFileTime $ Just $ addUTCTime 120 now
  payerChecksPass pc
  length <$> sanctionReports c `shouldReturn` 2
  atomically $ writeTVar sFileTime $ Just $ addUTCTime 180 now
  payerChecksPass pc
  length <$> sanctionReports c `shouldReturn` 2
  listAddress sList payer "OFAC SDN; UK"
  atomically $ writeTVar sFileTime $ Just $ addUTCTime 240 now
  payerChecksPass pc
  drop 2 <$> sanctionReports c `shouldReturn` ["sanctions: irisbooks.simplex was paid from a listed address in transaction " <> hex (txHash 10) <> " on 2026-01-01T00:00:00Z, a registration of 0.01 ETH; it could be ended until 2026-01-15T00:00:00Z: " <> addressText payer <> ": OFAC SDN; UK"]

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
