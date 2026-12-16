{-# LANGUAGE OverloadedStrings #-}

module Bots.StoreService.NamesControllerPaymentsTests (namesControllerPaymentsTests) where

import Bots.StoreService.FakeEthNode
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO)
import Crypto.Random (ChaChaDRG)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import qualified Data.Text.IO as TIO
import Data.Word (Word64)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Eth.Address (Address, unAddress)
import Simplex.Messaging.SimplexName (SimplexTLD (..))
import StoreService.Names.Abi (AbiValue (..), abiBytes, abiTuple, addressWord, hex, uint256)
import StoreService.Names.ControllerPayments (screenPayments)
import StoreService.Names.View (addressText)
import StoreService.Sanctions (newSanctions, sanctionsPass)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import Test.Hspec
import UnliftIO.Temporary (withTempDirectory)

namesControllerPaymentsTests :: Spec
namesControllerPaymentsTests = describe "StoreService names: controller payments" $ do
  g <- runIO C.newRandom
  it "tells a registration paid by its base cost or premium from a listed sender or owner, and a paid renewal from a listed sender, in every range" $ testListedPayers g
  it "tells nothing of a sponsored registration or renewal" $ testSponsored g
  it "reads from the start block to the confirmation depth, and after a restart from the block after the one in its file, so a payment is told once" $ testRestart g
  it "reads the blocks of a failed read again at the next pass" $ testFailedRead g
  it "reads no block while no sanctions list is read" $ testNoList g

testListedPayers :: TVar ChaChaDRG -> IO ()
testListedPayers g = withPayments g $ \node pass reports listPayers -> do
  listPayers
  registered node 5 1 "alicebakery" other payer
  registered node 6 2 "bobbakery" owner other
  addLog node $ registration 7 3 "carolbakery" other payer 0 (10 ^ (16 :: Int))
  registered node 8 4 "davebakery" other other
  renewed node 150 5 "erinbakery" payer 1
  setBlock node 200 genesisTime
  pass
  reports `shouldReturn` [told "alicebakery" 1 payer "ofac:1", told "bobbakery" 2 owner "ofac:2", told "carolbakery" 3 payer "ofac:1", told "erinbakery" 5 payer "ofac:1"]

testSponsored :: TVar ChaChaDRG -> IO ()
testSponsored g = withPayments g $ \node pass reports listPayers -> do
  listPayers
  addLog node $ registration 5 1 "alicebakery" owner payer 0 0
  renewed node 6 2 "alicebakery" payer 0
  registered node 7 3 "bobbakery" other payer
  setBlock node 20 genesisTime
  pass
  reports `shouldReturn` [told "bobbakery" 3 payer "ofac:1"]

testRestart :: TVar ChaChaDRG -> IO ()
testRestart g = withPayments g $ \node pass reports listPayers -> do
  listPayers
  registered node 3 1 "alicebakery" other payer
  registered node 5 2 "bobbakery" other payer
  setBlock node 20 genesisTime
  pass
  pass
  registered node 25 3 "carolbakery" other payer
  registered node 40 4 "davebakery" other payer
  setBlock node 40 genesisTime
  pass
  reports `shouldReturn` [told "bobbakery" 2 payer "ofac:1", told "carolbakery" 3 payer "ofac:1"]
  setBlock node 42 genesisTime
  pass
  reports `shouldReturn` [told "bobbakery" 2 payer "ofac:1", told "carolbakery" 3 payer "ofac:1", told "davebakery" 4 payer "ofac:1"]

testFailedRead :: TVar ChaChaDRG -> IO ()
testFailedRead g = withPayments g $ \node pass reports listPayers -> do
  listPayers
  registered node 5 1 "alicebakery" other payer
  registered node 6 2 "bobbakery" other payer
  setBlock node 20 genesisTime
  setFault node "eth_getTransactionByHash" HttpFailure
  pass
  reports `shouldReturn` []
  clearFault node "eth_getTransactionByHash"
  pass
  reports `shouldReturn` [told "alicebakery" 1 payer "ofac:1", told "bobbakery" 2 payer "ofac:1"]

testNoList :: TVar ChaChaDRG -> IO ()
testNoList g = withPayments g $ \node pass reports listPayers -> do
  registered node 5 1 "alicebakery" other payer
  setBlock node 20 genesisTime
  pass
  reports `shouldReturn` []
  listPayers
  pass
  reports `shouldReturn` [told "alicebakery" 1 payer "ofac:1"]

withPayments :: TVar ChaChaDRG -> (FakeEthNode -> IO () -> IO [Text] -> IO () -> IO ()) -> IO ()
withPayments g test = withFakeEthNode $ \node -> do
  createDirectoryIfMissing True "tests/tmp"
  withTempDirectory "tests/tmp" "controller-payments" $ \dir -> do
    let list = dir </> "sanctioned-addresses.txt"
    Just s <- newSanctions (Just list)
    c <- fakeChainClient g node
    reports <- newTVarIO []
    let pass = screenPayments c TLDSimplex s (\r -> atomically $ modifyTVar' reports (<> [r])) (4, dir </> "payments-block")
        listPayers = do
          TIO.writeFile list $ T.unlines ["# ofac 2026-12-06T10:00:00Z 2", listed payer "ofac:1", listed owner "ofac:2"]
          sanctionsPass s (\_ -> pure ())
    test node pass (readTVarIO reports) listPayers
  where
    listed a entries = "evm:" <> T.drop 2 (hex $ unAddress a) <> "\t" <> addressText a <> "\t" <> entries

registered :: FakeEthNode -> Word64 -> Int -> Text -> Address -> Address -> IO ()
registered node block n label owner' sender = addLog node $ registration block n label owner' sender (10 ^ (16 :: Int)) 0

registration :: Word64 -> Int -> Text -> Address -> Address -> Integer -> Integer -> FakeLog
registration block n label owner' sender baseCost premium =
  FakeLog
    { flBlock = block,
      flTopics = [C.keccak256 "NameRegistered(string,bytes32,address,uint256,uint256,uint256,bytes32)", C.keccak256 (encodeUtf8 label), addressWord owner'],
      flData = abiTuple [Dynamic (abiBytes $ encodeUtf8 label), Static (uint256 baseCost), Static (uint256 premium), Static (uint256 (0 :: Int)), Static (B.replicate 32 0)],
      flTx = txHash n,
      flSender = sender
    }

renewed :: FakeEthNode -> Word64 -> Int -> Text -> Address -> Integer -> IO ()
renewed node block n label sender cost =
  addLog
    node
    FakeLog
      { flBlock = block,
        flTopics = [C.keccak256 "NameRenewed(string,bytes32,uint256,uint256,bytes32)", C.keccak256 (encodeUtf8 label)],
        flData = abiTuple [Dynamic (abiBytes $ encodeUtf8 label), Static (uint256 cost), Static (uint256 (0 :: Int)), Static (B.replicate 32 0)],
        flTx = txHash n,
        flSender = sender
      }

told :: Text -> Int -> Address -> Text -> Text
told label n a entries = "names: " <> label <> ".simplex was paid from a listed address in transaction " <> hex (txHash n) <> " on 2026-01-01T00:00:00Z: " <> addressText a <> ": " <> entries

txHash :: Int -> ByteString
txHash = C.keccak256 . encodeUtf8 . T.pack . show

payer, owner, other :: Address
payer = address "0x1111111111111111111111111111111111111111"
owner = address "0x2222222222222222222222222222222222222222"
other = address "0x3333333333333333333333333333333333333333"
