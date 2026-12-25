{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

module StoreService.Names.EthPayments
  ( runPaymentScreening,
    screenPayments,
  )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (readTVarIO)
import Control.Logger.Simple (logError, logWarn)
import Control.Monad (forM_, forever)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.Word (Word64)
import Simplex.Messaging.Crypto (keccak256)
import Simplex.Messaging.Encoding.String (buildBytes, strEncode)
import Simplex.Messaging.Eth.Address (Address, unAddress)
import Simplex.Messaging.SimplexName (SimplexTLD)
import Simplex.Messaging.SystemTime (roundedToUTCTime)
import Simplex.Messaging.Util (catchOwn', safeDecodeUtf8, tshow, ($>>=))
import StoreService.Names.Abi (AbiError (..), abiWordSize, decodeAddress, decodeString, uintAt)
import StoreService.Names.Chain (Block (..), ChainClient (..), ChainConfig (..), ChainError (..), Hex32 (..), Log (..), TxHash, blockAt, confirmedNumber, getLogs, latestBlock, transactionSender)
import StoreService.Names.Registration (tldLabel)
import StoreService.Sanctions (ListedAddress (..), ListedHash (..), Sanctions (..), SanctionsList (..), Screening (..), screenHashes)
import System.Directory (doesFileExist, renameFile)
import Text.Read (readMaybe)

runPaymentScreening :: ChainClient -> SimplexTLD -> Sanctions -> (Text -> IO ()) -> (Word64, FilePath) -> IO ()
runPaymentScreening c tld s report payments = forever $ do
  screenPayments c tld s report payments `catchOwn'` \e -> logError ("names: the screening of the controller's payments failed; the next pass will run: " <> tshow e)
  threadDelay passInterval

passInterval :: Int
passInterval = 600 * 1000000

rangeBlocks :: Word64
rangeBlocks = 100

screenPayments :: ChainClient -> SimplexTLD -> Sanctions -> (Text -> IO ()) -> (Word64, FilePath) -> IO ()
screenPayments c@ChainClient {ccConfig = ChainConfig {cController}} tld s@Sanctions {sList} report (fromBlock, file) = do
  SanctionsList {slSources} <- readTVarIO sList
  if null slSources
    then logWarn "names: the controller's payments are not read, as no sanctions list is read"
    else do
      start <- maybe fromBlock (+ 1) <$> screenedBlock
      runExceptT (screenFrom start) >>= either (\e -> logError $ "names: the controller's payments could not be read, they are read again at the next pass: " <> tshow e) pure
  where
    screenedBlock =
      doesFileExist file >>= \case
        False -> pure Nothing
        True -> TIO.readFile file >>= maybe (fail $ file <> " holds no block number") (pure . Just) . readMaybe . T.unpack
    screenFrom start = do
      confirmed <- confirmedNumber c . blockNumber <$> ExceptT (latestBlock c)
      forM_ [(a, min confirmed (a + rangeBlocks - 1)) | a <- [start, start + rangeBlocks .. confirmed]] $ \(a, b) -> do
        logs <- ExceptT $ getLogs c cController [registeredTopic, renewedTopic] a b
        hits <- catMaybes <$> mapM hitOf logs
        liftIO $ do
          mapM_ (\hit -> logError hit >> report hit) hits
          TIO.writeFile (file <> ".new") (tshow b)
          renameFile (file <> ".new") file
    hitOf l@Log {logTx, logBlock} =
      liftEither (first (malformed logTx) $ paidLog l) $>>= \(label, payers) -> do
        sender <- ExceptT $ transactionSender c logTx
        liftIO (screenHashes (Just s) [LHEvm $ unAddress a | a <- sender : payers]) >>= \case
          (_, Screened _) -> pure Nothing
          (_, Listed listed) -> do
            Block {blockTimestamp} <- ExceptT $ blockAt c logBlock
            pure $ Just $
              "names: " <> label <> "." <> tldLabel tld <> " was paid from a listed address in transaction " <> txText logTx <> " on " <> T.pack (iso8601Show $ roundedToUTCTime blockTimestamp)
                <> ": " <> T.intercalate "; " (nubOrd [laAddress <> ": " <> laEntries | ListedAddress {laAddress, laEntries} <- listed])
    malformed tx e = ChainUnavailable $ "eth_getLogs: the log of transaction " <> txText tx <> " is malformed: " <> tshow e

paidLog :: Log -> Either AbiError (Maybe (Text, [Address]))
paidLog Log {logTopics, logData} = case logTopics of
  t : _ : owner : _ | t == registeredTopic -> do
    cost <- (+) <$> costAt 1 <*> costAt 2
    payer <- decodeAddress $ unHex32 owner
    paid cost [payer]
  t : _ | t == renewedTopic -> costAt 1 >>= (`paid` [])
  _ -> Left AEShort
  where
    costAt i = uintAt (i * abiWordSize) logData
    paid cost payers
      | cost > 0 = Just . (,payers) <$> decodeString logData
      | otherwise = Right Nothing

txText :: TxHash -> Text
txText = safeDecodeUtf8 . buildBytes . strEncode

registeredTopic, renewedTopic :: Hex32
registeredTopic = Hex32 $ keccak256 "NameRegistered(string,bytes32,address,uint256,uint256,uint256,bytes32)"
renewedTopic = Hex32 $ keccak256 "NameRenewed(string,bytes32,uint256,uint256,bytes32)"
