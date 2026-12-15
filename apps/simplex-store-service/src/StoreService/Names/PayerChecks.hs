{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module StoreService.Names.PayerChecks
  ( PayerChecks (..),
    newPayerChecks,
    runPayerChecks,
    payerChecksPass,
    blockRanges,
    ethText,
    registeredTopic,
    renewedTopic,
    transferTopic,
    acceptanceTopics,
  )
where

import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar, readTVarIO, writeTVar)
import Control.Logger.Simple (logError)
import Control.Monad (forM, forM_, forever, when)
import Control.Monad.Except (ExceptT (..), catchError, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Either (isRight)
import Data.Foldable (foldrM)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.Word (Word64)
import Simplex.Messaging.Agent.Store.Common (DBStore, withTransaction)
import Simplex.Messaging.Crypto (keccak256)
import Simplex.Messaging.Encoding.String (StrEncoding (..))
import Simplex.Messaging.Eth.Address (Address, unAddress)
import Simplex.Messaging.SimplexName (LabelHash (..), SimplexTLD)
import Simplex.Messaging.SystemTime (roundedToUTCTime)
import Simplex.Messaging.Util (catchOwn', tshow)
import StoreService.Names.Abi (AbiError, decodeAddress, stringAt, uintAt)
import StoreService.Names.Census (Holding (..), holdings)
import StoreService.Names.Chain (Block (..), BlockTag (..), ChainClient (..), ChainConfig (..), ChainError, Hex32 (..), Log (..), TxHash (..), blockAt, confirmedNumber, getLogs, latestBlock, transactionSender)
import StoreService.Names.Contracts (Contracts (..), disputeUntil, namePolicy)
import StoreService.Names.Store (EthPayment (..), EthPaymentKind (..), ethPayments, logCursor, storeEthPayments)
import StoreService.Sanctions (ListedAddress (..), ListedHash (..), Sanctions (..), Screening (..), screenHashes)
import StoreService.Store.Invoices (claimReport)

data PayerChecks = PayerChecks
  { pcContracts :: Contracts,
    pcStore :: DBStore,
    pcTLD :: SimplexTLD,
    pcReport :: Text -> IO (),
    pcSanctions :: Sanctions,
    pcCheckedAt :: TVar (Maybe (UTCTime, Maybe UTCTime)),
    pcAlerted :: TVar (Set Text)
  }

newPayerChecks :: Contracts -> DBStore -> SimplexTLD -> (Text -> IO ()) -> Sanctions -> IO PayerChecks
newPayerChecks pcContracts pcStore pcTLD pcReport pcSanctions = do
  pcCheckedAt <- newTVarIO Nothing
  pcAlerted <- newTVarIO S.empty
  pure PayerChecks {pcContracts, pcStore, pcTLD, pcReport, pcSanctions, pcCheckedAt, pcAlerted}

runPayerChecks :: PayerChecks -> IO ()
runPayerChecks pc = forever $ do
  payerChecksPass pc `catchOwn'` \e -> logError ("names: the payer checks failed; the next pass will run: " <> tshow e)
  threadDelay checksInterval

checksInterval :: Int
checksInterval = 300 * 1000000

fullCheckInterval :: NominalDiffTime
fullCheckInterval = 86400

payerChecksPass :: PayerChecks -> IO ()
payerChecksPass pc@PayerChecks {pcSanctions = Sanctions {sFileTime}, pcCheckedAt, pcAlerted, pcReport} = do
  read' <- runExceptT $ readPayments pc
  now <- getCurrentTime
  version <- readTVarIO sFileTime
  due <- maybe True (\(at, seen) -> seen /= version || diffUTCTime now at >= fullCheckInterval) <$> readTVarIO pcCheckedAt
  full <- if due then runExceptT (checkAll pc) else pure (Right ())
  when (due && isRight full) $ atomically $ writeTVar pcCheckedAt (Just (now, version))
  let failures = [msg | Left msg <- [read', full]]
  new <- atomically $ do
    seen <- readTVar pcAlerted
    writeTVar pcAlerted $ S.fromList failures
    pure $ filter (`S.notMember` seen) failures
  forM_ new $ \msg -> logError msg >> pcReport msg

readPayments :: PayerChecks -> ExceptT Text IO ()
readPayments pc@PayerChecks {pcContracts = ct} = do
  Block {blockNumber} <- chain "the latest block" $ latestBlock c
  policy <- chain "the name policy" $ namePolicy ct
  let to = confirmedNumber c blockNumber
      sources = (cController, [cController, policy], cPaymentsFrom) : [(a, [a], from) | (a, from) <- cEarlierControllers]
  forM_ sources $ \(source, contracts, from) -> readSource pc source contracts from to
  where
    c@ChainClient {ccConfig = ChainConfig {cController, cPaymentsFrom, cEarlierControllers}} = ctChain ct

readSource :: PayerChecks -> Address -> [Address] -> Word64 -> Word64 -> ExceptT Text IO ()
readSource pc@PayerChecks {pcStore, pcContracts = ct} source contracts from to = do
  cursor <- liftIO $ withTransaction pcStore (`logCursor` source)
  forM_ (blockRanges cLogBlocks (maybe from (+ 1) cursor) to) $ \(a, b) -> do
    logs <- chain "the payment logs" $ logsIn c contracts [Just paymentTopics] a b
    payments <- paymentsOf c source logs
    liftIO $ withTransaction pcStore $ \db -> storeEthPayments db source b payments
    liftIO $ mapM_ (screenPayment pc) payments
  where
    c@ChainClient {ccConfig = ChainConfig {cLogBlocks}} = ctChain ct

blockRanges :: Word64 -> Word64 -> Word64 -> [(Word64, Word64)]
blockRanges size start to
  | start > to = []
  | otherwise = [(a, min to (a + size - 1)) | a <- [start, start + size .. to]]

logsIn :: ChainClient -> [Address] -> [Maybe [Hex32]] -> Word64 -> Word64 -> IO (Either ChainError [Log])
logsIn c contracts topics from to = runExceptT $ go from to
  where
    go a b =
      ExceptT (getLogs c contracts topics a b) `catchError` \e ->
        if b > a
          then let m = a + (b - a) `div` 2 in (<>) <$> go a m <*> go (m + 1) b
          else throwError e

paymentsOf :: ChainClient -> Address -> [Log] -> ExceptT Text IO [EthPayment]
paymentsOf c controller logs =
  fmap concat $ forM [l | l@Log {logAddress, logTopics = t : _} <- logs, logAddress == controller, t `elem` [registeredTopic, renewedTopic]] $ \l ->
    either (throwError . malformed l) pure (decoded l) >>= \case
      Nothing -> pure []
      Just (kind, label, cost, owner) -> do
        sender <- chain "a payment's sender" (transactionSender c (logTx l)) >>= maybe (throwError $ "names: the node does not know transaction " <> txText (logTx l)) pure
        Block {blockTimestamp} <- chain "a payment's block" $ blockAt c (logBlock l)
        let recorded = fromMaybe sender $ owner <|> M.lookup (txBytes (logTx l)) holders
        pure [EthPayment {epKind = kind, epController = controller, epLabel = label, epRecorded = recorded, epSender = sender, epCost = cost, epTx = logTx l, epLogIndex = logIndex l, epBlock = logBlock l, epPaidAt = roundedToUTCTime blockTimestamp}]
  where
    holders = M.fromList [(txBytes logTx, holder) | Log {logTopics = t : h : _, logTx} <- logs, t `elem` acceptanceTopics, Right holder <- [decodeAddress (unHex32 h)]]
    decoded :: Log -> Either AbiError (Maybe (EthPaymentKind, Text, Integer, Maybe Address))
    decoded Log {logTopics, logData} = case logTopics of
      t : _ : o : _ | t == registeredTopic -> do
        label <- stringAt 0 logData
        cost <- (+) <$> uintAt 32 logData <*> uintAt 64 logData
        owner <- decodeAddress (unHex32 o)
        pure $ if cost > 0 then Just (EPRegistration, label, cost, Just owner) else Nothing
      t : _ | t == renewedTopic -> do
        label <- stringAt 0 logData
        cost <- uintAt 32 logData
        pure $ if cost > 0 then Just (EPRenewal, label, cost, Nothing) else Nothing
      _ -> pure Nothing
    malformed Log {logTx} e = "names: a payment log of transaction " <> txText logTx <> " is malformed: " <> tshow e

screenPayment :: PayerChecks -> EthPayment -> IO ()
screenPayment pc@PayerChecks {pcTLD, pcContracts = ct} EthPayment {epKind, epController, epLabel, epRecorded, epSender, epCost, epTx, epLogIndex, epPaidAt} =
  listedOf pc [epRecorded, epSender] >>= mapM_ (\la -> claimed pc ("eth-payment:" <> txText epTx <> ":" <> tshow epLogIndex) la $ message la)
  where
    ChainClient {ccConfig = ChainConfig {cController}} = ctChain ct
    message ListedAddress {laAddress, laEntries} = do
      ends <- if epKind == EPRegistration && epController == cController then disputeText else pure ""
      pure $
        "sanctions: " <> nameText pcTLD epLabel <> " was paid from a listed address in transaction " <> txText epTx <> " on " <> timeText epPaidAt
          <> ", a " <> kindText <> " of " <> ethText epCost <> " ETH" <> ends <> ": " <> laAddress <> ": " <> laEntries
    kindText = case epKind of
      EPRegistration -> "registration"
      EPRenewal -> "renewal"
    disputeText =
      disputeUntil ct Latest (LabelHash $ keccak256 $ encodeUtf8 epLabel) >>= \case
        Right (Just ends) -> pure $ "; it can be ended until " <> timeText (roundedToUTCTime ends)
        _ -> pure ""

checkAll :: PayerChecks -> ExceptT Text IO ()
checkAll pc@PayerChecks {pcStore, pcContracts = ct} = do
  payments <- liftIO $ withTransaction pcStore ethPayments
  liftIO $ mapM_ (screenPayment pc) payments
  held <- chain "the names' holders" $ holdings ct
  liftIO $ mapM_ (screenHolding pc) held

screenHolding :: PayerChecks -> Holding -> IO ()
screenHolding pc@PayerChecks {pcTLD} h@Holding {hLabel, hLabelHash = LabelHash lh, hHolder, hExpires} =
  listedOf pc [hHolder] >>= mapM_ (\la -> claimed pc ("holding:" <> hexText lh) la $ message la)
  where
    message ListedAddress {laAddress, laEntries} = do
      since <- holderSince pc h
      pure $
        "sanctions: " <> nameText pcTLD hLabel <> " is held by a listed address" <> maybe "" ((" since " <>) . timeText) since
          <> ", until " <> timeText (roundedToUTCTime hExpires) <> ": " <> laAddress <> ": " <> laEntries

holderSince :: PayerChecks -> Holding -> IO (Maybe UTCTime)
holderSince PayerChecks {pcContracts = ct} Holding {hLabelHash = LabelHash lh, hHolder} =
  latestBlock c >>= \case
    Left _ -> pure Nothing
    Right Block {blockNumber} -> foldrM newest Nothing $ blockRanges cLogBlocks cPaymentsFrom blockNumber
  where
    c@ChainClient {ccConfig = ChainConfig {cBaseRegistrar, cLogBlocks, cPaymentsFrom}} = ctChain ct
    newest (a, b) = \case
      Nothing ->
        logsIn c [cBaseRegistrar] [Just [transferTopic], Nothing, Just [addressTopic hHolder], Just [Hex32 lh]] a b >>= \case
          Right logs@(_ : _) -> either (const Nothing) (\Block {blockTimestamp} -> Just $ roundedToUTCTime blockTimestamp) <$> blockAt c (maximum $ map logBlock logs)
          _ -> pure Nothing
      found -> pure found

listedOf :: PayerChecks -> [Address] -> IO [ListedAddress]
listedOf PayerChecks {pcSanctions} addresses =
  screenHashes (Just pcSanctions) (foldr distinct [] [LHEvm $ unAddress a | a <- addresses]) >>= \case
    (_, Listed listed) -> pure listed
    (_, Screened _) -> pure []
  where
    distinct h hs = if h `elem` hs then hs else h : hs

claimed :: PayerChecks -> Text -> ListedAddress -> IO Text -> IO ()
claimed PayerChecks {pcStore, pcReport} subject ListedAddress {laAddress, laEntries} message = do
  now <- getCurrentTime
  new <- withTransaction pcStore $ \db -> claimReport db subject laAddress laEntries now
  when new $ message >>= \msg -> logError msg >> pcReport msg

chain :: Text -> IO (Either ChainError a) -> ExceptT Text IO a
chain what call = ExceptT $ either (Left . (("names: the payer checks could not read " <> what <> ": ") <>) . tshow) Right <$> call

nameText :: SimplexTLD -> Text -> Text
nameText tld label = label <> decodeLatin1 (strEncode tld)

timeText :: UTCTime -> Text
timeText = T.pack . iso8601Show

txText :: TxHash -> Text
txText = decodeLatin1 . strEncode

txBytes :: TxHash -> ByteString
txBytes (TxHash (Hex32 h)) = h

hexText :: ByteString -> Text
hexText = decodeLatin1 . strEncode . Hex32

ethText :: Integer -> Text
ethText wei = tshow whole <> fraction
  where
    (whole, rest) = wei `divMod` (10 ^ (18 :: Int))
    digits = T.dropWhileEnd (== '0') $ T.justifyRight 18 '0' $ tshow rest
    fraction = if T.null digits then "" else "." <> digits

addressTopic :: Address -> Hex32
addressTopic a = Hex32 $ B.replicate 12 0 <> unAddress a

topic :: ByteString -> Hex32
topic = Hex32 . keccak256

registeredTopic, renewedTopic, transferTopic :: Hex32
registeredTopic = topic "NameRegistered(string,bytes32,address,uint256,uint256,uint256,bytes32)"
renewedTopic = topic "NameRenewed(string,bytes32,uint256,uint256,bytes32)"
transferTopic = topic "Transfer(address,address,uint256)"

acceptanceTopics :: [Hex32]
acceptanceTopics = map topic ["GeneralTermsAccepted(string,address,bytes32)", "CommunityTermsAccepted(string,address,bytes32)"]

paymentTopics :: [Hex32]
paymentTopics = registeredTopic : renewedTopic : acceptanceTopics
