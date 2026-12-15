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
import Control.Monad (forM, forM_, forever, unless, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Containers.ListUtils (nubOrd)
import Data.Either (isRight, lefts)
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1)
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.Word (Word64)
import Simplex.Messaging.Agent.Store.Common (DBStore, withTransaction)
import Simplex.Messaging.Crypto (keccak256)
import Simplex.Messaging.Encoding.String (StrEncoding (..))
import Simplex.Messaging.Eth.Address (Address, unAddress)
import Simplex.Messaging.SimplexName (LabelHash (..), SimplexTLD)
import Simplex.Messaging.SystemTime (roundedToUTCTime)
import Simplex.Messaging.Util (catchOwn', tshow)
import StoreService.Names.Abi (AbiError, decodeAddress, decodeUint256, stringAt, uintAt)
import StoreService.Names.Census (Holding (..), holdings)
import StoreService.Names.Chain (Block (..), BlockTag (..), ChainClient (..), ChainConfig (..), ChainError (..), Hex32 (..), Log (..), TxHash (..), blockAt, finalizedBlock, getLogs, transactionSender)
import StoreService.Names.Contracts (Contracts (..), callAt, isZeroAddress)
import StoreService.Names.Store (EthPayment (..), EthPaymentKind (..), ethPayments, holderAlerts, logCursor, setHolderAlerts, setPaymentAlerted, storeEthPayments)
import StoreService.Names.View (addressText)
import StoreService.Sanctions (ListedHash (..), Sanctions (..), Screening (..), listedByAddress, listedText, screenHashes)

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
payerChecksPass pc@PayerChecks {pcSanctions = Sanctions {sFileTime}, pcCheckedAt, pcAlerted} = do
  now <- getCurrentTime
  unread <- readPayments pc now
  version <- readTVarIO sFileTime
  due <- maybe True (\(at, seen) -> seen /= version || diffUTCTime now at >= fullCheckInterval) <$> readTVarIO pcCheckedAt
  full <- if due then runExceptT (checkAll pc now) else pure (Right ())
  when (due && isRight full) $ atomically $ writeTVar pcCheckedAt (Just (now, version))
  let failures = unread <> lefts [full]
  new <- atomically $ do
    seen <- readTVar pcAlerted
    writeTVar pcAlerted $ S.fromList failures
    pure $ filter (`S.notMember` seen) failures
  mapM_ (tell pc) new

readPayments :: PayerChecks -> UTCTime -> IO [Text]
readPayments pc@PayerChecks {pcContracts = ct} now =
  finalizedBlock c >>= \case
    Left e -> pure ["names: the payer checks could not read the finalized block: " <> tshow e]
    Right Block {blockNumber} -> lefts <$> mapM (\(controller, from) -> runExceptT $ readSource pc now controller from blockNumber) sources
  where
    c@ChainClient {ccConfig = ChainConfig {cController, cPaymentsFrom, cEarlierControllers}} = ctChain ct
    sources = (cController, cPaymentsFrom) : cEarlierControllers

readSource :: PayerChecks -> UTCTime -> Address -> Word64 -> Word64 -> ExceptT Text IO ()
readSource pc@PayerChecks {pcStore, pcContracts = ct} now controller from to = do
  cursor <- liftIO $ withTransaction pcStore (`logCursor` controller)
  let ranges = blockRanges cLogBlocks (maybe from (+ 1) cursor) to
  unless (null ranges) $ do
    days <- withExceptT (failure Nothing) $ chainRead $ disputeDays ct controller
    forM_ ranges $ \(a, b) -> do
      payments <- withExceptT (failure $ Just (a, b)) $ do
        policy <- chainRead $ callAt ct (AtBlock b) controller ("namePolicy()", "") decodeAddress
        logs <- chainRead $ getLogs c (controller : [policy | not (isZeroAddress policy)]) [Just paymentTopics] a b
        paymentsOf c controller days logs
      liftIO $ withTransaction pcStore $ \db -> storeEthPayments db controller b payments
      liftIO $ mapM_ (\p -> checkPayment pc now (p, Nothing)) payments
  where
    c@ChainClient {ccConfig = ChainConfig {cLogBlocks}} = ctChain ct
    failure :: Maybe (Word64, Word64) -> Text -> Text
    failure range e = "names: the payer checks could not read the payments to controller " <> addressText controller <> maybe "" (\(a, b) -> " in blocks " <> tshow a <> "-" <> tshow b) range <> ": " <> e

disputeDays :: Contracts -> Address -> IO (Either ChainError (Maybe Integer))
disputeDays ct controller =
  callAt ct Latest controller ("MIN_DISPUTE_DAYS()", "") decodeUint256 >>= \case
    Left (ChainReverted _) -> pure $ Right Nothing
    r -> pure $ Just <$> r

blockRanges :: Word64 -> Word64 -> Word64 -> [(Word64, Word64)]
blockRanges size start to
  | start > to = []
  | otherwise = [(a, min to (a + size - 1)) | a <- [start, start + size .. to]]

paymentsOf :: ChainClient -> Address -> Maybe Integer -> [Log] -> ExceptT Text IO [EthPayment]
paymentsOf c controller days logs = do
  paid <- either throwError (pure . catMaybes) $ mapM decoded [l | l@Log {logAddress, logTopics = t : _} <- logs, logAddress == controller, t `elem` [registeredTopic, renewedTopic]]
  let blocks = nubOrd [logBlock l | (l, _) <- paid]
  times <- M.fromList . zip blocks <$> mapM (fmap (\Block {blockTimestamp} -> roundedToUTCTime blockTimestamp) . chainRead . blockAt c) blocks
  forM paid $ \(l@Log {logTx, logIndex, logBlock}, (kind, label, cost, owner)) -> do
    sender <- chainRead (transactionSender c logTx) >>= maybe (throwError $ "the node does not know transaction " <> txText logTx) pure
    paidAt <- maybe (throwError $ "no time read for block " <> tshow logBlock) pure $ M.lookup logBlock times
    pure
      EthPayment
        { epKind = kind,
          epController = controller,
          epLabel = label,
          epRecorded = fromMaybe sender $ owner <|> holderOf l label,
          epSender = sender,
          epCost = cost,
          epTx = logTx,
          epLogIndex = logIndex,
          epBlock = logBlock,
          epPaidAt = paidAt,
          epDisputeUntil = case kind of
            EPRegistration -> (\d -> addUTCTime (fromInteger d * 86400) paidAt) <$> days
            EPRenewal -> Nothing
        }
  where
    acceptances = M.fromListWith (<>) [((txBytes logTx, label), [(logIndex, holder)]) | Log {logTopics = t : h : _, logData, logTx, logIndex} <- logs, t `elem` acceptanceTopics, Right holder <- [decodeAddress (unHex32 h)], Right label <- [stringAt 0 logData]]
    holderOf Log {logTx, logIndex} label = fmap snd $ listToMaybe $ sortOn (Down . fst) [a | a@(i, _) <- M.findWithDefault [] (txBytes logTx, label) acceptances, i < logIndex]
    decoded :: Log -> Either Text (Maybe (Log, (EthPaymentKind, Text, Integer, Maybe Address)))
    decoded l@Log {logTopics, logData, logTx} = first (malformed logTx) $ case logTopics of
      t : _ : o : _ | t == registeredTopic -> do
        label <- stringAt 0 logData
        cost <- (+) <$> uintAt 32 logData <*> uintAt 64 logData
        owner <- decodeAddress (unHex32 o)
        pure $ if cost > 0 then Just (l, (EPRegistration, label, cost, Just owner)) else Nothing
      t : _ | t == renewedTopic -> do
        label <- stringAt 0 logData
        cost <- uintAt 32 logData
        pure $ if cost > 0 then Just (l, (EPRenewal, label, cost, Nothing)) else Nothing
      _ -> pure Nothing
    malformed :: TxHash -> AbiError -> Text
    malformed tx e = "a payment log of transaction " <> txText tx <> " is malformed: " <> tshow e

checkPayment :: PayerChecks -> UTCTime -> (EthPayment, Maybe Text) -> IO ()
checkPayment pc@PayerChecks {pcStore, pcTLD} now (EthPayment {epKind, epLabel, epRecorded, epSender, epCost, epTx, epLogIndex, epPaidAt, epDisputeUntil}, alerted) = do
  listed <- listedOf pc [epRecorded, epSender]
  when (listed /= alerted) $ do
    withTransaction pcStore $ \db -> setPaymentAlerted db epTx epLogIndex listed
    forM_ listed $ \text ->
      tell pc $
        "sanctions: " <> nameText pcTLD epLabel <> " was paid from a listed address in transaction " <> txText epTx <> " on " <> timeText epPaidAt
          <> ", a " <> kindText <> " of " <> ethText epCost <> " ETH" <> maybe "" ends epDisputeUntil <> ": " <> text
  where
    kindText = case epKind of
      EPRegistration -> "registration"
      EPRenewal -> "renewal"
    ends day
      | day > now = "; it can be ended until " <> timeText day
      | otherwise = "; it could be ended until " <> timeText day

checkAll :: PayerChecks -> UTCTime -> ExceptT Text IO ()
checkAll pc@PayerChecks {pcStore} now = do
  payments <- liftIO $ withTransaction pcStore ethPayments
  liftIO $ mapM_ (checkPayment pc now) payments
  checkHolders pc

checkHolders :: PayerChecks -> ExceptT Text IO ()
checkHolders pc@PayerChecks {pcStore, pcContracts = ct, pcTLD} = do
  (block, held) <- withExceptT (("names: the payer checks could not read the names' holders: " <>) . tshow) $ ExceptT $ holdings ct
  alerted <- liftIO $ M.fromList <$> withTransaction pcStore holderAlerts
  listed <- liftIO $ catMaybes <$> mapM listedHolders held
  messages <- liftIO $ forM [(h, holders) | (h@Holding {hLabelHash}, holders) <- listed, M.lookup hLabelHash alerted /= Just (holdersText h holders Nothing)] $ \(h, holders) -> do
    since <- if any ((== hTokenHolder h) . fst) holders then holderSince pc block h else pure Nothing
    pure $ "sanctions: " <> nameText pcTLD (hLabel h) <> ", registered until " <> timeText (roundedToUTCTime $ hExpires h) <> ", is held by a listed address: " <> holdersText h holders since
  liftIO $ withTransaction pcStore $ \db -> setHolderAlerts db [(hLabelHash h, holdersText h holders Nothing) | (h, holders) <- listed]
  liftIO $ mapM_ (tell pc) messages
  where
    listedHolders h@Holding {hTokenHolder, hRecordsOwner, hSubnames} = do
      let addresses = foldr (\a seen -> if a `elem` seen then seen else a : seen) [] $ hTokenHolder : hRecordsOwner : map snd hSubnames
      holders <- catMaybes <$> mapM (\a -> fmap ((,) a) <$> listedEntries a) addresses
      pure $ if null holders then Nothing else Just (h, holders)
    listedEntries a =
      screenHashes (Just $ pcSanctions pc) [LHEvm $ unAddress a] >>= \case
        (_, Listed listed) -> pure $ Just listed
        (_, Screened _) -> pure Nothing
    holdersText Holding {hTokenHolder, hRecordsOwner, hSubnames} holders since =
      T.intercalate "; " [address <> " (" <> T.intercalate ", " (roles a) <> "): " <> entries | (a, listed) <- holders, (address, entries) <- listedByAddress listed]
      where
        roles a =
          ["the name" <> maybe "" ((" since " <>) . timeText) since | a == hTokenHolder]
            <> ["its records" | a == hRecordsOwner]
            <> ["its subnames " <> T.intercalate ", " subnames | let subnames = [nameText pcTLD sub | (sub, holder) <- hSubnames, holder == a], not (null subnames)]

holderSince :: PayerChecks -> Word64 -> Holding -> IO (Maybe UTCTime)
holderSince PayerChecks {pcContracts = ct} block Holding {hLabelHash = LabelHash lh, hTokenHolder} = newest $ reverse $ blockRanges cLogBlocks cPaymentsFrom block
  where
    c@ChainClient {ccConfig = ChainConfig {cBaseRegistrar, cLogBlocks, cPaymentsFrom}} = ctChain ct
    newest = \case
      [] -> pure Nothing
      (a, b) : older ->
        getLogs c [cBaseRegistrar] [Just [transferTopic], Nothing, Just [addressTopic hTokenHolder], Just [Hex32 lh]] a b >>= \case
          Right [] -> newest older
          Right logs -> either (const Nothing) (\Block {blockTimestamp} -> Just $ roundedToUTCTime blockTimestamp) <$> blockAt c (maximum $ map logBlock logs)
          Left _ -> pure Nothing

listedOf :: PayerChecks -> [Address] -> IO (Maybe Text)
listedOf PayerChecks {pcSanctions} addresses =
  screenHashes (Just pcSanctions) (nubOrd [LHEvm $ unAddress a | a <- addresses]) >>= \case
    (_, Listed listed) -> pure $ Just $ listedText listed
    (_, Screened _) -> pure Nothing

tell :: PayerChecks -> Text -> IO ()
tell PayerChecks {pcReport} msg = logError msg >> pcReport msg

chainRead :: IO (Either ChainError a) -> ExceptT Text IO a
chainRead = withExceptT tshow . ExceptT

nameText :: SimplexTLD -> Text -> Text
nameText tld label = label <> decodeLatin1 (strEncode tld)

timeText :: UTCTime -> Text
timeText = T.pack . iso8601Show

txText :: TxHash -> Text
txText = decodeLatin1 . strEncode

txBytes :: TxHash -> ByteString
txBytes (TxHash (Hex32 h)) = h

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
