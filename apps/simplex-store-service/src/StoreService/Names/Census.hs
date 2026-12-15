{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module StoreService.Names.Census
  ( RegisteredNames (..),
    NameEntry (..),
    RecordsSet (..),
    Holding (..),
    recordsLabel,
    registeredNames,
    holdings,
  )
where

import Control.Concurrent.Async (mapConcurrently)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Data.ByteString (ByteString)
import qualified Data.List.NonEmpty as L
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import Simplex.Messaging.Eth.Address (Address)
import Simplex.Messaging.SimplexName (LabelHash (..))
import Simplex.Messaging.SystemTime (RoundedSystemTime (..), SystemSeconds)
import Simplex.Messaging.Util (toChunks)
import StoreService.Names.Abi (AbiError, decodeAddress, decodeBytes32, decodeLabels, decodeString, decodeUint256, uint256)
import StoreService.Names.Chain (Block (..), BlockTag (..), ChainClient (..), ChainConfig (..), ChainError, latestBlock)
import StoreService.Names.Contracts (Contracts (ctChain), callAt, isZeroAddress, textRecordAt)
import StoreService.Names.Registration (LinkKind (..), childNode, recordKey)

data RecordsSet = RNone | RContact | RChannel | RBoth | ROtherResolver
  deriving (Eq, Ord, Show, Enum, Bounded)

recordsLabel :: RecordsSet -> Text
recordsLabel r = case r of
  RNone -> "none"
  RContact -> "contact"
  RChannel -> "channel"
  RBoth -> "both"
  ROtherResolver -> "other_resolver"

-- | Level 2 is a name such as alice.simplex, 3 its subname; the length is in characters.
data NameEntry = NameEntry {enLevel :: Int, enLength :: Int, enRecords :: RecordsSet}
  deriving (Eq, Show)

data RegisteredNames = RegisteredNames {rgBlock :: Word64, rgNames :: [NameEntry]}
  deriving (Eq, Show)

data Holding = Holding
  { hLabel :: Text,
    hLabelHash :: LabelHash,
    hExpires :: SystemSeconds,
    hTokenHolder :: Address,
    hRecordsOwner :: Address,
    hSubnames :: [(Text, Address)]
  }
  deriving (Eq, Show)

data ReadsAt = ReadsAt
  { raContracts :: Contracts,
    raAt :: BlockTag,
    raRegistry :: Address,
    raSubnames :: Address,
    raResolver :: Address
  }

type Node = (ByteString, Text)

readsAtOnce :: Int
readsAtOnce = 16

childrenPage :: Integer
childrenPage = 100

-- | Every live name and subname at the latest block: names while nameExpires is after the block's time, subnames while
-- the subname registrar names an owner. A name whose resolver is not the configured one is counted without its records.
registeredNames :: Contracts -> IO (Either ChainError RegisteredNames)
registeredNames ct = runExceptT $ do
  (block, env, live) <- liveAtLatest ct
  RegisteredNames block <$> levels env 2 [node | (_, _, node) <- live]

holdings :: Contracts -> IO (Either ChainError (Word64, [Holding]))
holdings ct = runExceptT $ do
  (block, env@ReadsAt {raRegistry}, live) <- liveAtLatest ct
  tokenHolders <- readAll [readAt env (registrarOf ct) "ownerOf(uint256)" (uint256 i) decodeAddress | (i, _, _) <- live]
  recordsOwners <- readAll [readAt env raRegistry "owner(bytes32)" node decodeAddress | (_, _, (node, _)) <- live]
  subnames <- subnameHolders env [(node, (i, label)) | (i, _, (node, label)) <- live]
  let held = M.fromListWith (flip (<>)) [(i, [s]) | (i, s) <- subnames]
  pure
    ( block,
      [ Holding {hLabel = label, hLabelHash = LabelHash $ uint256 i, hExpires = RoundedSystemTime $ fromInteger expiry, hTokenHolder, hRecordsOwner, hSubnames = M.findWithDefault [] i held}
        | ((i, expiry, (_, label)), hTokenHolder, hRecordsOwner) <- zip3 live tokenHolders recordsOwners
      ]
    )

liveAtLatest :: Contracts -> ExceptT ChainError IO (Word64, ReadsAt, [(Integer, Integer, Node)])
liveAtLatest ct = do
  Block {blockNumber, blockTimestamp} <- ExceptT $ latestBlock c
  let at = AtBlock blockNumber
  registry <- ExceptT $ callAt ct at cBaseRegistrar ("ens()", "") decodeAddress
  subnames <- ExceptT $ callAt ct at cBaseRegistrar ("subnameHook()", "") decodeAddress
  base <- ExceptT $ callAt ct at cBaseRegistrar ("baseNode()", "") decodeBytes32
  live <- liveNames ct at blockTimestamp
  let env = ReadsAt {raContracts = ct, raAt = at, raRegistry = registry, raSubnames = subnames, raResolver = cResolver}
  pure (blockNumber, env, [(i, expiry, (childNode base (LabelHash $ uint256 i), label)) | (i, expiry, label) <- live])
  where
    c@ChainClient {ccConfig = ChainConfig {cBaseRegistrar, cResolver}} = ctChain ct

subnameHolders :: ReadsAt -> [(ByteString, (Integer, Text))] -> ExceptT ChainError IO [(Integer, (Text, Address))]
subnameHolders env parents
  | null parents = pure []
  | otherwise = do
      children <- childrenOf env [(node, name) | (node, (_, name)) <- parents]
      let named = M.fromList parents
          found = [((child, (i, label <> "." <> name)), holder) | (parent, (child, label), holder) <- children, Just (i, name) <- [M.lookup parent named]]
      ([(i, (name, holder)) | ((_, (i, name)), holder) <- found] <>) <$> subnameHolders env (map fst found)

liveNames :: Contracts -> BlockTag -> SystemSeconds -> ExceptT ChainError IO [(Integer, Integer, Text)]
liveNames ct at time = do
  total <- ExceptT $ callAt ct at registrar ("totalSupply()", "") decodeUint256
  ids <- readAll [read' "tokenByIndex(uint256)" i decodeUint256 | i <- [0 .. total - 1]]
  expiries <- readAll [read' "nameExpires(uint256)" i decodeUint256 | i <- ids]
  let live = [(i, expiry) | (i, expiry) <- zip ids expiries, expiry > toInteger (roundedSeconds time)]
  labels <- readAll [read' "labelOf(uint256)" i decodeString | (i, _) <- live]
  pure [(i, expiry, label) | ((i, expiry), label) <- zip live labels]
  where
    registrar = registrarOf ct
    read' :: ByteString -> Integer -> (ByteString -> Either AbiError a) -> IO (Either ChainError a)
    read' signature i = callAt ct at registrar (signature, uint256 i)

registrarOf :: Contracts -> Address
registrarOf ct = let ChainClient {ccConfig = ChainConfig {cBaseRegistrar}} = ctChain ct in cBaseRegistrar

levels :: ReadsAt -> Int -> [Node] -> ExceptT ChainError IO [NameEntry]
levels env level nodes
  | null nodes = pure []
  | otherwise = do
      records <- recordsOf env nodes
      children <- map (\(_, child, _) -> child) <$> childrenOf env nodes
      (zipWith (\(_, label) r -> NameEntry level (T.length label) r) nodes records <>) <$> levels env (level + 1) children

recordsOf :: ReadsAt -> [Node] -> ExceptT ChainError IO [RecordsSet]
recordsOf env@ReadsAt {raContracts = ct, raAt, raRegistry, raResolver} nodes = do
  resolvers <- readAll [readAt env raRegistry "resolver(bytes32)" node decodeAddress | (node, _) <- nodes]
  readAll [if r == raResolver then textsOf node else pure (Right ROtherResolver) | ((node, _), r) <- zip nodes resolvers]
  where
    textsOf node = do
      contact <- textRecordAt ct raAt node $ recordKey LKContact
      channel <- textRecordAt ct raAt node $ recordKey LKChannel
      pure $ recordsOfTexts <$> contact <*> channel

recordsOfTexts :: Text -> Text -> RecordsSet
recordsOfTexts contact channel = case (T.null contact, T.null channel) of
  (True, True) -> RNone
  (False, True) -> RContact
  (True, False) -> RChannel
  (False, False) -> RBoth

-- | A subname the subname registrar no longer names an owner of, as of a lapsed name or a previous owner, is left out.
childrenOf :: ReadsAt -> [Node] -> ExceptT ChainError IO [(ByteString, Node, Address)]
childrenOf env@ReadsAt {raSubnames} parents = do
  counts <- readAll [readAt env raSubnames "childrenLength(bytes32)" node decodeUint256 | (node, _) <- parents]
  let pages = [(node, start) | ((node, _), count) <- zip parents counts, start <- [0, childrenPage .. count - 1]]
  listed <- readAll [readAt env raSubnames "getChildren(bytes32,uint256,uint256)" (node <> uint256 start <> uint256 childrenPage) decodeLabels | (node, start) <- pages]
  let found = [(node, (childNode node (LabelHash labelHash), label)) | ((node, _), children) <- zip pages listed, (labelHash, label) <- children]
  owners <- readAll [readAt env raSubnames "ownerOf(uint256)" child decodeAddress | (_, (child, _)) <- found]
  pure [(parent, child, owner) | ((parent, child), owner) <- zip found owners, not (isZeroAddress owner)]

readAt :: ReadsAt -> Address -> ByteString -> ByteString -> (ByteString -> Either AbiError a) -> IO (Either ChainError a)
readAt ReadsAt {raContracts, raAt} to signature args = callAt raContracts raAt to (signature, args)
{-# INLINE readAt #-}

readAll :: [IO (Either ChainError a)] -> ExceptT ChainError IO [a]
readAll calls = concatMap L.toList <$> mapM (ExceptT . fmap sequence . mapConcurrently id) (toChunks readsAtOnce calls)
{-# INLINE readAll #-}
