{-# LANGUAGE CPP #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Bots.StoreService.NamesMovesTests (namesMovesTests) where

import Bots.StoreService.FakeEthNode
import Bots.StoreService.NamesContractsTests (alice)
import Bots.StoreService.NamesStoreTests (t0)
import Bots.StoreService.WebTests (bounded, withServiceStore)
import Bots.StoreService.WebUIMock (EphemeralWallet (..), newEphemeralWallet)
import Control.Concurrent.STM
import Crypto.Random (ChaChaDRG)
import Data.ByteString (ByteString)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Agent.Store.Common (DBStore, withTransaction)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Messaging.Crypto.Secp256k1 (signRecoverable)
import Simplex.Messaging.Eth.Address (Address)
import Simplex.Messaging.Eth.Transaction (Eip1559Tx (..))
import Simplex.Messaging.SimplexName (LabelHash (..), SimplexTLD (..))
import Simplex.Messaging.SystemTime (RoundedSystemTime (..), SystemSeconds)
import Simplex.Chat.Names.Abi
import Simplex.Chat.Names.Registration (TermsAcceptance (..), approveNameDigest, approveWithSigCalldata, claimAcceptCalldata, claimAcceptanceDigest, claimNameDigest, claimTermsKind, claimWithSigCalldata, policyDomain, registrarDomain)
import Simplex.Chat.Names.Service (AcceptanceAsked (..), ChainIntent (..), MoveToSign (..), NameMove (..), NameMoveStage (..), NameMoveView (..), NameRefusal (..))
import StoreService.Names.Chain
import StoreService.Names.Contracts (newContracts)
import StoreService.Names.Moves
import StoreService.Names.Sender (Sender, followTransactions, newSender)
import Test.Hspec
#if defined(dbPostgres)
import Database.PostgreSQL.Simple (Only (..))
#else
import Database.SQLite.Simple (Only (..))
#endif

namesMovesTests :: Spec
namesMovesTests = do
  g <- runIO C.newRandom
  describe "StoreService names: moves" $ do
    it "reads what a move signs: both registrar nonces, the next offer, and the recipient's acceptance of the name's terms" $ testMoveToSign g
    it "relays a move's release, then its acceptance, then its claim, each after the one before mined, and answers its repeats from its row" $ testMoveRelayed g
    it "refuses a move signed by another key, or of a name its owner does not hold, before any row or gas" $ testMoveRefused g
    it "settles a move refused at the step whose transaction reverts" $ testClaimReverted g

data Setup = Setup
  { node :: FakeEthNode,
    store :: DBStore,
    random :: TVar ChaChaDRG,
    sender :: Sender,
    moves :: Moves,
    owner :: EphemeralWallet,
    recipient :: EphemeralWallet
  }

-- | alicebakery held by the owner on the registrar, the general terms on the policy, every nonce and the offer 0.
withSetup :: TVar ChaChaDRG -> (Setup -> IO a) -> IO a
withSetup random action = withFakeEthNode $ \node -> withServiceStore $ \store -> do
  clock <- newTVarIO t0
  chain <- newChainClient random (fakeChainConfig node) {cConfirmations = 1}
  sender <- newSender random chain store (readTVarIO clock)
  contracts <- newContracts store TLDSimplex 500 chain
  moves <- newMoves store contracts sender (readTVarIO clock)
  owner <- newEphemeralWallet random
  recipient <- newEphemeralWallet random
  let s = Setup {node, store, random, sender, moves, owner, recipient}
  answerChain s
  action s

answerChain :: Setup -> IO ()
answerChain Setup {node, owner = EphemeralWallet {ewAddress = from}, recipient = EphemeralWallet {ewAddress = to}} = do
  answerCall node fakeController (selector "namePolicy()") $ Returns $ addressWord fakeNamePolicy
  linkTermsOnNode node
  answerCall node fakeNamePolicy (selector "communityNames(bytes32)" <> unLabel alice) $ Returns $ uint256 (0 :: Int)
  answerCall node fakeNamePolicy (selector "nonces(address)" <> addressWord to) $ Returns $ uint256 (0 :: Int)
  answerCall node fakeBaseRegistrar (selector "ownerOf(uint256)" <> unLabel alice) $ Returns $ addressWord from
  answerCall node fakeBaseRegistrar (selector "nonces(address)" <> addressWord from) $ Returns $ uint256 (0 :: Int)
  answerCall node fakeBaseRegistrar (selector "nonces(address)" <> addressWord to) $ Returns $ uint256 (0 :: Int)
  answerCall node fakeBaseRegistrar (selector "offers(uint256)" <> unLabel alice) $ Returns $ uint256 (0 :: Int)

unLabel :: LabelHash -> ByteString
unLabel (LabelHash h) = h

moveDeadline :: SystemSeconds
moveDeadline = RoundedSystemTime $ fromIntegral $ genesisTime + 3600

-- | The release by the owner's key, the acceptance and the claim by the recipient's, for offer 1 and nonces 0.
signedMove :: Setup -> EphemeralWallet -> IO NameMove
signedMove Setup {node, random, owner = EphemeralWallet {ewAddress = from}, recipient = EphemeralWallet {ewKey = toKey, ewAddress = to}} EphemeralWallet {ewKey = releaseKey} = do
  let registrar = registrarDomain fakeChainId fakeBaseRegistrar
      sign key digest = signRecoverable random key digest >>= either fail pure
  releaseSig <- sign releaseKey $ approveNameDigest registrar from to alice 0 moveDeadline
  acceptSig <- sign toKey $ claimAcceptanceDigest (policyDomain fakeChainId fakeNamePolicy) (claimTermsKind False) alice from 1 (generalTermsHash node) 0 moveDeadline
  claimSig <- sign toKey $ claimNameDigest registrar from to alice 1 0 moveDeadline
  pure
    NameMove
      { labelHash = Hex32 $ unLabel alice,
        from,
        to,
        offer = 1,
        deadline = moveDeadline,
        release = ChainIntent {nonce = 0, signature = releaseSig},
        acceptance = TermsAcceptance {termsHash = generalTermsHash node, nonce = 0, signature = acceptSig},
        claim = ChainIntent {nonce = 0, signature = claimSig}
      }

-- | The hash of the general terms' link that 'linkTermsOnNode' serves from this node.
generalTermsHash :: FakeEthNode -> Hex32
generalTermsHash FakeEthNode {fnUrl} = Hex32 $ C.keccak256 $ encodeUtf8 $ fakeTermsLinkAt (T.pack fnUrl) fakeGeneralTermsText

-- | The n-th transaction sent, decoded to its target and calldata.
sentCall :: Setup -> Int -> IO (Address, ByteString)
sentCall Setup {node} n = do
  raws <- bounded "the sent transactions" $ awaitSent node n
  either fail (\Eip1559Tx {txTo, txData} -> pure (txTo, txData)) $ decodeSignedTx $ raws !! (n - 1)

-- | Mines the n-th transaction sent with this status, then runs the sender's round and the lane's.
mineSent :: Setup -> Int -> Bool -> IO TxHash
mineSent Setup {node, sender, moves} n ok = do
  raws <- bounded "the sent transactions" $ awaitSent node n
  let h = C.keccak256 $ raws !! (n - 1)
  _ <- mine node [(h, ok)]
  _ <- mine node []
  followTransactions sender
  movesRound moves
  pure $ TxHash $ Hex32 h

moveRows :: Setup -> IO Int
moveRows Setup {store} = withTransaction store $ \db -> do
  [Only n] <- DB.query_ db "SELECT count(*) FROM sx_badge_service_name_moves"
  pure n

testMoveToSign :: TVar ChaChaDRG -> IO ()
testMoveToSign g = withSetup g $ \Setup {node, moves, owner = EphemeralWallet {ewAddress = from}, recipient = EphemeralWallet {ewAddress = to}} ->
  readMoveToSign moves alice from to
    `shouldReturn` Right MoveToSign {fromNonce = 0, toNonce = 0, offer = 1, acceptance = AcceptanceAsked {community = False, policy = fakeNamePolicy, termsHash = generalTermsHash node, nonce = 0}}

testMoveRelayed :: TVar ChaChaDRG -> IO ()
testMoveRelayed g = withSetup g $ \s@Setup {moves, owner} -> do
  move@NameMove {from, to, release = ChainIntent {signature = releaseSig}, acceptance, claim = ChainIntent {signature = claimSig}} <- signedMove s owner
  relayMove moves move `shouldReturn` Right NameMoveView {stage = NMSReleased, tx = Nothing}
  sentCall s 1 `shouldReturn` (fakeBaseRegistrar, approveWithSigCalldata from to alice 0 moveDeadline releaseSig)
  relayMove moves move `shouldReturn` Right NameMoveView {stage = NMSReleased, tx = Nothing}
  _ <- mineSent s 1 True
  sentCall s 2 `shouldReturn` (fakeNamePolicy, claimAcceptCalldata (claimTermsKind False) alice from 1 to moveDeadline acceptance)
  relayMove moves move `shouldReturn` Right NameMoveView {stage = NMSMoving, tx = Nothing}
  _ <- mineSent s 2 True
  sentCall s 3 `shouldReturn` (fakeBaseRegistrar, claimWithSigCalldata from to alice 1 0 moveDeadline claimSig)
  h <- mineSent s 3 True
  relayMove moves move `shouldReturn` Right NameMoveView {stage = NMSMoved, tx = Just h}
  moveRows s `shouldReturn` 1

testMoveRefused :: TVar ChaChaDRG -> IO ()
testMoveRefused g = withSetup g $ \s@Setup {node, moves, owner} -> do
  other <- newEphemeralWallet g
  (relayMove moves =<< signedMove s other) `shouldReturn` Left NRBadRequest
  answerCall node fakeBaseRegistrar (selector "ownerOf(uint256)" <> unLabel alice) $ Returns $ addressWord fakeSponsor
  (relayMove moves =<< signedMove s owner) `shouldReturn` Left NRBadRequest
  moveRows s `shouldReturn` 0
  sentTransactions node `shouldReturn` []

testClaimReverted :: TVar ChaChaDRG -> IO ()
testClaimReverted g = withSetup g $ \s@Setup {moves, owner} -> do
  move <- signedMove s owner
  relayMove moves move `shouldReturn` Right NameMoveView {stage = NMSReleased, tx = Nothing}
  _ <- mineSent s 1 True
  _ <- mineSent s 2 True
  _ <- mineSent s 3 False
  relayMove moves move `shouldReturn` Right NameMoveView {stage = NMSRefused {reason = "claim"}, tx = Nothing}
