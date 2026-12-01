{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Bots.StoreService.NameRegistrationTests (badgeNameRegistrationTests) where

import StoreService.Names.Chain
import StoreService.Names.Registration
import StoreService.Names.Revert (RevertName (..), RevertReason (..))
import StoreService.Names.Signatures (parseSignature)
import Bots.StoreService.FakeEthNode
import Bots.StoreService.WebUIMock
import ChatTests.Utils (writeFixture)
import Control.Concurrent.STM (TVar)
import Crypto.Random (ChaChaDRG)
import Data.Aeson ((.=))
import qualified Data.Aeson as J
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.Secp256k1 (signRecoverable)
import Simplex.Messaging.Eth.Address (Address)
import Simplex.Messaging.Eth.EIP712 (Eip712Domain)
import Simplex.Messaging.Eth.Transaction (Eip1559Tx (..), signEip1559Tx)
import Simplex.Messaging.SimplexName (SimplexTLD (..))
import Simplex.Messaging.SystemTime (RoundedSystemTime (..), SystemSeconds, roundedToUTCTime)
import Data.Time.Clock (addUTCTime)
import Test.Hspec

badgeNameRegistrationTests :: Spec
badgeNameRegistrationTests = describe "StoreService names: registration" $ do
  g <- runIO C.newRandom
  -- expected encodings and signatures are viem's, against the SimplexController, SimplexSponsor and SimplexResolver ABIs
  describe "encoding" $ do
    it "encodes registerWithCredit with records" $ testRegisterCalldataWithRecords g
    it "encodes registerWithCredit without records" $ testRegisterCalldataWithoutRecords g
    it "encodes registerWithCredit with the records cleared first" $ testRegisterCalldataCleared g
    it "encodes commit with the commitment of a registration" testCommitCalldata
  describe "verifying the register intent" $ do
    it "rejects an intent signed by another wallet" $ testVerifyOtherSigner g
    it "rejects an intent signed over other dispute days" $ testVerifyOtherDays g
    it "rejects an intent past its deadline" $ testVerifyExpired g
  -- viem's hashTypedData and encodeFunctionData against the SimplexNamePolicy ABI of ens-contracts 6ccb5c5
  describe "terms acceptance" $ do
    it "hashes AcceptGeneralTerms and AcceptCommunityTerms as the policy does" testAcceptanceDigest
    it "encodes commitUnderGeneralTermsWithSig and commitUnderCommunityTermsWithSig" testAcceptCalldata
    it "verifies the owner's acceptance, and rejects another signer, another deadline and the other kind of terms" $ testVerifyAcceptance g
  it "reads the register's dry run reverting as the sponsor's error" $ testRevertedDryRun g
  it "registers a name the client committed to without revealing it" $ testCommitThenRegister g

testRegisterCalldataWithRecords :: TVar ChaChaDRG -> IO ()
testRegisterCalldataWithRecords g = do
  intent <- knownIntent g knownRegistration
  toHex (registerWithCreditCalldata intent)
    `shouldBe` "fc99546000000000000000000000000000000000000000000000000000000000000000a0000000000000000000000000000000000000000000000000000000000000000e000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000f4865700000000000000000000000000000000000000000000000000000000000000048000000000000000000000000000000000000000000000000000000000000001000000000000000000000000009858effd232b4033e47d90003d41ec34ecaeda940000000000000000000000000000000000000000000000000000000003c2670011111111111111111111111111111111111111111111111111111111111111110000000000000000000000002279b7a0a67db372996a5fab50d91eaa73d2ebe6000000000000000000000000000000000000000000000000000000000000014000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000762616b657279310000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000020000000000000000000000000000000000000000000000000000000000000040000000000000000000000000000000000000000000000000000000000000016000000000000000000000000000000000000000000000000000000000000000e410f13a8c58c186cadf476923d25ea4950487d1aaf21906ba5574c87f5b9435b61b994370000000000000000000000000000000000000000000000000000000000000006000000000000000000000000000000000000000000000000000000000000000a0000000000000000000000000000000000000000000000000000000000000000f73696d706c65782e636f6e746163740000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000002068747470733a2f2f736d702e73696d706c65782e696d2f6123636f6e746163740000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000e410f13a8c58c186cadf476923d25ea4950487d1aaf21906ba5574c87f5b9435b61b994370000000000000000000000000000000000000000000000000000000000000006000000000000000000000000000000000000000000000000000000000000000a0000000000000000000000000000000000000000000000000000000000000000f73696d706c65782e6368616e6e656c0000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001d68747470733a2f2f736d70312e73696d706c65782e696d2f63236f6e65000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000041a9831394f00dfab6f72d9527ad1747e6cc9b1b49e7f257895186817cc30945dc2bca55d962a4361e4c068590cd83355b2751ee52424d9f074567acf14a9ce99a1c00000000000000000000000000000000000000000000000000000000000000"

testRegisterCalldataWithoutRecords :: TVar ChaChaDRG -> IO ()
testRegisterCalldataWithoutRecords g = do
  intent <- knownIntent g knownRegistration {rContactLink = Nothing, rChannelLink = Nothing}
  toHex (registerWithCreditCalldata intent)
    `shouldBe` "fc99546000000000000000000000000000000000000000000000000000000000000000a0000000000000000000000000000000000000000000000000000000000000000e000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000f4865700000000000000000000000000000000000000000000000000000000000000020000000000000000000000000000000000000000000000000000000000000001000000000000000000000000009858effd232b4033e47d90003d41ec34ecaeda940000000000000000000000000000000000000000000000000000000003c2670011111111111111111111111111111111111111111111111111111111111111110000000000000000000000002279b7a0a67db372996a5fab50d91eaa73d2ebe6000000000000000000000000000000000000000000000000000000000000014000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000762616b657279310000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000041201ce31a6554dc029096f769d0b90a9ee8112867ca744eaf1d6d8cca4525449a2d52b9a891941458a2f921d4553a026c84ba85819d807e9facb67d027cb6723d1c00000000000000000000000000000000000000000000000000000000000000"

testRegisterCalldataCleared :: TVar ChaChaDRG -> IO ()
testRegisterCalldataCleared g = do
  intent <- knownIntent g knownRegistration {rClearRecords = True}
  toHex (registerWithCreditCalldata intent)
    `shouldBe` "fc99546000000000000000000000000000000000000000000000000000000000000000a0000000000000000000000000000000000000000000000000000000000000000e000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000f4865700000000000000000000000000000000000000000000000000000000000000050000000000000000000000000000000000000000000000000000000000000001000000000000000000000000009858effd232b4033e47d90003d41ec34ecaeda940000000000000000000000000000000000000000000000000000000003c2670011111111111111111111111111111111111111111111111111111111111111110000000000000000000000002279b7a0a67db372996a5fab50d91eaa73d2ebe6000000000000000000000000000000000000000000000000000000000000014000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000762616b65727931000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000003000000000000000000000000000000000000000000000000000000000000006000000000000000000000000000000000000000000000000000000000000000c000000000000000000000000000000000000000000000000000000000000001e000000000000000000000000000000000000000000000000000000000000000243603d75858c186cadf476923d25ea4950487d1aaf21906ba5574c87f5b9435b61b9943700000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000e410f13a8c58c186cadf476923d25ea4950487d1aaf21906ba5574c87f5b9435b61b994370000000000000000000000000000000000000000000000000000000000000006000000000000000000000000000000000000000000000000000000000000000a0000000000000000000000000000000000000000000000000000000000000000f73696d706c65782e636f6e746163740000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000002068747470733a2f2f736d702e73696d706c65782e696d2f6123636f6e746163740000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000e410f13a8c58c186cadf476923d25ea4950487d1aaf21906ba5574c87f5b9435b61b994370000000000000000000000000000000000000000000000000000000000000006000000000000000000000000000000000000000000000000000000000000000a0000000000000000000000000000000000000000000000000000000000000000f73696d706c65782e6368616e6e656c0000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001d68747470733a2f2f736d70312e73696d706c65782e696d2f63236f6e6500000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000004123cf83d62a7eb37abfb2d14e4532f7b0fd6ef452f1e29d3787bc8ad8f951d45435f091dba1eb6580f53df856a112395fb2a08877d8ff60428c5f9bf7623293931b00000000000000000000000000000000000000000000000000000000000000"

testCommitCalldata :: IO ()
testCommitCalldata =
  toHex (commitCalldata $ makeCommitment knownRegistration) `shouldBe` "f14fcbc8810f0645b8d9839e3744bb956f9da4fa12bb51ec97459e08739c576a36cba0df"

testVerifyOtherSigner :: TVar ChaChaDRG -> IO ()
testVerifyOtherSigner g = do
  other <- newEphemeralWallet g
  intent <- signRegisterIntent g domain other knownRegistration minDisputeDays deadline
  verifyRegisterIntent domain (roundedToUTCTime deadline) intent `shouldReturn` Left "intent is not signed by the owner"

testVerifyOtherDays :: TVar ChaChaDRG -> IO ()
testVerifyOtherDays g = do
  intent <- knownIntent g knownRegistration
  verifyRegisterIntent domain (roundedToUTCTime deadline) intent `shouldReturn` Right ()
  verifyRegisterIntent domain (roundedToUTCTime deadline) intent {riDisputeDays = maxDisputeDays} `shouldReturn` Left "intent is not signed by the owner"

testVerifyExpired :: TVar ChaChaDRG -> IO ()
testVerifyExpired g = do
  intent <- knownIntent g knownRegistration
  verifyRegisterIntent domain (addUTCTime 1 $ roundedToUTCTime deadline) intent `shouldReturn` Left "intent expired"

testRevertedDryRun :: TVar ChaChaDRG -> IO ()
testRevertedDryRun g = withFakeEthNode $ \node -> do
  -- viem's encodeErrorResult of InsufficientAllowance(10000, 2500)
  setFault node "eth_estimateGas" $ revertFault $ unhex "2a1b2dd8000000000000000000000000000000000000000000000000000000000000271000000000000000000000000000000000000000000000000000000000000009c4"
  intent <- knownIntent g knownRegistration
  c <- newChainClient g $ fakeChainConfig node
  estimateGas c fakeSponsor (registerWithCreditCalldata intent) `shouldReturn` Left (ChainReverted $ RRNamed RNInsufficientAllowance)

testCommitThenRegister :: TVar ChaChaDRG -> IO ()
testCommitThenRegister g = withFakeEthNode $ \node -> do
  c <- newChainClient g $ fakeChainConfig node
  w <- newEphemeralWallet g
  ewAddress <$> walletFromCode g (redemptionCode w) `shouldReturn` ewAddress w
  let registration = knownRegistration {rOwner = ewAddress w}
      commitCall = commitCalldata $ makeCommitment registration
  commitTx <- expectedTransaction g 0 fakeController commitCall
  send g c fakeController commitCall `shouldReturn` SignedTx commitTx (TxHash $ Hex32 $ C.keccak256 commitTx)
  intent <- signRegisterIntent g domain w registration minDisputeDays deadline
  verifyRegisterIntent domain (roundedToUTCTime deadline) intent `shouldReturn` Right ()
  let registerCall = registerWithCreditCalldata intent
  registerTx <- expectedTransaction g 1 fakeSponsor registerCall
  send g c fakeSponsor registerCall `shouldReturn` SignedTx registerTx (TxHash $ Hex32 $ C.keccak256 registerTx)
  sentTransactions node `shouldReturn` [commitTx, registerTx]

-- | The dry run, the registrar's next nonce and the fees, then the signed transaction sent and its hash checked.
send :: TVar ChaChaDRG -> ChainClient -> Address -> ByteString -> IO SignedTx
send g c@ChainClient {ccRegistrar} to calldata = do
  gas <- right' =<< estimateGas c to calldata
  nonce <- right' =<< transactionCount c ccRegistrar Pending
  tip <- right' =<< recentTip c
  Block {blockBaseFee} <- right' =<< latestBlock c
  tx@SignedTx {stRaw, stHash} <-
    right <$> signTransaction g c Eip1559Tx {txChainId = fakeChainId, txNonce = nonce, txMaxPriorityFeePerGas = fromIntegral tip, txMaxFeePerGas = fromIntegral $ 2 * blockBaseFee + tip, txGasLimit = gas, txTo = to, txValue = 0, txData = calldata}
  sendRawTransaction c stRaw `shouldReturn` Right stHash
  pure tx
  where
    right' = either (fail . show) pure

-- fixtures

knownRegistration :: Registration
knownRegistration =
  Registration
    { rLabel = "bakery1",
      rTLD = TLDSimplex,
      rOwner = address "0x9858EfFD232B4033E47d90003D41EC34EcaEda94",
      rDuration = 63072000,
      rSecret = Hex32 $ B.replicate 32 0x11,
      rResolver = address "0x2279b7a0a67db372996a5fab50d91eaa73d2ebe6",
      rClearRecords = False,
      rContactLink = Just "https://smp.simplex.im/a#contact",
      rChannelLink = Just "https://smp1.simplex.im/c#one"
    }

knownIntent :: TVar ChaChaDRG -> Registration -> IO RegisterIntent
knownIntent g r = do
  w <- walletFromCode g knownCode
  signRegisterIntent g domain w r minDisputeDays deadline

knownCode :: Text
knownCode = "SN-00000-00000-00000-00000-00000-0VME2"

domain :: Eip712Domain
domain = sponsorDomain fakeChainId fakeSponsor

deadline :: SystemSeconds
deadline = RoundedSystemTime 4102444800

expectedTransaction :: TVar ChaChaDRG -> Word64 -> Address -> ByteString -> IO ByteString
expectedTransaction g nonce to calldata =
  right
    <$> signEip1559Tx
      g
      fakeRegistrarKey
      Eip1559Tx
        { txChainId = fakeChainId,
          txNonce = nonce,
          txMaxPriorityFeePerGas = fakeTip,
          txMaxFeePerGas = 2 * fakeBaseFee + fakeTip,
          txGasLimit = fakeGas,
          txTo = to,
          txValue = 0,
          txData = calldata
        }

acceptanceDomain :: Eip712Domain
acceptanceDomain = policyDomain fakeChainId fakeNamePolicy

-- viem: keccak256(toHex("SimpleX community terms v1")) and keccak256(toHex("alicebakery commitment"))
acceptedHash, acceptedCommitment :: Hex32
acceptedHash = Hex32 $ unhex "eed23f946d290583f5f55c2ae8255db70adac4fc4c5de714a920d35eed9c7dac"
acceptedCommitment = Hex32 $ unhex "26d4dc807322bcdc1f68a2459b580919c4e6c5629d07cb20c38a31f7b72b7e5d"

acceptanceDeadline :: SystemSeconds
acceptanceDeadline = RoundedSystemTime 1767315600

testAcceptanceDigest :: IO ()
testAcceptanceDigest = do
  toHex (digest False) `shouldBe` "f486b536cdf4e28031b02fb4345f26678a088d84846a0a6c72896062af283065"
  toHex (digest True) `shouldBe` "6df583ad3bcbef3e4061599fa9d45174fcda5731764320cd08ade35c8324eef7"
  writeFixture "store-service/rest-api/vectors-acceptance" $
    J.object
      [ "chainId" .= fakeChainId,
        "policy" .= fakeNamePolicy,
        "commitment" .= acceptedCommitment,
        "termsHash" .= acceptedHash,
        "nonce" .= (3 :: Int),
        "deadline" .= acceptanceDeadline,
        "digests" .= J.object ["general" .= Hex32 (digest False), "community" .= Hex32 (digest True)]
      ]
  where
    digest community = acceptanceDigest acceptanceDomain (termsKind community) acceptedCommitment acceptedHash 3 acceptanceDeadline

testAcceptCalldata :: IO ()
testAcceptCalldata = do
  sig <- either (fail . show) pure $ parseSignature $ "0x" <> T.replicate 32 "11" <> T.replicate 32 "22" <> "1b"
  let acceptance = TermsAcceptance {termsHash = acceptedHash, nonce = 3, signature = sig}
      calldata community = toHex (acceptCalldata (termsKind community) acceptedCommitment (address "0x14dC79964da2C08b23698B3D3cc7Ca32193d9955") acceptanceDeadline acceptance)
      args =
        "26d4dc807322bcdc1f68a2459b580919c4e6c5629d07cb20c38a31f7b72b7e5deed23f946d290583f5f55c2ae8255db70adac4fc4c5de714a920d35eed9c7dac\
        \00000000000000000000000014dc79964da2c08b23698b3d3cc7ca32193d99550000000000000000000000000000000000000000000000000000000000000003\
        \000000000000000000000000000000000000000000000000000000006957189000000000000000000000000000000000000000000000000000000000000000c0\
        \00000000000000000000000000000000000000000000000000000000000000411111111111111111111111111111111111111111111111111111111111111111\
        \22222222222222222222222222222222222222222222222222222222222222221b00000000000000000000000000000000000000000000000000000000000000"
  calldata False `shouldBe` "c50f972f" <> args
  calldata True `shouldBe` "4b1a8e04" <> args

testVerifyAcceptance :: TVar ChaChaDRG -> IO ()
testVerifyAcceptance g = do
  owner <- newEphemeralWallet g
  other <- newEphemeralWallet g
  sig <- signRecoverable g (ewKey owner) (acceptanceDigest acceptanceDomain (termsKind True) acceptedCommitment acceptedHash 3 acceptanceDeadline) >>= either fail pure
  let acceptance = TermsAcceptance {termsHash = acceptedHash, nonce = 3, signature = sig}
      verify community w = verifyAcceptance acceptanceDomain (termsKind community) (ewAddress w) acceptedCommitment
  verify True owner acceptanceDeadline acceptance `shouldReturn` Right ()
  verify True other acceptanceDeadline acceptance `shouldReturn` Left "acceptance is not signed by the owner"
  verify True owner (RoundedSystemTime $ roundedSeconds acceptanceDeadline + 1) acceptance `shouldReturn` Left "acceptance is not signed by the owner"
  verify False owner acceptanceDeadline acceptance `shouldReturn` Left "acceptance is not signed by the owner"

toHex :: ByteString -> ByteString
toHex = convertToBase Base16

right :: Either String a -> a
right = either (error . ("unexpected Left: " <>)) id
