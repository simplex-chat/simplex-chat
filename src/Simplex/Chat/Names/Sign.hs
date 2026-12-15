{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Simplex.Chat.Names.Sign
  ( NameAccount (..),
    nameAccount,
    NameRequestKey (..),
    bindRequestKey,
    BrowserOrder (..),
    browserOrderLink,
    nameRegistration,
    orderFields,
    signReveal,
  )
where

import Control.Concurrent.STM (TVar, atomically)
import Control.Monad.Except (ExceptT (..), runExceptT, withExceptT)
import Crypto.Hash.Algorithms (SHA256)
import qualified Crypto.MAC.HMAC as HMAC
import Crypto.Random (ChaChaDRG)
import qualified Data.Aeson as J
import qualified Data.Aeson.TH as JQ
import qualified Data.ByteArray as BA
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertToBase)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy as LB
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Data.Word (Word32, Word64)
import Simplex.Chat.Names.Abi (Hex32 (..))
import Simplex.Chat.Names.Registration (DisputeDays, Registration (..), TermsAcceptance (..), acceptanceDigest, makeCommitment, policyDomain, registerIntentDigest, sponsorDomain, termsKind)
import Simplex.Chat.Names.Service (AcceptanceAsked (..), AgreedTerms, NameCommandTag, NamesDeployment (..), RequestKeyBinding (..), RevealLinks (..), RevealRequest (..), SentFields (..), bindingMessage, personalDigest)
import Simplex.Chat.Wallet (WalletAddress (..), deriveAccountKey)
import qualified Simplex.Messaging.Crypto as C
import qualified Simplex.Messaging.Crypto.BIP39 as B39
import Simplex.Messaging.Crypto.BIP44 (AccountIndex, unAccountIndex)
import Simplex.Messaging.Crypto.Secp256k1 (Secp256k1PrivateKey, signRecoverable)
import Simplex.Messaging.Encoding.String (StrEncoding (..))
import Simplex.Messaging.Parsers (defaultJSON)
import Simplex.Messaging.SimplexName (LabelHash (..), labelHash)
import Simplex.Messaging.SystemTime (SystemSeconds)

data NameAccount = NameAccount
  { accountKey :: Secp256k1PrivateKey,
    account :: WalletAddress,
    accountSeed :: BA.ScrubbedBytes
  }

data NameRequestKey = NameRequestKey
  { privateKey :: C.PrivateKeyEd25519,
    binding :: RequestKeyBinding
  }

data SealedOrder = SealedOrder {label :: Text, contact :: Text, channel :: Text}

$(JQ.deriveToJSON defaultJSON ''SealedOrder)

nameAccount :: TVar ChaChaDRG -> B39.WalletEntropy -> AccountIndex -> IO (Either String NameAccount)
nameAccount g entropy n = fmap withSeed <$> deriveAccountKey g seed n
  where
    seed = B39.entropySeed entropy ""
    withSeed (accountKey, account) = NameAccount {accountKey, account, accountSeed = hmacSHA256 seed $ "SimpleX names account " <> B.pack (show $ unAccountIndex n)}

bindRequestKey :: TVar ChaChaDRG -> NameAccount -> [NameCommandTag] -> SystemSeconds -> IO (Either String NameRequestKey)
bindRequestKey g NameAccount {accountKey, account = WalletAddress {address}} keyScope expires = do
  (key, privateKey) <- atomically $ C.generateKeyPair g
  fmap (\signature -> NameRequestKey {privateKey, binding = RequestKeyBinding {owner = address, key, keyScope, expires, signature}})
    <$> signRecoverable g accountKey (personalDigest $ bindingMessage address key keyScope expires)

data BrowserOrder = BrowserOrder
  { order :: SentFields,
    price :: Word32,
    card :: RevealRequest,
    crypto :: RevealRequest,
    requestKey :: NameRequestKey
  }

browserOrderLink :: BrowserOrder -> Text
browserOrderLink BrowserOrder {order, price, card, crypto, requestKey = NameRequestKey {privateKey = C.PrivateKeyEd25519 sk, binding}} =
  decodeLatin1 . strEncode . LB.toStrict . J.encode $
    J.object
      [ "order" J..= order,
        "price" J..= price,
        "card" J..= card,
        "crypto" J..= crypto,
        "requestKey" J..= decodeLatin1 (strEncode (BA.convert sk :: ByteString)),
        "binding" J..= binding
      ]

nameRegistration :: NamesDeployment -> NameAccount -> Text -> RevealLinks -> Word64 -> Registration
nameRegistration NamesDeployment {tld, resolver} NameAccount {account = WalletAddress {address}, accountSeed} label RevealLinks {contact, channel} duration =
  Registration
    { rLabel = label,
      rTLD = tld,
      rOwner = address,
      rDuration = duration,
      rSecret = Hex32 $ hmacSHA256 accountSeed $ "simplex.domains commitment " <> encodeUtf8 label,
      rResolver = resolver,
      rContactLink = contact,
      rChannelLink = channel
    }

orderFields :: TVar ChaChaDRG -> NameAccount -> Registration -> AgreedTerms -> IO (Either String SentFields)
orderFields g NameAccount {accountSeed} r@Registration {rLabel, rDuration, rContactLink, rChannelLink} terms =
  fmap fields <$> sealOrder g accountSeed SealedOrder {label = rLabel, contact = fromMaybe "" rContactLink, channel = fromMaybe "" rChannelLink}
  where
    LabelHash lh = labelHash rLabel
    fields sealed = SentFields {sfLabelHash = Hex32 lh, sfLength = T.length rLabel, sfDuration = rDuration, sfCommitment = makeCommitment r, sfSealed = sealed, sfTerms = terms}

signReveal :: TVar ChaChaDRG -> NamesDeployment -> NameAccount -> Registration -> DisputeDays -> Word64 -> AcceptanceAsked -> SystemSeconds -> IO (Either String RevealRequest)
signReveal g NamesDeployment {chainId, sponsor} NameAccount {accountKey} r@Registration {rLabel, rSecret, rContactLink, rChannelLink} days intentNonce AcceptanceAsked {community, policy, termsHash, nonce} deadline = runExceptT $ do
  signature <- ExceptT $ signRecoverable g accountKey $ registerIntentDigest (sponsorDomain chainId sponsor) r days intentNonce deadline
  accepted <- ExceptT $ signRecoverable g accountKey $ acceptanceDigest (policyDomain chainId policy) (termsKind community) (makeCommitment r) termsHash nonce deadline
  pure
    RevealRequest
      { label = rLabel,
        signature,
        secret = rSecret,
        records = RevealLinks {contact = rContactLink, channel = rChannelLink},
        nonce = intentNonce,
        deadline,
        acceptance = TermsAcceptance {termsHash, nonce, signature = accepted}
      }

sealOrder :: TVar ChaChaDRG -> BA.ScrubbedBytes -> SealedOrder -> IO (Either String Text)
sealOrder g seed order = do
  iv <- atomically $ C.randomGCMIV g
  runExceptT $ withExceptT show $ sealed iv <$> C.encryptAESNoPad key iv (LB.toStrict $ J.encode order)
  where
    key = C.Key $ hmacSHA256 seed "simplex.domains sealed"
    sealed iv (tag, body) = decodeLatin1 $ convertToBase Base64URLUnpadded $ C.unGCMIV iv <> body <> BA.convert (C.unAuthTag tag)

hmacSHA256 :: (BA.ByteArrayAccess key, BA.ByteArray out) => key -> ByteString -> out
hmacSHA256 key msg = BA.convert (HMAC.hmac key msg :: HMAC.HMAC SHA256)
