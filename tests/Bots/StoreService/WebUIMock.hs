{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Bots.StoreService.WebUIMock
  ( EphemeralWallet (..),
    newEphemeralWallet,
    redemptionCode,
    walletFromCode,
    signRegisterIntent,
    NameOwnerCode,
    randomNameOwnerCode,
    parseNameOwnerCode,
    formatNameOwnerCode,
    nameOwnerCodeEntropy,
  )
where

import Simplex.Chat.Names.Code (NameCodeWallet (..), NameOwnerCode, formatNameOwnerCode, nameCodeWallet, nameOwnerCodeEntropy, parseNameOwnerCode, randomNameOwnerCode)
import Simplex.Chat.Names.Registration (DisputeDays, RegisterIntent (..), Registration, registerIntentDigest)
import Control.Concurrent.STM (TVar)
import Crypto.Random (ChaChaDRG)
import Data.Text (Text)
import Simplex.Messaging.Crypto.Secp256k1 (Secp256k1PrivateKey, signRecoverable)
import Simplex.Messaging.Eth.Address (Address)
import Simplex.Messaging.Eth.EIP712 (Eip712Domain)
import Simplex.Messaging.SystemTime (SystemSeconds)

data EphemeralWallet = EphemeralWallet
  { ewCode :: NameOwnerCode,
    ewKey :: Secp256k1PrivateKey,
    ewAddress :: Address
  }

newEphemeralWallet :: TVar ChaChaDRG -> IO EphemeralWallet
newEphemeralWallet g = randomNameOwnerCode g >>= walletFromNameOwnerCode g

redemptionCode :: EphemeralWallet -> Text
redemptionCode = formatNameOwnerCode . ewCode

walletFromCode :: TVar ChaChaDRG -> Text -> IO EphemeralWallet
walletFromCode g = maybe (fail "invalid name code") (walletFromNameOwnerCode g) . parseNameOwnerCode

signRegisterIntent :: TVar ChaChaDRG -> Eip712Domain -> EphemeralWallet -> Registration -> DisputeDays -> SystemSeconds -> IO RegisterIntent
signRegisterIntent g domain EphemeralWallet {ewKey} r days deadline =
  RegisterIntent r days nonce deadline <$> (signRecoverable g ewKey (registerIntentDigest domain r days nonce deadline) >>= either fail pure)
  where
    nonce = 0

walletFromNameOwnerCode :: TVar ChaChaDRG -> NameOwnerCode -> IO EphemeralWallet
walletFromNameOwnerCode g ewCode =
  nameCodeWallet g ewCode >>= either fail (\NameCodeWallet {codeKey, codeAddress} -> pure EphemeralWallet {ewCode, ewKey = codeKey, ewAddress = codeAddress})
