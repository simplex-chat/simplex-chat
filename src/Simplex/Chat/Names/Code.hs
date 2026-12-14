{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Simplex.Chat.Names.Code
  ( NameOwnerCode,
    NameCodeWallet (..),
    randomNameOwnerCode,
    parseNameOwnerCode,
    formatNameOwnerCode,
    nameOwnerCodeEntropy,
    nameCodeWallet,
  )
where

import Control.Concurrent.STM (TVar, atomically)
import Control.Monad (guard)
import Crypto.Number.Serialize (i2ospOf_, os2ip)
import Crypto.Random (ChaChaDRG)
import qualified Data.ByteArray as BA
import Data.Bits (shiftR)
import Data.Char (isAlphaNum, toUpper)
import Data.List (elemIndex, foldl')
import Data.Text (Text)
import qualified Data.Text as T
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.BIP32 (masterKey, xkKey)
import Simplex.Messaging.Crypto.BIP39 (EntropyStrength (..), WalletEntropy, entropySeed, mkEntropy, randomEntropy, unEntropy)
import Simplex.Messaging.Crypto.BIP44 (CoinType (..), bip44Path, mkAccountIndex)
import Simplex.Messaging.Crypto.Secp256k1 (Secp256k1PrivateKey)
import Simplex.Messaging.Eth.Address (Address, deriveAddress)
import Simplex.Messaging.Util (eitherToMaybe)

newtype NameOwnerCode = NameOwnerCode WalletEntropy
  deriving (Eq, Show)

data NameCodeWallet = NameCodeWallet
  { codeKey :: Secp256k1PrivateKey,
    codeAddress :: Address,
    codeSeed :: BA.ScrubbedBytes
  }

ownerCodeLength :: Int
ownerCodeLength = 30

ownerChecksumBits :: Int
ownerChecksumBits = 22

alphabet :: String
alphabet = "0123456789ABCDEFGHJKMNPQRSTVWXYZ"

randomNameOwnerCode :: TVar ChaChaDRG -> IO NameOwnerCode
randomNameOwnerCode drg = NameOwnerCode <$> atomically (randomEntropy ES128 drg)

parseNameOwnerCode :: Text -> Maybe NameOwnerCode
parseNameOwnerCode t = do
  body <- T.stripPrefix "SN" $ T.toUpper $ T.filter isAlphaNum t
  guard $ T.length body == ownerCodeLength
  vs <- mapM charValue $ T.unpack body
  let (payload, checksum) = foldl' (\acc v -> acc * 32 + toInteger v) 0 vs `divMod` (2 ^ ownerChecksumBits)
  guard $ checksum == ownerChecksum payload
  NameOwnerCode <$> eitherToMaybe (mkEntropy $ i2ospOf_ 16 payload)
  where
    charValue c = case toUpper c of
      'I' -> Just 1
      'L' -> Just 1
      'O' -> Just 0
      u -> elemIndex u alphabet

formatNameOwnerCode :: NameOwnerCode -> Text
formatNameOwnerCode (NameOwnerCode e) = T.intercalate "-" $ "SN" : T.chunksOf 5 (T.pack $ map (alphabet !!) values)
  where
    payload = os2ip $ unEntropy e
    n = payload * 2 ^ ownerChecksumBits + ownerChecksum payload
    values = reverse $ take ownerCodeLength $ map (fromInteger . (`mod` 32)) $ iterate (`div` 32) n

nameOwnerCodeEntropy :: NameOwnerCode -> WalletEntropy
nameOwnerCodeEntropy (NameOwnerCode e) = e

ownerChecksum :: Integer -> Integer
ownerChecksum = (`shiftR` (256 - ownerChecksumBits)) . os2ip . C.sha256Hash . i2ospOf_ 16

nameCodeWallet :: TVar ChaChaDRG -> NameOwnerCode -> IO (Either String NameCodeWallet)
nameCodeWallet g code = case masterKey codeSeed of
  Left e -> pure $ Left e
  Right master -> case mkAccountIndex 0 of
    Left e -> pure $ Left e
    Right account -> fmap (\(xk, codeAddress) -> NameCodeWallet {codeKey = xkKey xk, codeAddress, codeSeed}) <$> deriveAddress g master (bip44Path Ethereum account)
  where
    codeSeed = entropySeed (nameOwnerCodeEntropy code) ""
