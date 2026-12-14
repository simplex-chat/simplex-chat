{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

module Simplex.Chat.Names.Abi
  ( AbiValue (..),
    AbiError (..),
    Hex32 (..),
    TxHash (..),
    abiWordSize,
    abiTuple,
    abiBytes,
    abiArray,
    uint256,
    addressWord,
    selector,
    hex,
    lowerHexP,
    parseText,
    decodeUint256,
    decodeWord64,
    decodeSeconds,
    decodeAddress,
    decodeBool,
    decodeBytes32,
    decodeBytes,
    decodeString,
    decodeLabels,
  )
where

import Control.Monad (unless)
import Crypto.Number.Serialize (i2ospOf_, os2ip)
import qualified Data.Aeson as J
import qualified Data.Attoparsec.ByteString.Char8 as A
import Data.Bifunctor (first)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Char (isDigit)
import Data.List (mapAccumL)
import Data.Text (Text)
import Data.Text.Encoding (decodeLatin1, decodeUtf8', encodeUtf8)
import Data.Word (Word64)
import Simplex.Messaging.Agent.Store.DB (Binary (..), FromField (..), ToField (..), blobFieldDecoder)
import Simplex.Messaging.Crypto (keccak256)
import Simplex.Messaging.Encoding (Encoding (..))
import Simplex.Messaging.Encoding.String (StrEncoding (..), StrJSON (..))
import Simplex.Messaging.Eth.Address (Address, unAddress)
import Simplex.Messaging.Parsers (parseAll)
import Simplex.Messaging.SystemTime (RoundedSystemTime (..), SystemSeconds)

-- | A 32-byte value whose text form is 0x and 64 lowercase hex digits, stored as its bytes.
newtype Hex32 = Hex32 {unHex32 :: ByteString}
  deriving (Eq, Ord, Show)
  deriving (J.ToJSON, J.FromJSON) via (StrJSON "Hex32" Hex32)

instance StrEncoding Hex32 where
  strEncode (Hex32 b) = "0x" <> convertToBase Base16 b
  strP = Hex32 <$> (A.string "0x" *> lowerHexP abiWordSize)

instance FromField Hex32 where fromField = blobFieldDecoder hex32

instance ToField Hex32 where toField (Hex32 b) = toField (Binary b)

hex32 :: ByteString -> Either String Hex32
hex32 b
  | B.length b == abiWordSize = Right $ Hex32 b
  | otherwise = Left "not 32 bytes"

newtype TxHash = TxHash Hex32
  deriving (Eq, Show)
  deriving newtype (StrEncoding, J.ToJSON, J.FromJSON, FromField, ToField)

data AbiValue = Static ByteString | Dynamic ByteString

data AbiError
  = AEShort
  | AEOffset
  | AENotAddress
  | AENotBool
  | AENotUtf8
  | AERange
  deriving (Eq, Show)

abiWordSize :: Int
abiWordSize = 32

addressPadding :: Int
addressPadding = 12

abiTuple :: [AbiValue] -> ByteString
abiTuple values = B.concat heads <> B.concat [tl | Dynamic tl <- values]
  where
    heads = snd $ mapAccumL encodeHead (abiWordSize * length values) values
    encodeHead offset = \case
      Static w -> (offset, w)
      Dynamic tl -> (offset + B.length tl, uint256 offset)

abiBytes :: ByteString -> ByteString
abiBytes bs = uint256 (B.length bs) <> bs <> B.replicate (negate (B.length bs) `mod` abiWordSize) 0

abiArray :: [ByteString] -> ByteString
abiArray items = uint256 (length items) <> abiTuple (map Dynamic items)

uint256 :: Integral a => a -> ByteString
uint256 = i2ospOf_ abiWordSize . toInteger
{-# INLINE uint256 #-}

addressWord :: Address -> ByteString
addressWord a = B.replicate addressPadding 0 <> unAddress a

selector :: ByteString -> ByteString
selector = B.take 4 . keccak256
{-# INLINE selector #-}

-- | Data of any length as JSON-RPC takes it.
hex :: ByteString -> Text
hex bs = "0x" <> decodeLatin1 (convertToBase Base16 bs)

lowerHexP :: Int -> A.Parser ByteString
lowerHexP n = A.count (2 * n) (A.satisfy lowerHexDigit) >>= either fail pure . convertFromBase Base16 . BC.pack
  where
    lowerHexDigit c = isDigit c || (c >= 'a' && c <= 'f')

parseText :: A.Parser a -> Text -> Either String a
parseText p = parseAll p . encodeUtf8
{-# INLINE parseText #-}

decodeUint256 :: ByteString -> Either AbiError Integer
decodeUint256 = uintAt 0
{-# INLINE decodeUint256 #-}

decodeWord64 :: ByteString -> Either AbiError Word64
decodeWord64 = decodeBounded
{-# INLINE decodeWord64 #-}

decodeSeconds :: ByteString -> Either AbiError SystemSeconds
decodeSeconds = fmap RoundedSystemTime . decodeBounded
{-# INLINE decodeSeconds #-}

decodeBounded :: forall a. (Integral a, Bounded a) => ByteString -> Either AbiError a
decodeBounded ret = do
  n <- decodeUint256 ret
  if n <= toInteger (maxBound :: a) then Right (fromInteger n) else Left AERange

decodeAddress :: ByteString -> Either AbiError Address
decodeAddress ret = do
  (padding, a) <- B.splitAt addressPadding <$> wordAt 0 ret
  unless (B.all (== 0) padding) $ Left AENotAddress
  first (const AENotAddress) $ smpDecode a

decodeBool :: ByteString -> Either AbiError Bool
decodeBool ret =
  uintAt 0 ret >>= \case
    0 -> Right False
    1 -> Right True
    _ -> Left AENotBool

decodeBytes32 :: ByteString -> Either AbiError ByteString
decodeBytes32 = wordAt 0
{-# INLINE decodeBytes32 #-}

decodeBytes :: ByteString -> Either AbiError ByteString
decodeBytes ret = offsetAt 0 ret >>= bytesAt ret
{-# INLINE decodeBytes #-}

decodeString :: ByteString -> Either AbiError Text
decodeString ret = decodeBytes ret >>= first (const AENotUtf8) . decodeUtf8'
{-# INLINE decodeString #-}

-- | A return of a bytes32[] and a string[] of the same length, paired.
decodeLabels :: ByteString -> Either AbiError [(ByteString, Text)]
decodeLabels ret = do
  (hashCount, hashesStart) <- offsetAt 0 ret >>= arrayAt
  (labelCount, labelsStart) <- offsetAt abiWordSize ret >>= arrayAt
  unless (hashCount == labelCount) $ Left AEOffset
  hashes <- mapM (\i -> wordAt (hashesStart + i * abiWordSize) ret) [0 .. hashCount - 1]
  labels <- mapM (\i -> offsetAt (labelsStart + i * abiWordSize) ret >>= bytesAt ret . (labelsStart +) >>= first (const AENotUtf8) . decodeUtf8') [0 .. labelCount - 1]
  pure $ zip hashes labels
  where
    arrayAt o = (,o + abiWordSize) <$> offsetAt o ret

wordAt :: Int -> ByteString -> Either AbiError ByteString
wordAt o ret
  | o + abiWordSize <= B.length ret = Right $ B.take abiWordSize $ B.drop o ret
  | otherwise = Left AEShort

uintAt :: Int -> ByteString -> Either AbiError Integer
uintAt o ret = os2ip <$> wordAt o ret
{-# INLINE uintAt #-}

-- an offset or a length, never more than the data's size, so it fits an Int
offsetAt :: Int -> ByteString -> Either AbiError Int
offsetAt o ret = do
  n <- uintAt o ret
  if n <= toInteger (B.length ret) then Right (fromInteger n) else Left AEOffset

bytesAt :: ByteString -> Int -> Either AbiError ByteString
bytesAt ret o = do
  n <- offsetAt o ret
  let start = o + abiWordSize
  if start + n <= B.length ret then Right $ B.take n $ B.drop start ret else Left AEShort
