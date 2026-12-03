{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module StoreService.Names.Signatures
  ( AddressError (..),
    OrderFields (..),
    AgreedTerms (..),
    communityTermsPrefix,
    parseSignature,
    personalDigest,
    orderMessage,
    findMessage,
    selectionMessage,
    parseChecksumAddress,
    parseAnyCaseAddress,
    NameCommandTag (..),
    RequestKeyBinding (..),
    checkBinding,
    requestMessage,
  )
where

import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Data.Time.Clock (UTCTime, addUTCTime)
import Data.Word (Word64)
import Simplex.Chat.Badges.Code (NameLength, nameLengthInt)
import Simplex.Chat.Names.Abi (Hex32 (..), hex)
import Simplex.Chat.Names.Registration (Commitment)
import Simplex.Chat.Names.Service (AgreedTerms (..), NameCommandTag (..), RegistrationId (..), RequestKeyBinding (..), bindingMessage, communityTermsPrefix, personalDigest)
import Simplex.Messaging.Crypto (sha256Hash)
import Simplex.Messaging.Crypto.Secp256k1 (RecoverableSignature)
import Simplex.Messaging.Encoding (Encoding (..), Large (..))
import Simplex.Messaging.Encoding.String (StrEncoding (..), TextEncoding (..))
import Simplex.Messaging.Eth.Address (Address, recoverAddress, unAddress)
import Simplex.Messaging.SimplexName (LabelHash (..))
import Simplex.Messaging.SystemTime (roundedToUTCTime)
import Simplex.Messaging.Util (tshow)

data AddressError
  = ADFormat
  | ADChecksum
  deriving (Eq, Show)

-- | The fields an owner signs in an order and in the selection of a name for it, with the terms the owner agreed to for that name.
data OrderFields = OrderFields
  { ofLabelHash :: LabelHash,
    ofLength :: NameLength,
    ofDuration :: Word64,
    ofCommitment :: Commitment,
    ofSealed :: Text,
    ofAgreedTerms :: AgreedTerms
  }
  deriving (Eq)

parseSignature :: Text -> Either String RecoverableSignature
parseSignature = strDecode . encodeUtf8
{-# INLINE parseSignature #-}

orderMessage :: OrderFields -> Word64 -> ByteString
orderMessage order timestamp = message $ ["order"] <> orderWords order <> [tshow timestamp]

findMessage :: Address -> Word64 -> ByteString
findMessage owner timestamp = message ["find", hex $ unAddress owner, tshow timestamp]
{-# INLINE findMessage #-}

selectionMessage :: RegistrationId -> OrderFields -> Word64 -> ByteString
selectionMessage (RegistrationId rid) order timestamp = message $ ["name", rid] <> orderWords order <> [tshow timestamp]

message :: [Text] -> ByteString
message = encodeUtf8 . T.unwords . ("simplex.domains" :)
{-# INLINE message #-}

orderWords :: OrderFields -> [Text]
orderWords OrderFields {ofLabelHash = LabelHash lh, ofLength, ofDuration, ofCommitment, ofSealed, ofAgreedTerms} =
  [hexText $ Hex32 lh, tshow (nameLengthInt ofLength), tshow ofDuration, hexText ofCommitment, hexText $ Hex32 $ sha256Hash $ encodeUtf8 ofSealed, textEncode ofAgreedTerms]
  where
    hexText = decodeLatin1 . strEncode

parseChecksumAddress :: Text -> Either AddressError Address
parseChecksumAddress t = do
  a <- parseAnyCaseAddress t
  unless (decodeLatin1 (strEncode a) == t) $ Left ADChecksum
  pure a

parseAnyCaseAddress :: Text -> Either AddressError Address
parseAnyCaseAddress t
  | "0x" `T.isPrefixOf` t = first (const ADFormat) $ strDecode $ encodeUtf8 $ T.toLower t
  | otherwise = Left ADFormat

maxBindingSeconds :: Integer
maxBindingSeconds = 86400

checkBinding :: UTCTime -> NameCommandTag -> RequestKeyBinding -> IO (Either Text Address)
checkBinding now tag RequestKeyBinding {owner, key, keyScope, expires, signature}
  | expiresAt <= now = pure $ Left "the binding expired"
  | expiresAt > addUTCTime (fromInteger maxBindingSeconds) now = pure $ Left "the binding expires too far ahead"
  | not (null keyScope || tag `elem` keyScope) = pure $ Left "the binding's scope excludes the command"
  | otherwise =
      recoverAddress signature (personalDigest $ bindingMessage owner key keyScope expires) >>= \case
        Right signer | signer == owner -> pure $ Right owner
        _ -> pure $ Left "the binding is not signed by its owner"
  where
    expiresAt = roundedToUTCTime expires

requestMessage :: ByteString -> ByteString -> ByteString -> ByteString
requestMessage session path body = "SimpleX names request" <> smpEncode (session, "POST" :: ByteString, path, Large body)
