{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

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

import Control.Applicative ((<|>))
import Control.Monad (unless)
import Data.Aeson (FromJSON)
import qualified Data.Aeson.TH as JQ
import qualified Data.Attoparsec.ByteString.Char8 as A
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAlphaNum, isAscii)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Data.Time.Clock (UTCTime, addUTCTime)
import Data.Word (Word64)
import Simplex.Chat.Badges.Code (NameLength, nameLengthInt)
import Simplex.Messaging.Agent.Store.DB (FromField (..), ToField (..), fromTextField_)
import Simplex.Messaging.Crypto (keccak256, sha256Hash)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.Secp256k1 (RecoverableSignature)
import Simplex.Messaging.Encoding (EncList (..), Encoding (..), Large (..), buildBytes)
import Simplex.Messaging.Encoding.String (StrEncoding (..), StrJSON (..), TextEncoding (..))
import Simplex.Messaging.Eth.Address (Address, recoverAddress, unAddress)
import Simplex.Messaging.Parsers (defaultJSON)
import Simplex.Messaging.SimplexName (LabelHash (..))
import Simplex.Messaging.SystemTime (RoundedSystemTime (..), SystemSeconds, roundedToUTCTime)
import Simplex.Messaging.Util (eitherToMaybe, tshow, (<$?>))
import StoreService.Names.Abi (abiWordSize, hex, lowerHexP, parseText)
import StoreService.Names.Chain (Hex32 (..))
import StoreService.Names.Phases (RegistrationId (..))
import StoreService.Names.Registration (Commitment, CommunityName, TermsHash)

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

-- | The hash of the terms an order agreed to, the community terms for a name the policy lists.
data AgreedTerms = AgreedTerms {communityName :: CommunityName, termsHash :: TermsHash}
  deriving (Eq, Show)

-- | As the order signs it: the hash in 64 lowercase hex digits, after communityTermsPrefix for the community terms.
instance TextEncoding AgreedTerms where
  textEncode AgreedTerms {communityName, termsHash} = (if communityName then communityTermsPrefix else "") <> T.drop 2 (decodeLatin1 . buildBytes $ strEncode termsHash)
  textDecode = eitherToMaybe . parseText (AgreedTerms <$> (True <$ A.string (encodeUtf8 communityTermsPrefix) <|> pure False) <*> (Hex32 <$> lowerHexP abiWordSize))

instance FromField AgreedTerms where fromField = fromTextField_ textDecode

instance ToField AgreedTerms where toField = toField . textEncode

communityTermsPrefix :: Text
communityTermsPrefix = "community/"

parseSignature :: Text -> Either String RecoverableSignature
parseSignature = strDecode . encodeUtf8
{-# INLINE parseSignature #-}

-- | EIP-191 @personal_sign@ digest.
personalDigest :: ByteString -> ByteString
personalDigest msg = keccak256 $ "\x19\&Ethereum Signed Message:\n" <> BC.pack (show $ B.length msg) <> msg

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
    hexText = decodeLatin1 . buildBytes . strEncode

parseChecksumAddress :: Text -> Either AddressError Address
parseChecksumAddress t = do
  a <- parseAnyCaseAddress t
  unless (decodeLatin1 (buildBytes $ strEncode a) == t) $ Left ADChecksum
  pure a

parseAnyCaseAddress :: Text -> Either AddressError Address
parseAnyCaseAddress t
  | "0x" `T.isPrefixOf` t = first (const ADFormat) $ strDecode $ encodeUtf8 $ T.toLower t
  | otherwise = Left ADFormat

data NameCommandTag
  = NCTOrder
  | NCTCodeOrder
  | NCTFind
  | NCTRead
  | NCTSelectName
  | NCTReveal
  | NCTRetry
  | NCTCancel
  | NCTUnknown Text
  deriving (Eq, Show)

instance TextEncoding NameCommandTag where
  textEncode = \case
    NCTOrder -> "order"
    NCTCodeOrder -> "codeOrder"
    NCTFind -> "find"
    NCTRead -> "read"
    NCTSelectName -> "selectName"
    NCTReveal -> "reveal"
    NCTRetry -> "retry"
    NCTCancel -> "cancel"
    NCTUnknown t -> t
  textDecode = \case
    "order" -> Just NCTOrder
    "codeOrder" -> Just NCTCodeOrder
    "find" -> Just NCTFind
    "read" -> Just NCTRead
    "selectName" -> Just NCTSelectName
    "reveal" -> Just NCTReveal
    "retry" -> Just NCTRetry
    "cancel" -> Just NCTCancel
    t
      | not (T.null t) && T.all (\c -> isAscii c && isAlphaNum c) t -> Just $ NCTUnknown t
      | otherwise -> Nothing

instance Encoding NameCommandTag where
  smpEncode = smpEncode . textEncode
  smpP = maybe (fail "bad command tag") pure . textDecode =<< smpP

data RequestKeyBinding = RequestKeyBinding
  { owner :: Address,
    key :: C.PublicKeyEd25519,
    keyScope :: [NameCommandTag],
    expires :: SystemSeconds,
    signature :: RecoverableSignature
  }
  deriving (FromJSON) via (StrJSON "RequestKeyBinding" RequestKeyBinding)

instance Encoding RequestKeyBinding where
  smpEncode RequestKeyBinding {owner, key, keyScope, expires, signature} = smpEncode (owner, key, EncList keyScope, roundedSeconds expires, signature)
  smpP = do
    (owner, key, EncList keyScope, expires, signature) <- smpP
    pure RequestKeyBinding {owner, key, keyScope, expires = RoundedSystemTime expires, signature}

instance StrEncoding RequestKeyBinding where
  strEncode = strEncode . buildBytes . smpEncode
  strP = smpDecode <$?> strP

maxBindingSeconds :: Integer
maxBindingSeconds = 86400

checkBinding :: UTCTime -> NameCommandTag -> RequestKeyBinding -> IO (Either Text Address)
checkBinding now tag RequestKeyBinding {owner, key, keyScope, expires, signature}
  | expiresAt <= now = pure $ Left "the binding expired"
  | expiresAt > addUTCTime (fromInteger maxBindingSeconds) now = pure $ Left "the binding expires too far ahead"
  | not (null keyScope || tag `elem` keyScope) = pure $ Left "the binding's scope excludes the command"
  | otherwise =
      recoverAddress signature (personalDigest . buildBytes $ "SimpleX names binding" <> smpEncode (owner, key, EncList keyScope, roundedSeconds expires)) >>= \case
        Right signer | signer == owner -> pure $ Right owner
        _ -> pure $ Left "the binding is not signed by its owner"
  where
    expiresAt = roundedToUTCTime expires

requestMessage :: ByteString -> ByteString -> ByteString -> ByteString
requestMessage session path body = buildBytes $ "SimpleX names request" <> smpEncode (session, "POST" :: ByteString, path, Large body)

$(JQ.deriveJSON defaultJSON ''AgreedTerms)
