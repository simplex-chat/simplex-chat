{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module StoreService.Names.Signatures
  ( AddressError (..),
    OrderFields (..),
    AgreedTerms (..),
    Secp256k1Key (..),
    RequestKey (..),
    NameCommandTag (..),
    RequestKeyBinding (..),
    NameRequest (..),
    communityTermsPrefix,
    parseSignature,
    personalDigest,
    maxBindingSeconds,
    bindingMessage,
    requestDigest,
    verifyBinding,
    parseChecksumAddress,
    parseAnyCaseAddress,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import qualified Data.Aeson as J
import qualified Data.Aeson.TH as JQ
import qualified Data.Attoparsec.ByteString.Char8 as A
import Data.Bifunctor (first)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as LB
import Data.Char (isAlphaNum, isAscii)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime)
import Data.Word (Word64)
import Simplex.Chat.Badges.Code (NameLength)
import Simplex.Messaging.Agent.Store.DB (FromField (..), ToField (..), fromTextField_)
import Simplex.Messaging.Crypto (keccak256, sha256Hash)
import Simplex.Messaging.Crypto.Secp256k1 (PubKeyFormat (..), RecoverableSignature, recoverPublicKey, serializePublicKey)
import Simplex.Messaging.Encoding.String (StrEncoding (..), TextEncoding (..), strParseJSON, strToJSON, textParseJSON, textToJSON)
import Simplex.Messaging.Eth.Address (Address, recoverAddress)
import Simplex.Messaging.Parsers (defaultJSON, dropPrefix, taggedObjectJSON)
import Simplex.Messaging.SimplexName (LabelHash (..))
import Simplex.Messaging.SystemTime (RoundedSystemTime (..), SystemSeconds, roundedToUTCTime)
import Simplex.Messaging.Util (eitherToMaybe)
import StoreService.Names.Abi (abiWordSize, hex, lowerHexP, parseText)
import StoreService.Names.Chain (Hex32 (..))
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
  textEncode AgreedTerms {communityName, termsHash} = (if communityName then communityTermsPrefix else "") <> T.drop 2 (decodeLatin1 $ strEncode termsHash)
  textDecode = eitherToMaybe . parseText (AgreedTerms <$> (True <$ A.string (encodeUtf8 communityTermsPrefix) <|> pure False) <*> (Hex32 <$> lowerHexP abiWordSize))

instance FromField AgreedTerms where fromField = fromTextField_ textDecode

instance ToField AgreedTerms where toField = toField . textEncode

communityTermsPrefix :: Text
communityTermsPrefix = "community/"

newtype Secp256k1Key = Secp256k1Key ByteString
  deriving (Eq, Show)

instance StrEncoding Secp256k1Key where
  strEncode (Secp256k1Key k) = encodeUtf8 $ hex k
  strP = do
    k <- A.string "0x" *> lowerHexP compressedKeySize
    unless (B.head k `elem` [2, 3]) $ fail "key: not a compressed secp256k1 key"
    pure $ Secp256k1Key k

instance J.FromJSON Secp256k1Key where parseJSON = strParseJSON "Secp256k1Key"

instance J.ToJSON Secp256k1Key where toJSON = strToJSON

compressedKeySize :: Int
compressedKeySize = 33

data RequestKey = RKSecp256k1 {publicKey :: Secp256k1Key}
  deriving (Eq, Show)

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
      | T.all isAsciiAlphaNum t && not (T.null t) -> Just $ NCTUnknown t
      | otherwise -> Nothing
    where
      isAsciiAlphaNum c = isAscii c && isAlphaNum c

instance J.FromJSON NameCommandTag where parseJSON = textParseJSON "NameCommandTag"

instance J.ToJSON NameCommandTag where toJSON = textToJSON

data RequestKeyBinding = RequestKeyBinding
  { owner :: Address,
    key :: RequestKey,
    keyScope :: [NameCommandTag],
    expires :: SystemSeconds,
    signature :: RecoverableSignature
  }
  deriving (Show)

data NameRequest c = NameRequest {binding :: RequestKeyBinding, command :: c}

parseSignature :: Text -> Either String RecoverableSignature
parseSignature = strDecode . encodeUtf8
{-# INLINE parseSignature #-}

maxBindingSeconds :: NominalDiffTime
maxBindingSeconds = 86400

-- | EIP-191 @personal_sign@ digest.
personalDigest :: ByteString -> ByteString
personalDigest msg = keccak256 $ "\x19\&Ethereum Signed Message:\n" <> BC.pack (show $ B.length msg) <> msg

bindingMessage :: RequestKey -> [NameCommandTag] -> SystemSeconds -> ByteString
bindingMessage (RKSecp256k1 k) scope expires =
  B.intercalate " " ["simplex.domains request key secp256k1", strEncode k, scopeWord, BC.pack $ show $ roundedSeconds expires]
  where
    scopeWord = if null scope then "*" else B.intercalate "," $ map (encodeUtf8 . textEncode) scope

requestDigest :: ByteString -> ByteString -> ByteString -> LB.ByteString -> ByteString
requestDigest session method path body =
  sha256Hash $ B.intercalate "\n" ["SimpleX names request v1", session, method, path, convertToBase Base16 $ sha256Hash $ LB.toStrict body]

verifyBinding :: UTCTime -> NameCommandTag -> RecoverableSignature -> ByteString -> RequestKeyBinding -> IO (Either String Address)
verifyBinding now tag requestSignature digest RequestKeyBinding {owner, key = key@(RKSecp256k1 (Secp256k1Key k)), keyScope, expires, signature} = runExceptT $ do
  let expiry = roundedToUTCTime expires
  when (expiry <= now) $ throwError "the binding expired"
  when (expiry > addUTCTime maxBindingSeconds now) $ throwError "the binding expires more than a day ahead"
  unless (null keyScope || tag `elem` keyScope) $ throwError "the binding's scope does not allow the command"
  signer <- ExceptT $ recoverAddress signature $ personalDigest $ bindingMessage key keyScope expires
  unless (signer == owner) $ throwError "the binding is not signed by its owner"
  signedBy <- ExceptT (recoverPublicKey requestSignature digest) >>= ExceptT . fmap Right . serializePublicKey Compressed
  unless (signedBy == k) $ throwError "the request is not signed by the binding's key"
  pure owner

parseChecksumAddress :: Text -> Either AddressError Address
parseChecksumAddress t = do
  a <- parseAnyCaseAddress t
  unless (decodeLatin1 (strEncode a) == t) $ Left ADChecksum
  pure a

parseAnyCaseAddress :: Text -> Either AddressError Address
parseAnyCaseAddress t
  | "0x" `T.isPrefixOf` t = first (const ADFormat) $ strDecode $ encodeUtf8 $ T.toLower t
  | otherwise = Left ADFormat

$(JQ.deriveJSON defaultJSON ''AgreedTerms)

$(JQ.deriveJSON (taggedObjectJSON $ dropPrefix "RK") ''RequestKey)

$(JQ.deriveJSON defaultJSON ''RequestKeyBinding)

$(JQ.deriveFromJSON defaultJSON ''NameRequest)
