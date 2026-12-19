{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Simplex.Chat.Names.Service
  ( RegistrationId (..),
    AgreedTerms (..),
    communityTermsPrefix,
    personalDigest,
    NameCommandTag (..),
    RequestKeyBinding (..),
    bindingMessage,
    SentFields (..),
    RevealRequest (..),
    RevealLinks (..),
    NameRequest (..),
    NameCommand (..),
    CodeState (..),
    FailReason (..),
    InvoiceClose (..),
    LateWait (..),
    Community (..),
    TermsLink (..),
    AcceptanceAsked (..),
    PaidWith (..),
    BalanceView (..),
    PhaseView (..),
    Signing (..),
    ToSign (..),
    RegistrationView (..),
    NamePhase (..),
    FoundOrder (..),
    NameRefusal (..),
    NamesDeployment (..),
    NameDisputeDays (..),
    maxTermsBytes,
    MoveToSign (..),
    ChainIntent (..),
    NameMove (..),
    NameMoveStage (..),
    NameMoveView (..),
  )
where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson as J
import qualified Data.Aeson.TH as JQ
import qualified Data.Aeson.Types as JT
import qualified Data.Attoparsec.ByteString.Char8 as A
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAlphaNum, isAscii)
import Data.Int (Int64)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Data.Time.Clock (UTCTime)
import Data.Word (Word32, Word64)
import Simplex.Chat.Names.Abi (Hex32 (..), TxHash, abiWordSize, lowerHexP, parseText)
import Simplex.Chat.Names.Registration (Commitment, CommunityName, DisputeDays, LinkKind, TermsAcceptance, TermsHash)
import Simplex.Chat.PaymentService.Types (InvoiceId, InvoiceStatus, ServicePaymentMethod)
import Simplex.Messaging.Agent.Store.DB (FromField (..), ToField (..), fromTextField_)
import Simplex.Messaging.Crypto (keccak256)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.Secp256k1 (RecoverableSignature)
import Simplex.Messaging.Encoding (EncList (..), Encoding (..))
import Simplex.Messaging.Encoding.String (StrEncoding (..), StrJSON (..), TextEncoding (..), textToEncoding, textToJSON)
import Simplex.Messaging.Eth.Address (Address)
import Simplex.Messaging.Names.Record (USDCents)
import Simplex.Messaging.Parsers (defaultJSON, dropPrefix, enumJSON, taggedObjectJSON)
import Simplex.Messaging.SimplexName (SimplexTLD)
import Simplex.Messaging.SystemTime (RoundedSystemTime (..), SystemSeconds)
import Simplex.Messaging.Util (eitherToMaybe, (<$?>))

newtype RegistrationId = RegistrationId Text
  deriving (Eq, Ord, Show)
  deriving newtype (J.ToJSON)

instance J.FromJSON RegistrationId where
  parseJSON = J.withText "RegistrationId" $ \t ->
    if not (T.null t) && T.length t <= 64 && T.all (\c -> isAscii c && (isAlphaNum c || c == '_' || c == '-')) t
      then pure $ RegistrationId t
      else fail "bad registration id"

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

-- | EIP-191 @personal_sign@ digest.
personalDigest :: ByteString -> ByteString
personalDigest msg = keccak256 $ "\x19\&Ethereum Signed Message:\n" <> BC.pack (show $ B.length msg) <> msg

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
  deriving (FromJSON, ToJSON) via (StrJSON "RequestKeyBinding" RequestKeyBinding)

instance Encoding RequestKeyBinding where
  smpEncode RequestKeyBinding {owner, key, keyScope, expires, signature} = smpEncode (owner, key, EncList keyScope, roundedSeconds expires, signature)
  smpP = do
    (owner, key, EncList keyScope, expires, signature) <- smpP
    pure RequestKeyBinding {owner, key, keyScope, expires = RoundedSystemTime expires, signature}

instance StrEncoding RequestKeyBinding where
  strEncode = strEncode . smpEncode
  strP = smpDecode <$?> strP

bindingMessage :: Address -> C.PublicKeyEd25519 -> [NameCommandTag] -> SystemSeconds -> ByteString
bindingMessage owner key keyScope expires = "SimpleX names binding" <> smpEncode (owner, key, EncList keyScope, roundedSeconds expires)

withUnknown :: String -> (Text -> J.Object -> a) -> (J.Value -> JT.Parser a) -> J.Value -> JT.Parser a
withUnknown name unknown known v = case v of
  J.Object j -> known v <|> (unknown . unknownText <$> j J..: "type" <*> pure j)
  _ -> JT.prependFailure ("bad " <> name <> ", ") (JT.typeMismatch "Object" v)

unknownText :: Text -> Text
unknownText t = case T.filter (\c -> isAscii c && (isAlphaNum c || c == '_')) (T.take 32 t) of
  "" -> "unknown"
  t' -> t'

unknownState :: TextEncoding a => (Text -> a) -> Text -> a
unknownState unknown t = case textDecode t of
  Just state -> state
  Nothing
    | isJust (textDecode t' `asTypeOf` Just (unknown t')) -> unknown "unknown"
    | otherwise -> unknown t'
  where
    t' = unknownText t

data SentFields = SentFields
  { sfLabelHash :: Hex32,
    sfLength :: Int,
    sfDuration :: Word64,
    sfCommitment :: Commitment,
    sfSealed :: Text,
    sfTerms :: AgreedTerms
  }

data RevealRequest = RevealRequest
  { label :: Text,
    signature :: RecoverableSignature,
    secret :: Hex32,
    records :: RevealLinks,
    nonce :: Word64,
    deadline :: SystemSeconds,
    acceptance :: TermsAcceptance
  }

data RevealLinks = RevealLinks {contact :: Maybe Text, channel :: Maybe Text}

data NameRequest = NameRequest
  { binding :: RequestKeyBinding,
    command :: NameCommand
  }

data NameCommand
  = NCOrder {order :: SentFields, method :: ServicePaymentMethod, price :: Word32, reveal :: RevealRequest}
  | NCCodeOrder {order :: SentFields, code :: Text, reveal :: RevealRequest}
  | NCFind
  | NCReadRegistration {registrationId :: RegistrationId, seenVersion :: Maybe Int64}
  | NCReadInvoice {invoiceId :: InvoiceId, wait :: Maybe InvoiceStatus, seenVersion :: Maybe Int64, seenPaid :: Maybe Text, seenFull :: Maybe Bool}
  | NCSelectName {registrationId :: RegistrationId, order :: SentFields, reveal :: RevealRequest}
  | NCReveal {registrationId :: RegistrationId, reveal :: RevealRequest}
  | NCRetry {registrationId :: RegistrationId}
  | NCCancel {invoiceId :: InvoiceId}

data CodeState = CSUnused | CSReserved | CSUsed | CSRevoked | CSExpired | CSUnpaid | CSUnknown Text
  deriving (Eq, Show)

instance TextEncoding CodeState where
  textEncode = \case
    CSUnused -> "unused"
    CSReserved -> "reserved"
    CSUsed -> "used"
    CSRevoked -> "revoked"
    CSExpired -> "expired"
    CSUnpaid -> "unpaid"
    CSUnknown t -> t
  textDecode = \case
    "unused" -> Just CSUnused
    "reserved" -> Just CSReserved
    "used" -> Just CSUsed
    "revoked" -> Just CSRevoked
    "expired" -> Just CSExpired
    "unpaid" -> Just CSUnpaid
    _ -> Nothing

instance ToJSON CodeState where
  toJSON = textToJSON
  toEncoding = textToEncoding

instance FromJSON CodeState where
  parseJSON = J.withText "CodeState" $ pure . unknownState CSUnknown

data FailReason = FRRegistryRefused | FRSignatureRefused | FRMonthEnded | FRUnread
  deriving (Eq, Show, Enum, Bounded)

instance TextEncoding FailReason where
  textEncode = \case
    FRRegistryRefused -> "registry_refused"
    FRSignatureRefused -> "signature_refused"
    FRMonthEnded -> "month_ended"
    FRUnread -> "unread"
  textDecode = \case
    "registry_refused" -> Just FRRegistryRefused
    "signature_refused" -> Just FRSignatureRefused
    "month_ended" -> Just FRMonthEnded
    "unread" -> Just FRUnread
    _ -> Nothing

instance FromField FailReason where fromField = fromTextField_ textDecode

instance ToField FailReason where toField = toField . textEncode

data InvoiceClose = ICExpired | ICCancelled | ICReversed
  deriving (Eq, Show, Enum, Bounded)

instance TextEncoding InvoiceClose where
  textEncode = \case
    ICExpired -> "expired"
    ICCancelled -> "cancelled"
    ICReversed -> "reversed"
  textDecode = \case
    "expired" -> Just ICExpired
    "cancelled" -> Just ICCancelled
    "reversed" -> Just ICReversed
    _ -> Nothing

instance FromField InvoiceClose where fromField = fromTextField_ textDecode

instance ToField InvoiceClose where toField = toField . textEncode

-- | What a closed order's late money waits on, for the view: confirmation, the credit, or support.
data LateWait = LWConfirming | LWCrediting | LWSupport | LWUnknown Text
  deriving (Eq, Show)

instance TextEncoding LateWait where
  textEncode = \case
    LWConfirming -> "confirming"
    LWCrediting -> "crediting"
    LWSupport -> "support"
    LWUnknown t -> t
  textDecode = \case
    "confirming" -> Just LWConfirming
    "crediting" -> Just LWCrediting
    "support" -> Just LWSupport
    _ -> Nothing

instance ToJSON LateWait where toJSON = textToJSON

instance FromJSON LateWait where
  parseJSON = J.withText "LateWait" $ pure . unknownState LWUnknown

data Community = Community {for :: Maybe Text, years :: Int}
  deriving (Eq, Show)

data TermsLink = TermsLink {link :: Text, hash :: TermsHash}
  deriving (Eq, Show)

-- | What the page signs to accept the terms of the name's kind.
data AcceptanceAsked = AcceptanceAsked {community :: CommunityName, policy :: Address, termsHash :: TermsHash, nonce :: Word64}
  deriving (Eq, Show)

data PaidWith
  = PWInvoice {method :: Text}
  | PWCode
  | PWUnknown {tag :: Text, json :: J.Object}
  deriving (Eq, Show)

data BalanceView = BalanceView {amount :: USDCents, refunded :: USDCents}
  deriving (Eq, Show)

data PhaseView
  = PVUnpaid
  | PVClosed {closedBy :: InvoiceClose}
  | PVQueued
  | PVCommitting
  | PVCommitted {revealAfter :: SystemSeconds, revealBefore :: SystemSeconds, signature :: Signing}
  | PVRegistering
  | PVRegistered {expiresAt :: SystemSeconds, disputeUntil :: Maybe SystemSeconds}
  | PVTaken
  | PVFailed {reason :: FailReason, heldUntil :: Maybe UTCTime}
  | PVEnded
  | PVUnknown {tag :: Text, json :: J.Object}
  deriving (Eq, Show)

data Signing = SAwaiting {toSign :: ToSign} | SSigned | SLapsed | SUnknown {tag :: Text, json :: J.Object}
  deriving (Eq, Show)

-- | What the owner signs with the reveal; unread when either chain read failed.
data ToSign = TSUnread | TSRead {intentNonce :: Word64, acceptance :: AcceptanceAsked} | TSUnknown {tag :: Text, json :: J.Object}
  deriving (Eq, Show)

data RegistrationView = RegistrationView
  { vwId :: Text,
    vwVersion :: Int64,
    vwPhase :: PhaseView,
    vwLabelHash :: Hex32,
    vwLabel :: Maybe Text,
    vwOwner :: Address,
    vwCommitment :: Hex32,
    vwSealed :: Text,
    vwYears :: Int,
    vwDuration :: Word64,
    vwPrice :: USDCents,
    vwPayment :: PaidWith,
    vwDisputeDays :: DisputeDays,
    vwBalance :: Maybe BalanceView,
    vwLatePayment :: Maybe LateWait,
    vwCommitTx :: Maybe TxHash,
    vwRegisterTx :: Maybe TxHash,
    vwCommunity :: Maybe Community,
    vwTerms :: AgreedTerms
  }
  deriving (Eq, Show)

data NamePhase
  = PUnpaid
  | PClosed
  | PQueued
  | PCommitting
  | PCommitted
  | PRegistering
  | PRegistered
  | PTaken
  | PFailed
  | PEnded
  deriving (Eq, Show, Enum, Bounded)

instance TextEncoding NamePhase where
  textEncode = \case
    PUnpaid -> "unpaid"
    PClosed -> "closed"
    PQueued -> "queued"
    PCommitting -> "committing"
    PCommitted -> "committed"
    PRegistering -> "registering"
    PRegistered -> "registered"
    PTaken -> "taken"
    PFailed -> "failed"
    PEnded -> "ended"
  textDecode = \case
    "unpaid" -> Just PUnpaid
    "closed" -> Just PClosed
    "queued" -> Just PQueued
    "committing" -> Just PCommitting
    "committed" -> Just PCommitted
    "registering" -> Just PRegistering
    "registered" -> Just PRegistered
    "taken" -> Just PTaken
    "failed" -> Just PFailed
    "ended" -> Just PEnded
    _ -> Nothing

instance FromField NamePhase where fromField = fromTextField_ textDecode

instance ToField NamePhase where toField = toField . textEncode

data FoundOrder = FoundOrder
  { registrationId :: RegistrationId,
    invoiceId :: Maybe InvoiceId,
    phase :: NamePhase,
    createdAt :: UTCTime,
    labelHash :: Hex32,
    sealed :: Text
  }
  deriving (Show)

data NameRefusal
  = NRBadRequest
  | NRInvalidName
  | NRInvalidLink {kind :: Maybe LinkKind}
  | NRNotFound
  | NRSessionExpired
  | NRInternal
  | NROrderExists
  | NRNameTaken
  | NRNameCheckUnavailable
  | NRCatalogChanged {price :: USDCents}
  | NRTermsChanged {terms :: TermsLink, community :: Maybe Community}
  | NRCodesOnly
  | NRCodeInvalid
  | NRCodeUsed
  | NRCodeReserved
  | NRCodeExpired
  | NRCodeNotCovering
  | NRPaymentPending
  | NRRegistrationChanged {registration :: RegistrationView}
  | NRStaleNonce
  | NRRecordReverted
  | NREditLimit {nextAt :: UTCTime}
  | NRRateLimited {retryAfter :: Int}
  | NRProviderUnavailable
  | NRTermsUnavailable {wait :: Maybe Int}
  | NREditPending
  | NRUnknown {tag :: Text, json :: J.Object}
  deriving (Eq, Show)

data NamesDeployment = NamesDeployment
  { chainId :: Word64,
    tld :: SimplexTLD,
    sponsor :: Address,
    resolver :: Address,
    namePolicy :: Address,
    registrar :: Address
  }
  deriving (Eq, Show)

-- | What the three intents of a move sign: the release by the owner, the acceptance and the claim by the recipient.
data MoveToSign = MoveToSign
  { fromNonce :: Word64,
    toNonce :: Word64,
    offer :: Word64,
    acceptance :: AcceptanceAsked
  }
  deriving (Eq, Show)

data ChainIntent = ChainIntent {nonce :: Word64, signature :: RecoverableSignature}
  deriving (Eq, Show)

data NameMove = NameMove
  { labelHash :: Hex32,
    from :: Address,
    to :: Address,
    offer :: Word64,
    deadline :: SystemSeconds,
    release :: ChainIntent,
    acceptance :: TermsAcceptance,
    claim :: ChainIntent
  }
  deriving (Eq, Show)

data NameMoveStage = NMSReleased | NMSMoving | NMSMoved | NMSRefused {reason :: Text}
  deriving (Eq, Show)

data NameMoveView = NameMoveView {stage :: NameMoveStage, tx :: Maybe TxHash}
  deriving (Eq, Show)

data NameDisputeDays = NameDisputeDays {card :: DisputeDays, crypto :: DisputeDays, code :: DisputeDays}
  deriving (Show)

maxTermsBytes :: Int
maxTermsBytes = 256 * 1024

$(JQ.deriveJSON defaultJSON ''AgreedTerms)

$(JQ.deriveJSON defaultJSON {J.fieldLabelModifier = dropPrefix "sf"} ''SentFields)

$(JQ.deriveJSON defaultJSON ''RevealLinks)

$(JQ.deriveJSON defaultJSON ''RevealRequest)

$(JQ.deriveJSON (taggedObjectJSON $ dropPrefix "NC") ''NameCommand)

$(JQ.deriveJSON defaultJSON ''NameRequest)

$(JQ.deriveJSON (enumJSON $ dropPrefix "IC") ''InvoiceClose)

$(JQ.deriveJSON (enumJSON $ dropPrefix "FR") ''FailReason)

$(JQ.deriveJSON defaultJSON ''Community)

$(JQ.deriveJSON defaultJSON ''TermsLink)

$(JQ.deriveJSON defaultJSON ''AcceptanceAsked)

instance FromJSON PaidWith where
  parseJSON = withUnknown "PaidWith" PWUnknown $(JQ.mkParseJSON (taggedObjectJSON $ dropPrefix "PW") ''PaidWith)

instance ToJSON PaidWith where
  toJSON = \case
    PWUnknown _ j -> J.Object j
    v -> $(JQ.mkToJSON (taggedObjectJSON $ dropPrefix "PW") ''PaidWith) v

$(JQ.deriveJSON defaultJSON {J.omitNothingFields = False} ''BalanceView)

instance FromJSON ToSign where
  parseJSON = withUnknown "ToSign" TSUnknown $(JQ.mkParseJSON (taggedObjectJSON $ dropPrefix "TS") ''ToSign)

instance ToJSON ToSign where
  toJSON = \case
    TSUnknown _ j -> J.Object j
    v -> $(JQ.mkToJSON (taggedObjectJSON $ dropPrefix "TS") ''ToSign) v

instance FromJSON Signing where
  parseJSON = withUnknown "Signing" SUnknown $(JQ.mkParseJSON (taggedObjectJSON $ dropPrefix "S") ''Signing)

instance ToJSON Signing where
  toJSON = \case
    SUnknown _ j -> J.Object j
    v -> $(JQ.mkToJSON (taggedObjectJSON $ dropPrefix "S") ''Signing) v

instance FromJSON PhaseView where
  parseJSON = withUnknown "PhaseView" PVUnknown $(JQ.mkParseJSON (taggedObjectJSON $ dropPrefix "PV") ''PhaseView)

instance ToJSON PhaseView where
  toJSON = \case
    PVUnknown _ j -> J.Object j
    v -> $(JQ.mkToJSON (taggedObjectJSON $ dropPrefix "PV") ''PhaseView) v

$(JQ.deriveJSON defaultJSON {J.omitNothingFields = False, J.fieldLabelModifier = dropPrefix "vw"} ''RegistrationView)

$(JQ.deriveJSON (enumJSON $ dropPrefix "P") ''NamePhase)

$(JQ.deriveJSON defaultJSON {J.omitNothingFields = False} ''FoundOrder)

instance FromJSON NameRefusal where
  parseJSON = withUnknown "NameRefusal" NRUnknown $(JQ.mkParseJSON (taggedObjectJSON $ J.camelTo2 '_' . dropPrefix "NR") {J.omitNothingFields = False} ''NameRefusal)

instance ToJSON NameRefusal where
  toJSON = \case
    NRUnknown _ j -> J.Object j
    v -> $(JQ.mkToJSON (taggedObjectJSON $ J.camelTo2 '_' . dropPrefix "NR") {J.omitNothingFields = False} ''NameRefusal) v

$(JQ.deriveJSON defaultJSON ''NamesDeployment)

$(JQ.deriveJSON defaultJSON ''MoveToSign)

$(JQ.deriveJSON defaultJSON ''ChainIntent)

$(JQ.deriveJSON defaultJSON ''NameMove)

$(JQ.deriveJSON (taggedObjectJSON $ dropPrefix "NMS") ''NameMoveStage)

$(JQ.deriveJSON defaultJSON ''NameMoveView)

$(JQ.deriveJSON defaultJSON ''NameDisputeDays)
