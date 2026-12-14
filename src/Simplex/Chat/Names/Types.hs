{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Simplex.Chat.Names.Types
  ( NameOrder (..),
    NameOpens (..),
    NameOrderKind (..),
    NameOrderStage (..),
    RegistrationStage (..),
    NameShownOn (..),
    NotRegisteredReason (..),
    NameSearch (..),
    NameAvailability (..),
    NameTermsText (..),
    NameCodeCheck (..),
    NameMoveCheck (..),
    NameCodeOpens (..),
    NameMoveProgress (..),
    NameOrderError (..),
    nameTermsText,
    nameOrderActive,
    orderKindYears,
    registrationStage,
    shownNameCode,
  )
where

import qualified Data.Aeson.TH as JQ
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.ByteString (ByteString)
import Data.Char (isAlphaNum, isAscii, isDigit)
import Data.Int (Int64)
import Data.Word (Word64)
import Text.Read (readMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock (UTCTime)
import Simplex.Chat.Names.Abi (Hex32 (..))
import Simplex.Chat.Names.Service (CodeState, FailReason (..), InvoiceClose (..), PhaseView (..), RegistrationId, Signing (..), TermsLink (..))
import Simplex.Chat.Wallet (WalletAddress)
import Simplex.Messaging.Agent.Protocol (SimplexDomain)
import Simplex.Messaging.Agent.Store.DB (FromField (..), ToField (..), fromTextField_)
import Simplex.Messaging.Crypto (keccak256, sha256Hash)
import Simplex.Messaging.Encoding.String (StrJSON, TextEncoding (..))
import Simplex.Messaging.Names.Record (USDCents)
import Simplex.Messaging.Parsers (defaultJSON, dropPrefix, sumTypeJSON)
import Simplex.Messaging.SystemTime (roundedToUTCTime)

data NameOrder = NameOrder
  { nameOrderId :: Int64,
    simplexDomain :: StrJSON "SimplexDomain" SimplexDomain,
    opens :: NameOpens,
    account :: WalletAddress,
    kind :: NameOrderKind,
    stage :: NameOrderStage,
    termEnds :: UTCTime,
    terms :: NameTermsText,
    createdAt :: UTCTime
  }
  deriving (Show)

data NameOpens = NOAddress | NONothing
  deriving (Eq, Show)

instance TextEncoding NameOpens where
  textEncode = \case
    NOAddress -> "address"
    NONothing -> "nothing"
  textDecode = \case
    "address" -> Just NOAddress
    "nothing" -> Just NONothing
    _ -> Nothing

instance FromField NameOpens where fromField = fromTextField_ textDecode

instance ToField NameOpens where toField = toField . textEncode

data NameOrderKind
  = NOKCode {codeShown :: Text, minLength :: Int, years :: Int}
  | NOKPaid {price :: USDCents, years :: Int}
  | NOKMoved {codeShown :: Text}
  deriving (Show)

data NameOrderStage
  = NOSDraft
  | NOSBrowser {linkExpiresAt :: UTCTime}
  | NOSSending
  | NOSMoving {progress :: NameMoveProgress}
  | NOSPlaced {registrationId :: RegistrationId, registration :: RegistrationStage}
  | NOSRefused {reference :: Maybe RegistrationId, refusal :: Text}
  deriving (Eq, Show)

data RegistrationStage
  = RGOrdering
  | RGWaiting {registerAfter :: UTCTime}
  | RGRegistering
  | RGRegistered {expiresAt :: UTCTime, shownOn :: NameShownOn}
  | RGSignAgain {terms :: NameTermsText}
  | RGTaken
  | RGNotRegistered {reason :: NotRegisteredReason}
  | RGCancelled
  deriving (Eq, Show)

data NameShownOn
  = NSOThis
  | NSOAnother {simplexDomain :: StrJSON "SimplexDomain" SimplexDomain}
  | NSONone
  deriving (Eq, Show)

data NotRegisteredReason
  = RNFailed {failReason :: FailReason}
  | RNClosed {closedBy :: InvoiceClose}
  deriving (Eq, Show)

data NameSearch = NameSearch {simplexDomain :: StrJSON "SimplexDomain" SimplexDomain, availability :: NameAvailability}
  deriving (Show)

data NameAvailability
  = NAAvailable {price :: USDCents, years :: Int, terms :: Maybe NameTermsText}
  | NARegistered {expiresAt :: Maybe UTCTime}
  | NAReserved
  | NATooShort {minLength :: Int}
  deriving (Show)

data NameTermsText = NameTermsText {community :: Bool, link :: Text, termsHash :: Hex32, text :: Text}
  deriving (Eq, Show)

data NameCodeCheck = NameCodeCheck {codeShown :: Text, minLength :: Int, years :: Int, state :: CodeState}
  deriving (Show)

data NameMoveCheck = NameMoveCheck
  { codeShown :: Text,
    simplexDomain :: StrJSON "SimplexDomain" SimplexDomain,
    termEnds :: UTCTime,
    opens :: NameCodeOpens,
    registrationId :: RegistrationId,
    terms :: NameTermsText
  }
  deriving (Show)

data NameCodeOpens = NCOAddress | NCOAnotherAddress | NCONothing
  deriving (Eq, Show)

data NameMoveProgress = NMPReleased | NMPMoving | NMPMoved
  deriving (Eq, Show)

instance TextEncoding NameMoveProgress where
  textEncode = \case
    NMPReleased -> "released"
    NMPMoving -> "moving"
    NMPMoved -> "moved"
  textDecode = \case
    "released" -> Just NMPReleased
    "moving" -> Just NMPMoving
    "moved" -> Just NMPMoved
    _ -> Nothing

instance FromField NameMoveProgress where fromField = fromTextField_ textDecode

instance ToField NameMoveProgress where toField = toField . textEncode

data NameOrderError
  = NOEServiceNotConfigured
  | NOEHiddenProfile
  | NOENameNotOrderable
  | NOENoAddressLink
  | NOEInvalidCode
  | NOECodeNotUsable {state :: CodeState}
  | NOECodeNotCovering {minLength :: Int}
  | NOETermsNotCurrent
  | NOEDeploymentNotPinned
  | NOEOrderNotDraft
  | NOEOrderNotTaken
  | NOENameNotShown
  | NOEOrderNotPaidInBrowser
  | NOEOrderPaid
  | NOESignatureNotAsked
  | NOENameCodeHoldsNoName
  | NOENameOpensAnotherAddress
  | NOEServiceRefused {refusal :: Text, retryAfter :: Maybe Int}
  | NOEInvalidResponse {message :: Text}
  deriving (Show)

nameTermsText :: Word64 -> Bool -> TermsLink -> Text -> Either String NameTermsText
nameTermsText chainId community TermsLink {link, hash = termsHash@(Hex32 h)} text
  | not (termsLinkAllowed chainId link) = Left "the terms link is not a terms file of the SimpleX repository"
  | keccak256 (encodeUtf8 link) /= h = Left "the terms hash is not of the terms link"
  | otherwise = case T.breakOnEnd "#sha256=" link of
      (named, digest)
        | not (T.null named),
          Right d <- convertFromBase Base16 (encodeUtf8 digest) :: Either String ByteString,
          sha256Hash (encodeUtf8 text) == d ->
            Right NameTermsText {community, link, termsHash, text}
      _ -> Left "the terms text is not the one the link names"

termsLinkAllowed :: Word64 -> Text -> Bool
termsLinkAllowed chainId link = case T.breakOn "#sha256=" link of
  (file, digest)
    | T.length digest == 72 && T.all lowerHex (T.drop 8 digest) -> maybe False validPath $ termsPath file
  _ -> False
  where
    termsPath file
      | Just rest <- T.stripPrefix "https://git.simplex.chat/simplex-chat/simplex-chat/raw/commit/" file = commitPath rest
      | Just rest <- T.stripPrefix "https://raw.githubusercontent.com/simplex-chat/simplex-chat/" file = commitPath rest
      | chainId == 31337, Just rest <- T.stripPrefix "http://127.0.0.1:" file = case T.breakOn "/" rest of
          (port, path) | validPort port -> T.stripPrefix "/" path
          _ -> Nothing
      | otherwise = Nothing
    commitPath rest = case T.breakOn "/" rest of
      (commit, path) | T.length commit == 40 && T.all lowerHex commit -> T.stripPrefix "/" path
      _ -> Nothing
    validPort port = case T.uncons port of
      Just (c, _) | c /= '0' && T.length port <= 5 -> maybe False (<= (65535 :: Int)) $ readMaybe $ T.unpack port
      _ -> False
    validPath path = ".md" `T.isSuffixOf` path && path /= ".md" && T.all pathChar path && all (`notElem` ["", ".", ".."]) (T.splitOn "/" path)
    pathChar c = isAscii c && (isAlphaNum c || c `elem` ("_./-" :: String))
    lowerHex c = isDigit c || (c >= 'a' && c <= 'f')

shownNameCode :: Text -> Text
shownNameCode code = case T.splitOn "-" code of
  groups@(_ : _ : _ : _) -> T.intercalate "-" (take 2 groups) <> "…" <> last groups
  _ -> code

orderKindYears :: NameOrderKind -> Int
orderKindYears = \case
  NOKCode {years} -> years
  NOKPaid {years} -> years
  NOKMoved {} -> 0

nameOrderActive :: NameOrder -> Bool
nameOrderActive NameOrder {stage} = case stage of
  NOSPlaced {registration} -> case registration of
    RGRegistered {} -> False
    RGTaken -> False
    RGNotRegistered {} -> False
    RGCancelled -> False
    RGOrdering -> True
    RGWaiting {} -> True
    RGRegistering -> True
    RGSignAgain {} -> True
  NOSSending -> True
  NOSBrowser {} -> True
  NOSMoving {} -> True
  NOSDraft -> False
  NOSRefused {} -> False

registrationStage :: UTCTime -> Bool -> NameShownOn -> Maybe NameTermsText -> PhaseView -> RegistrationStage
registrationStage now shown shownOn askedTerms = \case
  PVUnpaid -> RGOrdering
  PVQueued -> RGOrdering
  PVCommitting -> RGOrdering
  PVCommitted {signature = SAwaiting {}} | Just terms <- askedTerms -> RGSignAgain {terms}
  PVCommitted {revealAfter, signature = SSigned}
    | now < registerAfter -> RGWaiting {registerAfter}
    where
      registerAfter = roundedToUTCTime revealAfter
  PVCommitted {} -> RGRegistering
  PVRegistering -> RGRegistering
  PVRegistered {expiresAt}
    | shown -> RGRegistered {expiresAt = roundedToUTCTime expiresAt, shownOn}
    | otherwise -> RGRegistering
  PVTaken -> RGTaken
  PVFailed {reason = FRUnread} | Just terms <- askedTerms -> RGSignAgain {terms}
  PVFailed {reason = FRUnread} -> RGRegistering
  PVFailed {reason} -> RGNotRegistered {reason = RNFailed reason}
  PVEnded -> RGCancelled
  PVClosed {closedBy = ICReversed} -> RGCancelled
  PVClosed {closedBy} -> RGNotRegistered {reason = RNClosed closedBy}
  PVUnknown {} -> RGRegistering

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "NO") ''NameOpens)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "NOK") ''NameOrderKind)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "RN") ''NotRegisteredReason)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "NSO") ''NameShownOn)

$(JQ.deriveJSON defaultJSON ''NameTermsText)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "RG") ''RegistrationStage)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "NMP") ''NameMoveProgress)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "NOS") ''NameOrderStage)

$(JQ.deriveJSON defaultJSON ''NameOrder)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "NA") ''NameAvailability)

$(JQ.deriveJSON defaultJSON ''NameSearch)

$(JQ.deriveJSON defaultJSON ''NameCodeCheck)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "NCO") ''NameCodeOpens)

$(JQ.deriveJSON defaultJSON ''NameMoveCheck)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "NOE") ''NameOrderError)
