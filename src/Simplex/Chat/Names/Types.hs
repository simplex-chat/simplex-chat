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
    NotRegisteredReason (..),
    NameSearch (..),
    NameAvailability (..),
    NameTermsText (..),
    NameCodeCheck (..),
    NameOrderError (..),
    nameTermsText,
    nameOrderActive,
    registrationStage,
  )
where

import qualified Data.Aeson.TH as JQ
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.ByteString (ByteString)
import Data.Char (isAscii, isPrint)
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock (UTCTime)
import Simplex.Chat.Names.Abi (Hex32 (..))
import Simplex.Chat.Names.Service (CodeState, FailReason (..), InvoiceClose, PhaseView (..), RegistrationId, Signing (..), TermsLink (..))
import Simplex.Chat.Wallet (WalletAddress)
import Simplex.Messaging.Agent.Protocol (SimplexDomain)
import Simplex.Messaging.Agent.Store.DB (FromField (..), ToField (..), fromTextField_)
import Simplex.Messaging.Crypto (keccak256, sha256Hash)
import Simplex.Messaging.Encoding.String (StrJSON, TextEncoding (..))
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

data NameOrderKind = NOKCode {codeShown :: Text, years :: Int}
  deriving (Show)

data NameOrderStage
  = NOSDraft
  | NOSSending
  | NOSPlaced {registrationId :: RegistrationId, registration :: RegistrationStage}
  | NOSRefused {reference :: Maybe RegistrationId, refusal :: Text}
  deriving (Eq, Show)

data RegistrationStage
  = RGOrdering
  | RGWaiting {registerAfter :: UTCTime}
  | RGRegistering
  | RGRegistered {expiresAt :: UTCTime}
  | RGTaken
  | RGNotRegistered {reason :: NotRegisteredReason}
  deriving (Eq, Show)

data NotRegisteredReason
  = RNFailed {failReason :: FailReason}
  | RNEnded
  | RNClosed {closedBy :: InvoiceClose}
  deriving (Eq, Show)

data NameSearch = NameSearch {simplexDomain :: StrJSON "SimplexDomain" SimplexDomain, availability :: NameAvailability}
  deriving (Show)

data NameAvailability
  = NAAvailable
  | NARegistered
  | NAReserved
  | NATooShort {minLength :: Int}
  deriving (Show)

data NameTermsText = NameTermsText {community :: Bool, link :: Text, termsHash :: Hex32, text :: Text}
  deriving (Eq, Show)

data NameCodeCheck = NameCodeCheck {minLength :: Int, years :: Int, state :: CodeState}
  deriving (Show)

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
  | NOEServiceRefused {refusal :: Text, retryAfter :: Maybe Int}
  | NOEInvalidResponse {message :: Text}
  deriving (Show)

nameTermsText :: Bool -> TermsLink -> Text -> Either String NameTermsText
nameTermsText community TermsLink {link, hash = termsHash@(Hex32 h)} text
  | not (T.all (\c -> isAscii c && isPrint c && c /= ' ') link) || not ("https://" `T.isPrefixOf` link || "http://" `T.isPrefixOf` link) = Left "the terms link is not a printable web link"
  | keccak256 (encodeUtf8 link) /= h = Left "the terms hash is not of the terms link"
  | otherwise = case T.breakOnEnd "#sha256=" link of
      (named, digest)
        | not (T.null named),
          Right d <- convertFromBase Base16 (encodeUtf8 digest) :: Either String ByteString,
          sha256Hash (encodeUtf8 text) == d ->
            Right NameTermsText {community, link, termsHash, text}
      _ -> Left "the terms text is not the one the link names"

nameOrderActive :: NameOrder -> Bool
nameOrderActive NameOrder {stage} = case stage of
  NOSPlaced {registration} -> case registration of
    RGRegistered {} -> False
    RGTaken -> False
    RGNotRegistered {} -> False
    RGOrdering -> True
    RGWaiting {} -> True
    RGRegistering -> True
  NOSSending -> True
  NOSDraft -> False
  NOSRefused {} -> False

registrationStage :: UTCTime -> Bool -> PhaseView -> RegistrationStage
registrationStage now shown = \case
  PVUnpaid -> RGOrdering
  PVQueued -> RGOrdering
  PVCommitting -> RGOrdering
  PVCommitted {revealAfter, signature = SSigned}
    | now < registerAfter -> RGWaiting {registerAfter}
    where
      registerAfter = roundedToUTCTime revealAfter
  PVCommitted {} -> RGRegistering
  PVRegistering -> RGRegistering
  PVRegistered {expiresAt}
    | shown -> RGRegistered {expiresAt = roundedToUTCTime expiresAt}
    | otherwise -> RGRegistering
  PVTaken -> RGTaken
  PVFailed {reason = FRUnread} -> RGRegistering
  PVFailed {reason} -> RGNotRegistered {reason = RNFailed reason}
  PVEnded -> RGNotRegistered {reason = RNEnded}
  PVClosed {closedBy} -> RGNotRegistered {reason = RNClosed closedBy}
  PVUnknown {} -> RGRegistering

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "NO") ''NameOpens)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "NOK") ''NameOrderKind)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "RN") ''NotRegisteredReason)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "RG") ''RegistrationStage)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "NOS") ''NameOrderStage)

$(JQ.deriveJSON defaultJSON ''NameTermsText)

$(JQ.deriveJSON defaultJSON ''NameOrder)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "NA") ''NameAvailability)

$(JQ.deriveJSON defaultJSON ''NameSearch)

$(JQ.deriveJSON defaultJSON ''NameCodeCheck)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "NOE") ''NameOrderError)
