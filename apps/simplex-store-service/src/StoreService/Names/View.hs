{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module StoreService.Names.View
  ( RegistrationView (..),
    PaidWith (..),
    BalanceView (..),
    PhaseView (..),
    Signing (..),
    ToSign (..),
    NameRefusal (..),
    registrationView,
    phaseView,
    readToSign,
    toRegistrationView,
    balanceView,
    addressText,
    lapsedAt,
    lapseMoment,
    registrationVersion,
  )
where

import Control.Concurrent.Async (concurrently)
import Control.Logger.Simple (logWarn)
import Data.Int (Int64)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import Simplex.Chat.Badges.Ledger (addMonths)
import Simplex.Chat.Names.Abi (Hex32 (..))
import Simplex.Chat.Names.Service (AgreedTerms (..), BalanceView (..), LateWait, NameRefusal (..), PaidWith (..), PhaseView (..), RegistrationView (..), Signing (..), ToSign (..))
import Simplex.Messaging.Agent.Store.Common (DBStore, withTransaction)
import Simplex.Messaging.Encoding.String (strEncode, textEncode)
import Simplex.Messaging.Eth.Address (Address)
import Simplex.Messaging.SimplexName (LabelHash (..))
import Simplex.Messaging.SystemTime (roundedToUTCTime)
import Simplex.Messaging.Util (safeDecodeUtf8, tshow)
import StoreService.Config (NamesConfig (..))
import StoreService.Names.Community (communityOf, currentAcceptance)
import StoreService.Names.Contracts (Contracts (ctDeadline, ctViewSlots), sponsorNonce)
import StoreService.Names.Phases (RegistrationId (..))
import StoreService.Names.Profiles (deadlineIn, withSlot)
import StoreService.Names.Store (Balance (..), Commit (..), NameRegistrationOrder (..), NameReveal (..), OrderPayment (..), OrderPhase (..), TxHistory (..), getBalance, getRegistration, lateWait, orderLive, paymentInvoice)

-- | The balance, and what a closed order's late money waits on.
registrationView :: DBStore -> NamesConfig -> Contracts -> UTCTime -> NameRegistrationOrder -> IO RegistrationView
registrationView st cfg ct now r = do
  (balance, late) <- withTransaction st $ \db -> do
    balance <- getBalance db (nrId r)
    late <- maybe (pure Nothing) (lateWait db) (paymentInvoice $ nrPayment r)
    pure (balance, late)
  toRegistrationView cfg r balance late <$> phaseView ct now r

-- | The chain is read only while a committed order awaits its owner's signature.
phaseView :: Contracts -> UTCTime -> NameRegistrationOrder -> IO PhaseView
phaseView ct now r@NameRegistrationOrder {nrPhase, nrReveal} = case nrPhase of
  OUnpaid _ -> pure PVUnpaid
  OClosed by -> pure PVClosed {closedBy = by}
  OQueued -> pure PVQueued
  OCommitting _ -> pure PVCommitting
  OCommitted Commit {cmRevealAfter, cmRevealBefore} -> PVCommitted cmRevealAfter cmRevealBefore <$> signing
  ORegistering {} -> pure PVRegistering
  ORegistered expiry disputeEnd _ -> pure PVRegistered {expiresAt = expiry, disputeUntil = disputeEnd}
  OTaken _ -> pure PVTaken
  OFailed _ why -> pure PVFailed {reason = why, heldUntil = if orderLive r then addMonths 1 <$> nrSelectedAt r else Nothing}
  OEnded {} -> pure PVEnded
  where
    signing
      | isJust nrReveal = pure SSigned
      | lapsedAt now r = pure SLapsed
      | otherwise = SAwaiting <$> readToSign ct ("the view of registration " <> rid) nrOwner nrLabelHash
    NameRegistrationOrder {nrId = RegistrationId rid, nrOwner, nrLabelHash} = r

readToSign :: Contracts -> Text -> Address -> LabelHash -> IO ToSign
readToSign ct what owner lh = do
  deadline <- deadlineIn $ ctDeadline ct
  withSlot deadline (ctViewSlots ct) (concurrently (sponsorNonce ct owner) (currentAcceptance ct lh owner)) >>= \case
    Just (Right nonce, Right asked) -> pure TSRead {intentNonce = nonce, acceptance = asked}
    Just (nonceRead, askedRead) -> TSUnread <$ unread ("could not read what its owner signs: " <> T.intercalate "; " [tshow e | Left e <- [() <$ nonceRead, () <$ askedRead]])
    Nothing -> TSUnread <$ unread "read the chain in no slot within its deadline"
  where
    unread reason = logWarn $ "names: " <> what <> " " <> reason

toRegistrationView :: NamesConfig -> NameRegistrationOrder -> Maybe Balance -> Maybe LateWait -> PhaseView -> RegistrationView
toRegistrationView cfg r balance late phase =
  RegistrationView
    { vwId = rid,
      vwVersion = nrVersion,
      vwPhase = phase,
      vwLabelHash = Hex32 lh,
      vwLabel = if isJust nrSettledAt then rvLabel <$> nrReveal else Nothing,
      vwOwner = nrOwner,
      vwCommitment = nrCommitment,
      vwSealed = nrSealed,
      vwYears = nrYears,
      vwDuration = nrDuration,
      vwPrice = nrPrice,
      vwPayment = paidWith nrPayment,
      vwDisputeDays = nrDisputeDays,
      vwBalance = balanceView <$> balance,
      vwLatePayment = late,
      vwCommitTx = thCommitTx,
      vwRegisterTx = thRegisterTx,
      vwCommunity = communityOf cfg (nrLabelHash r) (communityName nrAgreedTerms),
      vwTerms = nrAgreedTerms
    }
  where
    NameRegistrationOrder {nrId = RegistrationId rid, nrVersion, nrLabelHash = LabelHash lh, nrReveal, nrOwner, nrCommitment, nrSealed} = r
    NameRegistrationOrder {nrYears, nrDuration, nrPrice, nrPayment, nrDisputeDays, nrAgreedTerms, nrHistory = TxHistory {thCommitTx, thRegisterTx}, nrSettledAt} = r

paidWith :: OrderPayment -> PaidWith
paidWith = \case
  OPInvoice m _ -> PWInvoice {method = textEncode m}
  OPCode _ -> PWCode

balanceView :: Balance -> BalanceView
balanceView Balance {blAmount, blRefunded} = BalanceView {amount = blAmount, refunded = blRefunded}
{-# INLINE balanceView #-}

-- | EIP-55, as the page compares owners.
addressText :: Address -> Text
addressText = safeDecodeUtf8 . strEncode
{-# INLINE addressText #-}

-- | Versions start at 1, so a registration deleted during a hold reads as changed.
registrationVersion :: DBStore -> RegistrationId -> IO Int64
registrationVersion st rid = maybe 0 nrVersion <$> withTransaction st (`getRegistration` rid)
{-# INLINE registrationVersion #-}

-- | Past revealBefore with no reveal, the commitment can no longer register.
lapsedAt :: UTCTime -> NameRegistrationOrder -> Bool
lapsedAt now = maybe False (now >) . lapseMoment
{-# INLINE lapsedAt #-}

lapseMoment :: NameRegistrationOrder -> Maybe UTCTime
lapseMoment = \case
  NameRegistrationOrder {nrPhase = OCommitted Commit {cmRevealBefore}, nrReveal = Nothing} -> Just $ roundedToUTCTime cmRevealBefore
  _ -> Nothing
