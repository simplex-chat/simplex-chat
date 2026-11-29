{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The requests only the owner code can sign: find and the selection of a name.
module StoreService.Web.Names.Owner (findHandler, selectNameHandler) where

import Control.Concurrent.STM (atomically)
import Control.Logger.Simple (logError)
import qualified Data.Aeson as J
import qualified Data.Aeson.TH as JQ
import Data.Int (Int64)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Network.HTTP.Types (status200)
import Simplex.Chat.PaymentService.Types (InvoiceId)
import Simplex.Messaging.Agent.Store.Common (withTransaction)
import Simplex.Messaging.Eth.Address (Address)
import Simplex.Messaging.Parsers (defaultJSON)
import Simplex.Messaging.SimplexName (LabelHash (..))
import StoreService.Names.Chain (Hex32 (..))
import StoreService.Names.Orders
import StoreService.Names.Phases (RegistrationId (..), publish)
import StoreService.Names.Reveal (RevealRequest)
import StoreService.Names.Signatures (OrderFields (..))
import StoreService.Names.Store (NamePhase (..), NameRegistrationOrder (..), OrderPhase (..), findRegistrations, getRegistration, namePhase, paymentInvoice)
import StoreService.Names.Turns (withRegistrationTurns)
import StoreService.Names.View (NameRefusal (..), registrationView)
import StoreService.Web.Http (jsonResponse)
import StoreService.Providers (Provider)
import StoreService.Waiters (Waiters)
import StoreService.Web.Names.Orders (Answer (..), announceHeld, answerNow, orderChecked, refusalAnswer, refused)
import StoreService.Web.Names.Registration (registrationChanged)

newtype FindAnswer = FindAnswer {registrations :: [FoundOrder]}

data FoundOrder = FoundOrder
  { registrationId :: RegistrationId,
    invoiceId :: Maybe InvoiceId,
    phase :: NamePhase,
    createdAt :: UTCTime,
    labelHash :: Hex32,
    sealed :: Text
  }

$(JQ.deriveToJSON defaultJSON {J.omitNothingFields = False} ''FoundOrder)

$(JQ.deriveToJSON defaultJSON ''FindAnswer)

-- | POST /api/registration/find, the owner's orders newest first.
findHandler :: OrdersEnv -> Address -> IO Answer
findHandler OrdersEnv {oeStore} owner = do
  rs <- withTransaction oeStore (`findRegistrations` owner)
  pure $ answerNow $ jsonResponse status200 $ J.toJSON FindAnswer {registrations = map foundOrder rs}

foundOrder :: NameRegistrationOrder -> FoundOrder
foundOrder NameRegistrationOrder {nrId, nrPayment, nrPhase, nrCreatedAt, nrLabelHash = LabelHash lh, nrSealed} =
  FoundOrder
    { registrationId = nrId,
      invoiceId = paymentInvoice nrPayment,
      phase = namePhase nrPhase,
      createdAt = nrCreatedAt,
      labelHash = Hex32 lh,
      sealed = nrSealed
    }

-- | POST /api/registration/:id/name, a name selected for a taken order, under the turns of both names, with a new order's checks.
selectNameHandler :: OrdersEnv -> [Provider] -> Waiters -> RegistrationId -> Address -> OrderFields -> RevealRequest -> IO Answer
selectNameHandler env@OrdersEnv {oeStore, oeConfig, oeContracts, oeTurns, oeNow} providers waiters rid@(RegistrationId ridText) owner order reveal =
  withTransaction oeStore (`getRegistration` rid) >>= \case
    Nothing -> pure $ refusalAnswer NRNotFound
    Just r@NameRegistrationOrder {nrOwner}
      | nrOwner /= owner -> refuse $ ORBadRequest "the order is another owner's"
      | otherwise ->
          withRegistrationTurns oeStore oeTurns r (ofLabelHash order) inTurns
            >>= maybe (pure $ refusalAnswer NRNotFound) (either (const changed) pure)
  where
    inTurns stored = do
      now <- oeNow
      select now stored
    select now r@NameRegistrationOrder {nrYears, nrPrice, nrPayment, nrDisputeDays, nrReveal}
      | orderFieldsOf r == order = answerNow . jsonResponse status200 . J.toJSON <$> registrationView oeStore oeConfig oeContracts now r
      | OTaken takenAt <- nrPhase r =
          withTransaction oeStore (\db -> overdueOrdersMet db owner order now) >>= \case
            Nothing -> refuse OROrderExists
            Just _ ->
              orderChecked env now owner order (orderYears order nrYears) (nrPrice <$ paymentInvoice nrPayment) nrDisputeDays nrReveal reveal >>= \case
                Left refusal -> refuse refusal
                Right rv -> write now r takenAt rv
      | otherwise = refuse $ ORBadRequest "the order's name is selected"
    write now r takenAt rv =
      selectName env owner order r takenAt rv >>= \case
        Right closed -> selectedAnswer now closed
        Left WRChanged -> changed
        Left (WRRefused refusal) -> refuse refusal
    selectedAnswer now closed =
      withTransaction oeStore (`getRegistration` rid) >>= \case
        Just r@NameRegistrationOrder {nrVersion} -> heldAfter closed . written env rid nrVersion . answerNow . jsonResponse status200 . J.toJSON <$> registrationView oeStore oeConfig oeContracts now r
        Nothing -> refusalAnswer NRInternal <$ logError ("POST /api/registration/:id/name: order " <> ridText <> " is not readable after its selection")
    changed = refusalAnswer <$> registrationChanged env rid
    heldAfter closed a@Answer {aAfter} = a {aAfter = aAfter >> announceHeld env providers waiters closed rid}
    what = "POST /api/registration/:id/name"
    refuse = refused what

-- | Published after the turn, as the answer is sent.
written :: OrdersEnv -> RegistrationId -> Int64 -> Answer -> Answer
written OrdersEnv {oePhases} rid v a = a {aAfter = atomically $ publish oePhases rid v}
{-# INLINE written #-}

