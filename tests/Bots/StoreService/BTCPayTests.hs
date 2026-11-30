{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Bots.StoreService.BTCPayTests (badgeBTCPayTests) where

import StoreService.Config (BTCPayConfig (..))
import StoreService.Providers
  ( Funded (..),
    ListPass (..),
    OrderDraft (..),
    PaymentSignal (..),
    Provider (..),
    ProviderError (..),
    ProviderInvoice (..),
    Rate (..),
    Received (..),
    CryptoReceived (..),
    Confirmation (..),
    Uncreditable (..),
    WebhookError (..),
    WebhookEvent (..),
    isTimeout,
    providerCall,
    providerErrorText,
    receivedAmount,
    settleWindow,
  )
import StoreService.Providers.BTCPay (AdditionalStatus (..), BTCPayPaymentStatus (..), BTCPayStatus (..), btcMethodId, btcpayProvider, listSignals, lnMethodId, minorToDecimal, paymentMethodsSignal, verifyBTCPaySig, xmrMethodId)
import StoreService.Config (SpeedPolicy (..))
import Bots.StoreService.FakeBTCPay
import Bots.StoreService.FakeHttp (withResetServer)
import Network.HTTP.Client.TLS (newTlsManager)
import Control.Exception (evaluate)
import Control.Monad (forM_, join)
import Data.Aeson ((.=))
import qualified Data.Aeson as J
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as JT
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as LB
import Data.Char (toUpper)
import Data.Foldable (toList)
import Data.Int (Int64)
import Data.Word (Word32)
import Data.Scientific (Scientific, scientific)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Network.HTTP.Types.Header (Header, hAuthorization)
import Simplex.Chat.PaymentService.Types
  ( CryptoCurrency (..),
    CurrencyAmount (..),
    ServicePaymentDestination (..),
    ServicePaymentMethod (..),
  )
import System.Timeout (timeout)
import Test.Hspec
import Text.Read (readMaybe)

badgeBTCPayTests :: Spec
badgeBTCPayTests = describe "badge btcpay adapter" $ do
  describe "minor units to the provider's decimal string" $
    it "pins the eight values a wrong pad would charge wrongly" testMinorToDecimal
  describe "the status table" $ do
    it "settles on Settled, timed by the latest Settled payment" testSettled
    it "falls back to the read time when a Settled invoice was marked by hand" testSettledManuallyMarked
    it "funds on Processing" testProcessing
    it "closes on Expired and on Invalid" testClosed
    it "reports a closed invoice paid in full only on PaidLate or PaidOver, whatever its due" testClosedPaidInFull
    it "reports a closed Lightning invoice paid in full once its due is at 0 or less, its payments settled when recorded" testLnClosedPaidInFull
    it "reports a Lightning invoice still New but paid in full as paid in full, never as part paid" testLnNewPaidInFull
    it "reads the bodies recorded from BTCPay 2.4.4 for a settled Lightning invoice and for one cancelled, then paid" testRecordedLnBodies
    it "reads an overpaid invoice's negative due as 0" testOverpaidDueIsZero
    it "funds on New with something received" testNewWithPayment
    it "funds on New with a payment worth less than a minor unit" testNewWithDust
    it "reports no change on New with nothing received" testNewWithNothing
    it "refuses a decimal whose exponent would build a billion-digit number" testAbsurdExponentIsRefused
    it "clamps a figure too wrong to charge, rather than wrapping it" testAbsurdAmountIsClamped
    it "refuses the same exponent sent as a JSON number, without formatting it" testAbsurdExponentAsANumberIsRefused
    it "accepts a rate written at full decimal scale" testLongRateIsAccepted
    it "names an unknown status rather than reporting no change" testUnknownStatus
    it "reads each status BTCPay sends by its exact name, any other text as unknown, and no other JSON" testStatusNames
    it "does not know Complete, which is the legacy invoice API's name" testNoCompleteStatus
    it "names the payment methods it found when none is one of ours" testUnknownPaymentMethod
    it "names a response it cannot read" testUnreadableResponse
  describe "amounts" $ do
    it "reads paymentMethodPaid and never totalPaid" testReadsPaymentMethodPaid
    it "keeps the crypto amount exactly as the provider wrote it" testCryptoAmountVerbatim
    it "multiplies the decimals exactly, where a Double would be a cent out" testExactDecimalMultiplication
    it "reads a numeric field sent as a JSON number as well as a string" testNumberAsWellAsString
  describe "confirmed money" $ do
    it "confirms only the Settled payments on an invoice-level Settled while a payment is still Processing" testConfirmedInvoiceSettled
    it "confirms none of an extra still Processing on a Settled invoice, so a replaced transaction is never credited" testUnconfirmedExtra
    it "confirms all of paymentMethodPaid when every payment reads Settled, whatever their values" testConfirmedAllSettled
    it "confirms the Settled payments' value otherwise, rounded to cents once and capped at paymentMethodPaid" testConfirmedSettledSum
    it "confirms XMR only when the invoice's settled-confirmation threshold is at least 1, never with 0 or none" testXmrConfirmations
    it "confirms nothing under HighSpeed, or with no or an unknown speed policy, an invoice-level Settled included" testHighSpeedConfirmsNothing
    it "confirms a settled Lightning payment under every speed policy, counted in millisatoshi" testLnConfirmedUnderEveryPolicy
    it "confirms nothing of a Lightning payment not yet settled" testLnUnsettledConfirmsNothing
    it "accepts trailing zeros past the unit" testTrailingZeros
    it "drops only the units of an amount with a non-zero digit past its unit, the signal and its cents as before" testDigitPastUnit
    it "refuses an invoice whose rate is not above 0" testInvoiceRateAboveZero
  describe "the list pass" $ do
    it "skips an invoice whose status it does not know, and settles the rest" testListSkipsUnknownStatus
    it "skips an invoice it cannot parse, and settles the rest" testListSkipsUnparseable
    it "skips an invoice paid by a method it does not know, and settles the rest" testListSkipsUnknownMethod
    it "fails the pass when the payment methods are absent, rather than reporting health" testListFailsWithoutPaymentMethods
    it "skips an invoice it cannot even name, unaccounted for" testListSkipsWithoutId
    it "fails the pass on a response it cannot read" testListFailsOnUnreadableBody
    it "reports a listed closed invoice paid in full from its PaidLate" testListClosedPaidLate
  describe "BTCPay-Sig" $ do
    it "accepts the indented bytes as received, for each acted-on type" testWebhookAccepts
    it "finds the header whatever its case" testWebhookHeaderCase
    it "accepts an uppercase hex signature" testWebhookUppercaseHex
    it "ignores a valid signature over a type this service does not act on" testWebhookIgnoresOtherType
    it "ignores a valid signature over a payload with no event in it" testWebhookIgnoresUnreadableBody
    it "rejects the same body signed with a different secret" testWebhookWrongSecret
    it "rejects a re-serialised body, whose bytes are not the ones signed" testWebhookReserialised
    it "rejects a missing, unprefixed or non-hex signature" testWebhookMalformed
  describe "against the fake Greenfield" $ do
    it "creates a bitcoin invoice and reads back where to pay" testFakeCreatesBtc
    it "creates a monero invoice and reads back where to pay" $ testFakeCreatesCoin CCXmr xmrAddress "0.32095000" "XMR-CHAIN"
    it "creates a Lightning invoice and reads back its BOLT11" $ testFakeCreatesCoin CCLn lnInvoice "0.00050000" "BTC-LN"
    it "sends the api key as `token <key>` on every call it makes" testFakeSendsApiKey
    it "asks BTCPay for the store's enabled payment methods with onlyEnabled" testFakeAsksEnabledMethods
    it "is refused when the api key is wrong, rather than passing silently" testFakeWrongApiKey
    it "sends the documented create body, the order's reference as metadata.orderId, and no redirectURL" testFakeCreateBody
    it "walks New to Processing to Settled, two calls per read" testFakeLifecycle
    it "closes on Expired and on Invalid, in full only once BTCPay's PaidLate says so" testFakeClosed
    it "names a status the provider invented" testFakeUnknownStatus
    it "reads paymentMethodPaid over the wire, never totalPaid" testFakePaymentMethodPaid
    it "makes a 500 at checkout a ProviderError" testFakeCreate500
    it "cancels an invoice it created but could not learn the address of, naming it" testFakeCreatePostFailure
    it "names an invoice it created, could not learn the address of and could not cancel" testFakeCreatePostFailureUncancelled
    it "names the payment method a created invoice does not offer" testFakeCreateWrongMethod
    it "names a payment method with no destination, and writes nothing" testFakeCreateNoDestination
    it "names a payment method with no amount, and writes nothing" testFakeCreateNoAmount
    it "refuses an answer past the size it will hold, and reads again after" testFakeOversizeAnswer
    it "ends a call whose answer stalls in its body after the configured timeout, a create after the longer checkout one, and reads again after" testFakeStalledAnswer
    it "makes a 500 on a read a ProviderError the next read recovers from" testFakeRead500
    it "makes a connection reset while an answer is read a ProviderError" testProviderCallReset
    it "verifies a webhook with the secret it was configured with" testFakeWebhookSecretWiring
    it "keeps totalPaid distinguishable in every fixture an amount is asserted from" testFixturesGuardTotalPaid
    it "keeps due distinguishable from paymentMethodFee, so the wrong field cannot be read" testFixturesGuardDue
  describe "rates and speed policies against the fake Greenfield" $ do
    it "reads the store's rate for the coin against the catalog's currency" testFakeRate
    it "reads Bitcoin's rate for Lightning" testFakeRateLn
    it "refuses a failed read, a missing pair, a rate with errors, a null rate and a rate at or below 0" testFakeRateRefusals
    it "reads the speed policy an invoice was made under, whatever the configuration says now" testFakeInvoicePolicy
  describe "the list pass against the fake Greenfield" $ do
    it "returns the invoices whose state moved and omits the one that did not" testFakeListMoved
    it "bounds the request at 72 hours plus one invoice window" testFakeListWindow
    it "skips an invoice whose status it does not know, and settles the rest" testFakeListAlienStatus
    it "skips an invoice paid by a method it does not know, and settles the rest" testFakeListAlienMethod
    it "fails the pass when the payment methods are absent" testFakeListNoPaymentMethods
    it "skips an invoice it cannot even name, unaccounted for" testFakeListNoId

-- | A payment of the value given, as the methods body lists it.
paymentOf :: Text -> Text -> J.Value
paymentOf status value =
  J.object
    [ "id" .= ("txid-" <> value),
      "status" .= status,
      "receivedDate" .= (1700000000 :: Int),
      "value" .= value,
      "fee" .= ("0.00000100" :: Text)
    ]

-- | The Monero plugin's method, its additionalData carrying the invoice's settled-confirmation threshold when given.
xmrPaid :: Maybe Int -> Text -> [J.Value] -> J.Value
xmrPaid threshold paid payments =
  J.object
    [ "paymentMethodId" .= xmrMethodId,
      "destination" .= ("44AFFq5kSiGBoZ4NMDwYtN18obc8AemS33DBLWs3H7otXft3XjrpDtQGv7SqSsaBYBb98uNbr2VBBEt7f2wfn3RVGQBEP3A" :: Text),
      "amount" .= ("0.32095000" :: Text),
      "rate" .= ("168.25" :: Text),
      "paymentMethodPaid" .= paid,
      "due" .= ("0.00000000" :: Text),
      "payments" .= payments,
      "additionalData" .= J.object (maybe [] (\n -> ["invoiceSettledConfirmationThreshold" .= n]) threshold)
    ]

testConfirmedInvoiceSettled :: IO ()
testConfirmedInvoiceSettled =
  signalOf BSSettled [btcPaid "0.00050000" [paymentOf "Settled" "0.00025000", paymentOf "Processing" "0.00025000"]]
    `shouldBe` Right (Just (SigSettled (btcReceived 5400 (Just "0.00050000") "0.00000000" 50000 25000 2700) (posixSecondsToUTCTime 1700000000)))

testUnconfirmedExtra :: IO ()
testUnconfirmedExtra =
  signalOf BSSettled [btcPaid "0.00550000" [paymentOf "Settled" "0.00050000", paymentOf "Processing" "0.00500000"]]
    `shouldBe` Right (Just (SigSettled (btcReceived 59400 (Just "0.00550000") "0" 550000 50000 5400) (posixSecondsToUTCTime 1700000000)))

-- | The values sum to more than paymentMethodPaid, as a fee BTCPay nets out would; all of it is confirmed, never more.
testConfirmedAllSettled :: IO ()
testConfirmedAllSettled =
  signalOf BSProcessing [btcPaid "0.00049800" [paymentOf "Settled" "0.00025000", paymentOf "Settled" "0.00025000"]]
    `shouldBe` Right (Just (SigFunded (btcReceived 5378 (Just "0.00049800") "0.00050000" 49800 49800 5378) PaidInFull))

-- | 5 + 5 satoshi are 0.54 + 0.54 cents, 2 cents rounded one by one but 1 rounded once.
testConfirmedSettledSum :: IO ()
testConfirmedSettledSum = do
  signalOf BSProcessing [btcPaid "0.00000015" (map (paymentOf "Settled") ["0.00000005", "0.00000005"] <> [paymentOf "Processing" "0.00000005"])]
    `shouldBe` Right (Just (SigFunded (btcReceived 2 (Just "0.00000015") "0.00050000" 15 10 1) PaidInFull))
  signalOf BSProcessing [btcPaid "0.00050000" [paymentOf "Settled" "0.00030000", paymentOf "Settled" "0.00030000", paymentOf "Processing" "0.00010000"]]
    `shouldBe` Right (Just (SigFunded halfMilliBtc PaidInFull))

xmrConfirmed :: Received
xmrConfirmed = withCrypto (\c -> c {crConfirmation = CryptoConfirmed 320950000000 (CurrencyAmount 5400)}) xmrReceived

-- | A Monero payment's own confirmations are not in Greenfield's payment model, so only the invoice's threshold shows one.
testXmrConfirmations :: IO ()
testXmrConfirmations = do
  let settledWith threshold = signalOf BSSettled [xmrPaid threshold "0.32095000" [paymentOf "Settled" "0.32095000"]]
      settled r = Right (Just (SigSettled r (posixSecondsToUTCTime 1700000000)))
  settledWith (Just 0) `shouldBe` settled xmrReceived
  settledWith Nothing `shouldBe` settled xmrReceived
  mapM_ (\n -> settledWith (Just n) `shouldBe` settled xmrConfirmed) [1, 10]

lnPaid :: Text -> Text -> [J.Value] -> J.Value
lnPaid paid due payments =
  J.object
    [ "paymentMethodId" .= lnMethodId,
      "destination" .= lnInvoice,
      "amount" .= ("0.00050000" :: Text),
      "rate" .= ("108000.12" :: Text),
      "paymentMethodPaid" .= paid,
      "due" .= due,
      "payments" .= payments
    ]

lnInvoice :: Text
lnInvoice = "lnbc500u1pfakeinvoicedestinationforthetestsonly"

-- | Lightning at the rate the bodies carry, all of it settled: the cents, the BTC paid and due, and the millisatoshi.
lnReceivedOf :: Word32 -> Text -> Text -> Int64 -> Received
lnReceivedOf cents paid due units =
  RCrypto
    CryptoReceived
      { crAmount = CurrencyAmount cents,
        crPaid = Just paid,
        crDue = Just due,
        crUnits = Just units,
        crInvoicedUnits = Just units,
        crRate = Rate {rateText = "108000.12", rateValue = 108000.12},
        crConfirmation = CryptoConfirmed units (CurrencyAmount cents)
      }

lnReceived :: Received
lnReceived = lnReceivedOf 5400 "0.00050000" "0.00000000" 50000000

testLnConfirmedUnderEveryPolicy :: IO ()
testLnConfirmedUnderEveryPolicy =
  forM_ [Just HighSpeed, Just MediumSpeed, Just LowSpeed, Nothing] $ \policy ->
    (policy, signalUnder policy BSSettled [lnPaid "0.00050000" "0.00000000" [paymentOf "Settled" "0.00050000000"]])
      `shouldBe` (policy, Right (Just (SigSettled lnReceived (posixSecondsToUTCTime 1700000000))))

testLnUnsettledConfirmsNothing :: IO ()
testLnUnsettledConfirmsNothing =
  signalUnder (Just HighSpeed) BSProcessing [lnPaid "0.00050000" "0.00000000" [paymentOf "Processing" "0.00050000000"]]
    `shouldBe` Right (Just (SigFunded (withCrypto (\c -> c {crConfirmation = CryptoConfirmed 0 (CurrencyAmount 0)}) lnReceived) PaidInFull))

testRecordedLnBodies :: IO ()
testRecordedLnBodies = do
  settled <- J.encode <$> fixtureResponse "payment-methods-ln-settled"
  cancelledPaid <- J.encode <$> fixtureResponse "payment-methods-ln-cancelled-paid"
  let received = lnReceivedOf 500 "0.0000463" "0" 4630000
  paymentMethodsSignal readTime ref BSSettled (Just ASNone) (Just MediumSpeed) settled
    `shouldBe` Right (Just (SigSettled received (posixSecondsToUTCTime 1794920747)))
  paymentMethodsSignal readTime ref BSInvalid (Just ASMarked) (Just MediumSpeed) cancelledPaid
    `shouldBe` Right (Just (SigClosed received PaidInFull))

testLnNewPaidInFull :: IO ()
testLnNewPaidInFull = do
  signalOf BSNew [lnPaid "0.00050000" "0.00000000" [paymentOf "Settled" "0.00050000000"]]
    `shouldBe` Right (Just (SigFunded lnReceived PaidInFull))
  signalOf BSNew [lnPaid "0.00000000" "0.00050000" []] `shouldBe` Right Nothing

testLnClosedPaidInFull :: IO ()
testLnClosedPaidInFull =
  forM_ [BSInvalid, BSExpired] $ \status -> do
    let closedWith paid due = signalWith ASMarked status [lnPaid paid due [paymentOf "Settled" (paid <> "000")]]
        fundedOf = \case
          Just (SigClosed _ f) -> Just f
          _ -> Nothing
    (status, closedWith "0.00050000" "0.00000000") `shouldBe` (status, Right (Just (SigClosed lnReceived PaidInFull)))
    (status, fundedOf <$> closedWith "0.00060000" "-0.00010000") `shouldBe` (status, Right (Just PaidInFull))
    (status, fundedOf <$> closedWith "0.00030000" "0.00020000") `shouldBe` (status, Right (Just PaidInPart))

testHighSpeedConfirmsNothing :: IO ()
testHighSpeedConfirmsNothing = do
  let methods = [btcPaid "0.00050000" [paymentOf "Settled" "0.00050000"]]
      settledUnder policy = signalUnder policy BSSettled methods
      unconfirmed = uncreditable UCHighSpeed halfMilliBtc
  mapM_ (\policy -> (policy, settledUnder policy) `shouldBe` (policy, Right (Just (SigSettled unconfirmed (posixSecondsToUTCTime 1700000000))))) [Just HighSpeed, Nothing]
  mapM_ (\policy -> (policy, settledUnder policy) `shouldBe` (policy, Right (Just (SigSettled halfMilliBtc (posixSecondsToUTCTime 1700000000))))) [Just MediumSpeed, Just LowMediumSpeed, Just LowSpeed]
  let turbo = J.object ["id" .= ref, "status" .= ("Settled" :: Text), "checkout" .= J.object ["speedPolicy" .= ("Turbo" :: Text)], "paymentMethods" .= methods]
  lpMoved <$> listSignals readTime (J.encode [turbo]) `shouldBe` Right [(ref, SigSettled unconfirmed (posixSecondsToUTCTime 1700000000))]

testTrailingZeros :: IO ()
testTrailingZeros =
  signalOf BSSettled [btcPaid "0.000500000000" [paymentOf "Settled" "0.0005000000000"]]
    `shouldBe` Right (Just (SigSettled (withCrypto (\c -> c {crPaid = Just "0.000500000000", crDue = Just "0.00050000"}) halfMilliBtc) (posixSecondsToUTCTime 1700000000)))

-- | A badge invoice reads and settles on this signal as before; only a late credit needs the units.
testInvoiceRateAboveZero :: IO ()
testInvoiceRateAboveZero =
  forM_ ["0", "-1"] $ \rate ->
    signalOf BSSettled [withRate rate $ btcPaid "0.00050000" [paymentOf "Settled" "0.00050000"]]
      `shouldBe` Left (ProviderError ("btcpay invoice " <> ref <> ": its rate " <> rate <> " is not above 0"))
  where
    withRate rate = \case
      J.Object o -> J.Object (KM.insert "rate" (J.String rate) o)
      v -> v

testDigitPastUnit :: IO ()
testDigitPastUnit = do
  let uncounted crypto due = withCrypto (\c -> c {crPaid = Just crypto, crDue = Just due, crUnits = Nothing, crConfirmation = Uncreditable UCUncounted}) halfMilliBtc
  signalOf BSSettled [btcPaid "0.000500001" [paymentOf "Settled" "0.000500001"]]
    `shouldBe` Right (Just (SigSettled (uncounted "0.000500001" "0.00050000") (posixSecondsToUTCTime 1700000000)))
  signalOf BSProcessing [btcPaid "0.00050000" [paymentOf "Settled" "0.000250001", paymentOf "Processing" "0.00025000"]]
    `shouldBe` Right (Just (SigFunded (uncounted "0.00050000" "0.00000000") PaidInFull))

testMinorToDecimal :: IO ()
testMinorToDecimal =
  map (minorToDecimal . CurrencyAmount) [0, 5, 99, 100, 700, 4200, 42000, 100000000]
    `shouldBe` ["0.00", "0.05", "0.99", "1.00", "7.00", "42.00", "420.00", "1000000.00"]

readTime :: UTCTime
readTime = posixSecondsToUTCTime 1800000000

ref :: Text
ref = "GREENFIELDINVOICEID"

btcPaid :: Text -> [J.Value] -> J.Value
btcPaid paid payments =
  J.object
    [ "paymentMethodId" .= btcMethodId,
      "destination" .= ("bc1qexampleaddress" :: Text),
      "amount" .= ("0.00050000" :: Text),
      "rate" .= ("108000.12" :: Text),
      "paymentMethodPaid" .= paid,
      "totalPaid" .= ("9.99999999" :: Text),
      "due" .= dueAfter paid,
      "paymentMethodFee" .= ("0.00000500" :: Text),
      "payments" .= payments
    ]

-- | The due each payment figure leaves owed on a 0.00050000 invoice. The dust case does not use
-- the difference between amount and paid, because a partial payment adds a network fee, so a body
-- computed by subtraction would also pass an adapter that subtracted instead of reading the field.
dueAfter :: Text -> Text
dueAfter = \case
  "0.00050000" -> "0.00000000"
  "0.00080000" -> "-0.00030000"
  "0.00550000" -> "-0.00500000"
  "0.00000001" -> "0.00050499"
  _ -> "0.00050000"

payment :: Text -> Integer -> J.Value
payment status receivedDate =
  J.object
    [ "id" .= ("txid" <> T.pack (show receivedDate)),
      "status" .= status,
      "receivedDate" .= receivedDate,
      "value" .= ("0.00025000" :: Text),
      "fee" .= ("0.00000100" :: Text)
    ]

methodsBody :: [J.Value] -> LB.ByteString
methodsBody = J.encode

signalOf :: BTCPayStatus -> [J.Value] -> Either ProviderError (Maybe PaymentSignal)
signalOf = signalUnder (Just MediumSpeed)

-- | Read from an invoice made under the speed policy given, or none.
signalUnder :: Maybe SpeedPolicy -> BTCPayStatus -> [J.Value] -> Either ProviderError (Maybe PaymentSignal)
signalUnder policy status methods = paymentMethodsSignal readTime ref status Nothing policy (methodsBody methods)

signalWith :: AdditionalStatus -> BTCPayStatus -> [J.Value] -> Either ProviderError (Maybe PaymentSignal)
signalWith additional status methods = paymentMethodsSignal readTime ref status (Just additional) (Just MediumSpeed) (methodsBody methods)

-- | BTC at the rate the bodies carry: the cents, crypto and due received, and the satoshi received and confirmed, with the confirmed cents.
btcReceived :: Word32 -> Maybe Text -> Text -> Int64 -> Int64 -> Word32 -> Received
btcReceived cents crypto due units confirmedUnits confirmedCents =
  RCrypto
    CryptoReceived
      { crAmount = CurrencyAmount cents,
        crPaid = crypto,
        crDue = Just due,
        crUnits = Just units,
        crInvoicedUnits = Just 50000,
        crRate = Rate {rateText = "108000.12", rateValue = 108000.12},
        crConfirmation = CryptoConfirmed confirmedUnits (CurrencyAmount confirmedCents)
      }

withCrypto :: (CryptoReceived -> CryptoReceived) -> Received -> Received
withCrypto f = \case
  RCrypto c -> RCrypto (f c)
  card -> card

uncreditable :: Uncreditable -> Received -> Received
uncreditable reason = withCrypto (\c -> c {crConfirmation = Uncreditable reason})

cryptoPaid :: Received -> Maybe Text
cryptoPaid = \case
  RCrypto CryptoReceived {crPaid} -> crPaid
  RCard {} -> Nothing

halfMilliBtc :: Received
halfMilliBtc = btcReceived 5400 (Just "0.00050000") "0.00000000" 50000 50000 5400

halfMilliBtcUnconfirmed :: Received
halfMilliBtcUnconfirmed = withCrypto (\c -> c {crConfirmation = CryptoConfirmed 0 (CurrencyAmount 0)}) halfMilliBtc

nothingReceived :: Text -> Received
nothingReceived due = btcReceived 0 Nothing due 0 0 0

testSettled :: IO ()
testSettled =
  signalOf BSSettled [btcPaid "0.00050000" [payment "Settled" 1700003600, payment "Settled" 1700000000, payment "Processing" 1700007200]]
    `shouldBe` Right (Just (SigSettled halfMilliBtc (posixSecondsToUTCTime 1700003600)))

testSettledManuallyMarked :: IO ()
testSettledManuallyMarked =
  signalOf BSSettled [btcPaid "0.00050000" []]
    `shouldBe` Right (Just (SigSettled halfMilliBtc readTime))

testProcessing :: IO ()
testProcessing =
  signalOf BSProcessing [btcPaid "0.00050000" [payment "Processing" 1700000000]]
    `shouldBe` Right (Just (SigFunded halfMilliBtcUnconfirmed PaidInFull))

testClosed :: IO ()
testClosed = do
  signalOf BSExpired [btcPaid "0.00050000" [payment "Processing" 1700000000]]
    `shouldBe` Right (Just (SigClosed halfMilliBtcUnconfirmed PaidInPart))
  signalOf BSInvalid [btcPaid "0.00000000" []]
    `shouldBe` Right (Just (SigClosed (nothingReceived "0.00050000") PaidInPart))

-- | BTCPay keeps a late-paid invoice Expired, or Invalid after a cancel, and says the whole amount arrived only by these;
-- its paid amount counts unconfirmed payments, so a due at 0 or less alone is in part.
testClosedPaidInFull :: IO ()
testClosedPaidInFull = do
  let verdict additional status paid = (\case Right (Just (SigClosed _ f)) -> Just f; _ -> Nothing) (signalWith additional status [btcPaid paid [payment "Settled" 1700000000]])
  verdict ASPaidLate BSExpired "0.00025000" `shouldBe` Just PaidInFull
  verdict ASPaidOver BSInvalid "0.00025000" `shouldBe` Just PaidInFull
  verdict ASNone BSExpired "0.00050000" `shouldBe` Just PaidInPart
  verdict ASMarked BSInvalid "0.00080000" `shouldBe` Just PaidInPart
  verdict ASPaidPartial BSExpired "0.00025000" `shouldBe` Just PaidInPart
  verdict ASNone BSInvalid "0.00025000" `shouldBe` Just PaidInPart
  verdict ASNone BSExpired "0.00000000" `shouldBe` Just PaidInPart

testOverpaidDueIsZero :: IO ()
testOverpaidDueIsZero = do
  let overpaid = btcReceived 8640 (Just "0.00080000") "0" 80000 80000 8640
  signalOf BSSettled [btcPaid "0.00080000" []] `shouldBe` Right (Just (SigSettled overpaid readTime))
  signalWith ASPaidOver BSExpired [btcPaid "0.00080000" []] `shouldBe` Right (Just (SigClosed (withCrypto (\c -> c {crConfirmation = CryptoConfirmed 0 (CurrencyAmount 0)}) overpaid) PaidInFull))

testNewWithPayment :: IO ()
testNewWithPayment =
  signalOf BSNew [btcPaid "0.00050000" [payment "Processing" 1700000000]]
    `shouldBe` Right (Just (SigFunded halfMilliBtcUnconfirmed PaidInPart))

testNewWithDust :: IO ()
testNewWithDust =
  signalOf BSNew [btcPaid "0.00000001" [payment "Processing" 1700000000]]
    `shouldBe` Right (Just (SigFunded (btcReceived 0 (Just "0.00000001") "0.00050499" 1 0 0) PaidInPart))

testNewWithNothing :: IO ()
testNewWithNothing = signalOf BSNew [btcPaid "0.00000000" []] `shouldBe` Right Nothing

-- | A figure with an absurd exponent parses as a Scientific and then asks for a number with that
-- many digits, which never returns. The test bounds the call with a timeout, since the guard must
-- refuse it before anything rounds or formats it.
testAbsurdExponentIsRefused :: IO ()
testAbsurdExponentIsRefused = do
  answered <- timeout 5000000 (evaluate (signalOf BSSettled [btcPaid "1e1000000000" []]))
  case answered of
    Nothing -> expectationFailure "a decimal with a billion-digit exponent was not refused"
    Just r -> r `shouldSatisfy` namesInError "exponent out of range"

-- | BTCPay sends `receivedDate` as a bare JSON number, so the same absurd figure must be refused
-- in that form too, and the refusal must not format it on the way out or the guard rebuilds it.
testAbsurdExponentAsANumberIsRefused :: IO ()
testAbsurdExponentAsANumberIsRefused = do
  let huge = J.Number (scientific 1 1000000000)
      method =
        J.object
          [ "paymentMethodId" .= btcMethodId,
            "destination" .= ("bc1qexampleaddress" :: Text),
            "amount" .= huge,
            "rate" .= ("108000.12" :: Text),
            "paymentMethodPaid" .= ("0.00050000" :: Text),
            "due" .= ("0.00000000" :: Text),
            "paymentMethodFee" .= ("0.00000500" :: Text),
            "payments" .= ([] :: [J.Value])
          ]
  answered <- timeout 5000000 (evaluate (signalOf BSSettled [method]))
  case answered of
    Nothing -> expectationFailure "a JSON number with a billion-digit exponent was not refused"
    Just r -> r `shouldSatisfy` namesInError "exponent out of range"

testLongRateIsAccepted :: IO ()
testLongRateIsAccepted =
  signalOf BSSettled [longRate] `shouldSatisfy` \case
    Right (Just SigSettled {}) -> True
    _ -> False
  where
    longRate =
      J.object
        [ "paymentMethodId" .= btcMethodId,
          "destination" .= ("bc1qexampleaddress" :: Text),
          "amount" .= ("0.00050000" :: Text),
          "rate" .= ("0.3333333333333333333333333333" :: Text),
          "paymentMethodPaid" .= ("0.00050000" :: Text),
          "due" .= ("0.00000000" :: Text),
          "paymentMethodFee" .= ("0.00000500" :: Text),
          "payments" .= ([] :: [J.Value])
        ]

testUnknownStatus :: IO ()
testUnknownStatus = signalOf (BSUnknown "Frobnicated") [btcPaid "0.00050000" []] `shouldSatisfy` namesInError "Frobnicated"

testStatusNames :: IO ()
testStatusNames = do
  let parsed :: J.FromJSON a => J.Value -> Maybe a
      parsed = JT.parseMaybe J.parseJSON
      named :: J.FromJSON a => [Text] -> [Maybe a]
      named = map (parsed . J.String)
  named ["New", "Processing", "Settled", "Expired", "Invalid", "settled", "Complete"]
    `shouldBe` map Just [BSNew, BSProcessing, BSSettled, BSExpired, BSInvalid, BSUnknown "settled", BSUnknown "Complete"]
  named ["Invalid", "Processing", "Settled", "New"] `shouldBe` map Just [BPInvalid, BPProcessing, BPSettled, BPUnknown "New"]
  named ["None", "PaidLate", "PaidPartial", "PaidOver", "Marked", "Invalid", "paidLate"]
    `shouldBe` map Just [ASNone, ASPaidLate, ASPaidPartial, ASPaidOver, ASMarked, ASInvalid, ASUnknown "paidLate"]
  (parsed (J.Number 1) :: Maybe BTCPayStatus, parsed J.Null :: Maybe BTCPayPaymentStatus, parsed (J.Bool True) :: Maybe AdditionalStatus) `shouldBe` (Nothing, Nothing, Nothing)

testNoCompleteStatus :: IO ()
testNoCompleteStatus =
  signalOf (BSUnknown "Complete") [btcPaid "0.00050000" [payment "Settled" 1700000000]] `shouldSatisfy` namesInError "Complete"

testUnknownPaymentMethod :: IO ()
testUnknownPaymentMethod = do
  let ltc = J.object ["paymentMethodId" .= ("LTC-CHAIN" :: Text), "rate" .= ("1" :: Text), "paymentMethodPaid" .= ("0" :: Text)]
  signalOf BSSettled [ltc] `shouldSatisfy` namesInError "LTC-CHAIN"
  signalOf BSSettled [ltc] `shouldSatisfy` namesInError btcMethodId
  signalOf BSSettled [ltc] `shouldSatisfy` namesInError xmrMethodId

testUnreadableResponse :: IO ()
testUnreadableResponse =
  paymentMethodsSignal readTime ref BSSettled Nothing (Just MediumSpeed) "<html>502 Bad Gateway</html>" `shouldSatisfy` namesInError "could not read the response"

namesInError :: Text -> Either ProviderError a -> Bool
namesInError what = \case
  Left e -> what `T.isInfixOf` providerErrorText e
  Right _ -> False

listEntry :: Text -> Text -> Maybe [J.Value] -> J.Value
listEntry invId status methods =
  J.object $
    [ "id" .= invId,
      "status" .= status,
      "additionalStatus" .= ("None" :: Text),
      "amount" .= ("54.00" :: Text),
      "currency" .= ("USD" :: Text),
      "checkout" .= J.object ["speedPolicy" .= ("MediumSpeed" :: Text)]
    ]
      <> maybe [] (\ms -> ["paymentMethods" .= ms]) methods

oursSettled :: J.Value
oursSettled = listEntry ref "Settled" (Just [btcPaid "0.00050000" [payment "Settled" 1700000000]])

oursSettledSignal :: (Text, PaymentSignal)
oursSettledSignal = (ref, SigSettled halfMilliBtc (posixSecondsToUTCTime 1700000000))

movedOnly :: [(Text, PaymentSignal)] -> Either ProviderError ListPass
movedOnly moved = Right ListPass {lpMoved = moved, lpSkipped = []}

skippedReason :: HasCallStack => Either ProviderError ListPass -> IO Text
skippedReason = fmap snd . skipped

skipped :: HasCallStack => Either ProviderError ListPass -> IO (Maybe Text, Text)
skipped = \case
  Right ListPass {lpSkipped = [skip]} -> pure skip
  other -> failWith ("expected exactly one skipped invoice, got " <> show other)

testListSkipsUnknownStatus :: IO ()
testListSkipsUnknownStatus = do
  let alien = listEntry "SOMEONEELSESINVOICE" "Frobnicated" (Just [btcPaid "0.00050000" []])
      r = listSignals readTime (J.encode [alien, oursSettled])
  lpMoved <$> r `shouldBe` Right [oursSettledSignal]
  (skippedRef, reason) <- skipped r
  reason `shouldSatisfy` T.isInfixOf "Frobnicated"
  reason `shouldSatisfy` T.isInfixOf "SOMEONEELSESINVOICE"
  skippedRef `shouldBe` Just "SOMEONEELSESINVOICE"

-- | Each invoice is decoded on its own, not the whole page at once, because XMR payments come from
-- a BTCPay plugin and one malformed entry must not stop every other invoice settling on every pass.
testListSkipsUnparseable :: IO ()
testListSkipsUnparseable = do
  let noStatus =
        J.object
          [ "paymentMethodId" .= btcMethodId,
            "destination" .= ("bc1qexampleaddress" :: Text),
            "amount" .= ("0.00050000" :: Text),
            "rate" .= ("108000.12" :: Text),
            "paymentMethodPaid" .= ("0.00050000" :: Text),
            "due" .= ("0.00000000" :: Text),
            "paymentMethodFee" .= ("0.00000500" :: Text),
            "payments" .= [J.object ["receivedDate" .= (1700000000 :: Int)]]
          ]
      broken = listEntry "MALFORMEDINVOICE" "Settled" (Just [noStatus])
      r = listSignals readTime (J.encode [broken, oursSettled])
  lpMoved <$> r `shouldBe` Right [oursSettledSignal]
  (skippedRef, reason) <- skipped r
  skippedRef `shouldBe` Just "MALFORMEDINVOICE"
  reason `shouldSatisfy` T.isInfixOf "status"

testListSkipsUnknownMethod :: IO ()
testListSkipsUnknownMethod = do
  let ltc =
        J.object
          [ "paymentMethodId" .= ("BTC-LNURL" :: Text),
            "rate" .= ("108000.12" :: Text),
            "paymentMethodPaid" .= ("0.00050000" :: Text),
            "payments" .= ([] :: [J.Value])
          ]
      alien = listEntry "SOMEONEELSESINVOICE" "Settled" (Just [ltc])
      r = listSignals readTime (J.encode [alien, oursSettled])
  lpMoved <$> r `shouldBe` Right [oursSettledSignal]
  skippedReason r >>= (`shouldSatisfy` T.isInfixOf "BTC-LNURL")

testListFailsWithoutPaymentMethods :: IO ()
testListFailsWithoutPaymentMethods = do
  listSignals readTime (J.encode [listEntry ref "Settled" Nothing]) `shouldSatisfy` namesInError "paymentMethods"

testListSkipsWithoutId :: IO ()
testListSkipsWithoutId = do
  let noId = J.object ["status" .= ("Settled" :: Text), "paymentMethods" .= [btcPaid "0.00050000" []]]
      r = listSignals readTime (J.encode [oursSettled, noId])
  lpMoved <$> r `shouldBe` Right [oursSettledSignal]
  (skippedRef, reason) <- skipped r
  skippedRef `shouldBe` Nothing
  reason `shouldSatisfy` T.isInfixOf "id"

testListFailsOnUnreadableBody :: IO ()
testListFailsOnUnreadableBody =
  listSignals readTime "<html>502 Bad Gateway</html>" `shouldSatisfy` namesInError "could not read the response"

testListClosedPaidLate :: IO ()
testListClosedPaidLate = do
  let paidLate = case listEntry ref "Expired" (Just [btcPaid "0.00025000" []]) of
        J.Object o -> J.Object (KM.insert "additionalStatus" (J.String "PaidLate") o)
        other -> other
      quarter = btcReceived 2700 (Just "0.00025000") "0.00050000" 25000 0 0
  lpMoved <$> listSignals readTime (J.encode [paidLate]) `shouldBe` Right [(ref, SigClosed quarter PaidInFull)]

testReadsPaymentMethodPaid :: IO ()
testReadsPaymentMethodPaid = do
  signalOf BSSettled [btcPaid "0.00050000" [payment "Settled" 1700000000]]
    `shouldBe` Right (Just (SigSettled halfMilliBtc (posixSecondsToUTCTime 1700000000)))
  signalOf BSNew [btcPaid "0.00000000" []] `shouldBe` Right Nothing

testCryptoAmountVerbatim :: IO ()
testCryptoAmountVerbatim =
  case signalOf BSProcessing [btcPaid "0.00050000" []] of
    Right (Just (SigFunded r _)) -> cryptoPaid r `shouldBe` Just "0.00050000"
    other -> expectationFailure ("expected SigFunded, got " <> show other)

testExactDecimalMultiplication :: IO ()
testExactDecimalMultiplication = do
  let atRateOne paid =
        J.object
          [ "paymentMethodId" .= btcMethodId,
            "rate" .= ("1" :: Text),
            "paymentMethodPaid" .= (paid :: Text),
            "payments" .= ([] :: [J.Value])
          ]
  case signalOf BSProcessing [atRateOne "0.545"] of
    Right (Just (SigFunded r _)) -> receivedAmount r `shouldBe` CurrencyAmount 54
    other -> expectationFailure ("expected SigFunded, got " <> show other)

-- The exponent gate bounds how long a figure may be, not how large, so a negative or eleven-digit
-- value still reaches the conversion. Unclamped, both wrap Word32 into a positive amount that reads
-- as money received, and the invoice then holds against every sweep and answers every cancel funded.
testAbsurdAmountIsClamped :: IO ()
testAbsurdAmountIsClamped = do
  chargeFor "-1" `shouldBe` Just (CurrencyAmount 0)
  chargeFor "99999999999" `shouldBe` Just (CurrencyAmount 4294967295)
  where
    chargeFor paid = case signalOf BSProcessing [atRateOne paid] of
      Right (Just (SigFunded r _)) -> Just (receivedAmount r)
      _ -> Nothing
    atRateOne paid =
      J.object
        [ "paymentMethodId" .= btcMethodId,
          "rate" .= ("1" :: Text),
          "paymentMethodPaid" .= (paid :: Text),
          "payments" .= ([] :: [J.Value])
        ]

testNumberAsWellAsString :: IO ()
testNumberAsWellAsString = do
  let asNumbers =
        "[{\"paymentMethodId\":\"BTC-CHAIN\",\"rate\":108000.12,\"paymentMethodPaid\":0.00050000,\
        \\"payments\":[{\"status\":\"Settled\",\"receivedDate\":1700000000}]}]"
  case paymentMethodsSignal readTime ref BSSettled Nothing (Just MediumSpeed) asNumbers of
    Right (Just (SigSettled r t)) -> do
      receivedAmount r `shouldBe` CurrencyAmount 5400
      cryptoPaid r `shouldBe` Just "0.00050000"
      t `shouldBe` posixSecondsToUTCTime 1700000000
    other -> expectationFailure ("expected SigSettled, got " <> show other)

secret :: Text
secret = "3d8f5c6a2b1e4f7089abcdef01234567"

verifyEvent :: [Header] -> LB.ByteString -> Either WebhookError (Maybe Text)
verifyEvent hdrs body = verifyBTCPaySig secret hdrs (LB.toStrict body)

testWebhookAccepts :: IO ()
testWebhookAccepts =
  mapM_
    (\t -> let b = webhookEvent t ref in verifyEvent (webhookSigHeader secret b) b `shouldBe` Right (Just ref))
    ["InvoiceProcessing", "InvoiceSettled", "InvoiceExpired", "InvoiceInvalid", "InvoiceReceivedPayment", "InvoicePaymentSettled"]

testWebhookHeaderCase :: IO ()
testWebhookHeaderCase = do
  let b = webhookEvent "InvoiceSettled" ref
  verifyEvent [("btcpay-sig", "sha256=" <> webhookHexSig secret b)] b `shouldBe` Right (Just ref)

testWebhookUppercaseHex :: IO ()
testWebhookUppercaseHex = do
  let b = webhookEvent "InvoiceSettled" ref
  verifyEvent [("BTCPay-Sig", "sha256=" <> B8.map toUpper (webhookHexSig secret b))] b `shouldBe` Right (Just ref)

testWebhookIgnoresOtherType :: IO ()
testWebhookIgnoresOtherType = do
  let b = webhookEvent "InvoiceCreated" ref
  verifyEvent (webhookSigHeader secret b) b `shouldBe` Right Nothing

testWebhookIgnoresUnreadableBody :: IO ()
testWebhookIgnoresUnreadableBody = do
  let b = "{\n  \"type\": \"InvoiceSettled\"\n}\n"
  verifyEvent (webhookSigHeader secret b) b `shouldBe` Right Nothing

testWebhookWrongSecret :: IO ()
testWebhookWrongSecret = do
  let b = webhookEvent "InvoiceSettled" ref
  verifyEvent (webhookSigHeader "3d8f5c6a2b1e4f7089abcdef01234568" b) b `shouldSatisfy` isRefused

testWebhookReserialised :: IO ()
testWebhookReserialised = do
  let b = webhookEvent "InvoiceSettled" ref
      reserialised = maybe "" J.encode (J.decode b :: Maybe J.Value)
  reserialised `shouldNotBe` b
  verifyEvent (webhookSigHeader secret b) reserialised `shouldSatisfy` isRefused

testWebhookMalformed :: IO ()
testWebhookMalformed = do
  let b = webhookEvent "InvoiceSettled" ref
  verifyEvent [] b `shouldSatisfy` isRefused
  verifyEvent [("BTCPay-Sig", "")] b `shouldSatisfy` isRefused
  verifyEvent [("BTCPay-Sig", webhookHexSig secret b)] b `shouldSatisfy` isRefused
  verifyEvent [("BTCPay-Sig", "sha512=" <> webhookHexSig secret b)] b `shouldSatisfy` isRefused
  verifyEvent [("BTCPay-Sig", "sha256=not hex at all")] b `shouldSatisfy` isRefused
  verifyEvent [("BTCPay-Sig", "sha256=")] b `shouldSatisfy` isRefused

isRefused :: Either WebhookError a -> Bool
isRefused = \case
  Left (WebhookError _) -> True
  _ -> False

btcAddress, xmrAddress :: Text
btcAddress = "bc1qar0srrr7xfkvy5l643lydnw9re59gtzzwf5mdq"
xmrAddress = "44AFFq5kSiGBoZ4NMDwYtN18obc8AemS33DBLWs3H7otXft3XjrpDtQGv7SqSsaBYBb98uNbr2VBBEt7f2wfn3RVGQBEP3A"

fixtureSettledAt :: UTCTime
fixtureSettledAt = posixSecondsToUTCTime 1700003600

listSettledRef, listProcessingRef :: Text
listSettledRef = "SettledInvoiceRefAAAA"
listProcessingRef = "ProcessingInvoiceRefB"

xmrReceived :: Received
xmrReceived =
  RCrypto
    CryptoReceived
      { crAmount = CurrencyAmount 5400,
        crPaid = Just "0.32095000",
        crDue = Just "0.00000000",
        crUnits = Just 320950000000,
        crInvoicedUnits = Just 320950000000,
        crRate = Rate {rateText = "168.25", rateValue = 168.25},
        crConfirmation = Uncreditable UCNoConfirmationShown
      }

fiftyFourDollars :: OrderDraft
fiftyFourDollars =
  OrderDraft
    { odAmount = CurrencyAmount 5400,
      odCurrency = "usd",
      odReference = "badge:0x01"
    }

exampleCeiling :: Int
exampleCeiling = 20000000

failWith :: HasCallStack => String -> IO a
failWith msg = expectationFailure msg >> error msg

withProvider :: HasCallStack => (FakeBTCPay -> Provider -> IO a) -> IO a
withProvider = withProviderConfigured id

withProviderConfigured :: HasCallStack => (BTCPayConfig -> BTCPayConfig) -> (FakeBTCPay -> Provider -> IO a) -> IO a
withProviderConfigured configure action =
  bounded $ withFakeBTCPay $ \fake -> btcpayProvider (configure (fbConfig fake)) >>= action fake
  where
    bounded act = timeout exampleCeiling act >>= maybe (failWith "the fake greenfield did not answer within 20s") pure

createdInvoice :: HasCallStack => Provider -> ServicePaymentMethod -> IO ProviderInvoice
createdInvoice p spm =
  pCreateInvoice p spm fiftyFourDollars >>= \case
    Right inv -> pure inv
    Left e -> failWith ("expected an invoice, got " <> show e)

testFakeCreatesBtc :: IO ()
testFakeCreatesBtc = withProvider $ \fake p -> do
  ProviderInvoice {piProviderRef, piDestination} <- createdInvoice p (SPMCrypto CCBtc)
  fakeInvoiceIds fake `shouldReturn` [piProviderRef]
  piDestination `shouldBe` SPDCrypto CCBtc btcAddress "0.00050000"
  ms <- apiRequests fake "GET" ["invoices", piProviderRef, "payment-methods"]
  length ms `shouldBe` 1

testFakeCreatesCoin :: CryptoCurrency -> Text -> Text -> Text -> IO ()
testFakeCreatesCoin coin destination amount methodId = withProvider $ \fake p -> do
  ProviderInvoice {piProviderRef, piDestination} <- createdInvoice p (SPMCrypto coin)
  piDestination `shouldBe` SPDCrypto coin destination amount
  posts <- apiRequests fake "POST" ["invoices"]
  case posts of
    [created] -> chosenPaymentMethods (frBody created) `shouldBe` Just [methodId]
    _ -> expectationFailure ("expected one create, got " <> show (length posts))
  fakeInvoiceIds fake `shouldReturn` [piProviderRef]

chosenPaymentMethods :: LB.ByteString -> Maybe [Text]
chosenPaymentMethods body = case J.decode body of
  Just (J.Object o) | Just (J.Object c) <- KM.lookup "checkout" o -> case KM.lookup "paymentMethods" c of
    Just v -> case J.fromJSON v of
      J.Success ms -> Just ms
      J.Error _ -> Nothing
    Nothing -> Nothing
  _ -> Nothing

testFakeSendsApiKey :: IO ()
testFakeSendsApiKey = withProvider $ \fake p -> do
  _ <- createdInvoice p (SPMCrypto CCBtc)
  _ <- pListOpen p
  rs <- fakeRequests fake
  length rs `shouldBe` 4
  map (lookup hAuthorization . frHeaders) rs
    `shouldBe` replicate 4 (Just ("token " <> TE.encodeUtf8 fakeApiKey))

testFakeAsksEnabledMethods :: IO ()
testFakeAsksEnabledMethods = withProvider $ \fake _ ->
  map (lookup "onlyEnabled" . frQuery) <$> apiRequests fake "GET" ["payment-methods"] `shouldReturn` [Just (Just "true")]

testFakeWrongApiKey :: IO ()
testFakeWrongApiKey = withProviderConfigured (\c -> c {bApiKey = "not-the-api-key"}) $ \fake p -> do
  r <- pCreateInvoice p (SPMCrypto CCBtc) fiftyFourDollars
  r `shouldSatisfy` namesInError "401"
  rd <- pReadInvoice p "FakeInvoiceRef0001"
  rd `shouldSatisfy` namesInError "401"
  rs <- fakeRequests fake
  length rs `shouldBe` 3
  fakeInvoiceIds fake `shouldReturn` []

testFakeCreateBody :: IO ()
testFakeCreateBody = withProvider $ \fake p -> do
  _ <- createdInvoice p (SPMCrypto CCBtc)
  posts <- apiRequests fake "POST" ["invoices"]
  case posts of
    [created] ->
      J.decode (frBody created)
        `shouldBe` Just
          ( J.object
              [ "amount" .= ("54.00" :: Text),
                "currency" .= ("USD" :: Text),
                "metadata" .= J.object ["orderId" .= ("badge:0x01" :: Text)],
                "checkout"
                  .= J.object
                    [ "expirationMinutes" .= fakeExpiryMinutes,
                      "speedPolicy" .= ("MediumSpeed" :: Text),
                      "paymentTolerance" .= (0.5 :: Double),
                      "paymentMethods" .= ([btcMethodId] :: [Text]),
                      "lazyPaymentMethods" .= False
                    ]
              ]
          )
    _ -> expectationFailure ("expected one create, got " <> show (length posts))

testFakeLifecycle :: IO ()
testFakeLifecycle = withProvider $ \fake p -> do
  ProviderInvoice {piProviderRef = invRef} <- createdInvoice p (SPMCrypto CCBtc)
  pReadInvoice p invRef `shouldReturn` Right Nothing
  setInvoiceState fake invRef ["paymentMethodPaid" .= ("0.00025000" :: Text)]
  pReadInvoice p invRef
    `shouldReturn` Right (Just (SigFunded quarterMilliBtc PaidInPart))
  setInvoiceState fake invRef ["status" .= ("Processing" :: Text), "additionalStatus" .= ("PaidPartial" :: Text)]
  pReadInvoice p invRef
    `shouldReturn` Right (Just (SigFunded quarterMilliBtc PaidInFull))
  setInvoiceState fake invRef ["status" .= ("Settled" :: Text), "paymentMethodPaid" .= ("0.00050000" :: Text)]
  pReadInvoice p invRef `shouldReturn` Right (Just (SigSettled halfMilliBtc fixtureSettledAt))
  details <- apiRequests fake "GET" ["invoices", invRef]
  methods <- apiRequests fake "GET" ["invoices", invRef, "payment-methods"]
  (length details, length methods) `shouldBe` (4, 5)

quarterMilliBtc :: Received
quarterMilliBtc = btcReceived 2700 (Just "0.00025000") "0.00000000" 25000 0 0

testFakeClosed :: IO ()
testFakeClosed = withProvider $ \fake p -> do
  ProviderInvoice {piProviderRef = invRef} <- createdInvoice p (SPMCrypto CCBtc)
  setInvoiceState fake invRef ["status" .= ("Expired" :: Text), "paymentMethodPaid" .= ("0.00050000" :: Text)]
  pReadInvoice p invRef `shouldReturn` Right (Just (SigClosed halfMilliBtcUnconfirmed PaidInPart))
  setInvoiceState fake invRef ["status" .= ("Invalid" :: Text), "paymentMethodPaid" .= ("0.00000000" :: Text)]
  pReadInvoice p invRef `shouldReturn` Right (Just (SigClosed (nothingReceived "0.00050000") PaidInPart))
  setInvoiceState fake invRef ["status" .= ("Expired" :: Text), "additionalStatus" .= ("PaidLate" :: Text), "paymentMethodPaid" .= ("0.00025000" :: Text), "due" .= ("0.00025000" :: Text)]
  pReadInvoice p invRef `shouldReturn` Right (Just (SigClosed (btcReceived 2700 (Just "0.00025000") "0.00025000" 25000 0 0) PaidInFull))

testFakeUnknownStatus :: IO ()
testFakeUnknownStatus = withProvider $ \fake p -> do
  ProviderInvoice {piProviderRef = invRef} <- createdInvoice p (SPMCrypto CCBtc)
  setInvoiceState fake invRef ["status" .= ("Frobnicated" :: Text)]
  r <- pReadInvoice p invRef
  r `shouldSatisfy` namesInError "Frobnicated"

testFakePaymentMethodPaid :: IO ()
testFakePaymentMethodPaid = withProvider $ \fake p -> do
  totalPaidStaysDistinguishable "payment-methods-btc"
  ProviderInvoice {piProviderRef = invRef} <- createdInvoice p (SPMCrypto CCBtc)
  setInvoiceState fake invRef ["status" .= ("Settled" :: Text), "paymentMethodPaid" .= ("0.00050000" :: Text)]
  pReadInvoice p invRef `shouldReturn` Right (Just (SigSettled halfMilliBtc fixtureSettledAt))

testFakeCreate500 :: IO ()
testFakeCreate500 = withProvider $ \fake p -> do
  failNextCalls fake 1 500
  r <- pCreateInvoice p (SPMCrypto CCBtc) fiftyFourDollars
  r `shouldSatisfy` namesInError "500"
  fakeInvoiceIds fake `shouldReturn` []

testFakeCreatePostFailure :: IO ()
testFakeCreatePostFailure = withProvider $ \fake p -> do
  failAfterCalls 1 fake 1 500
  r <- pCreateInvoice p (SPMCrypto CCBtc) fiftyFourDollars
  r `shouldSatisfy` namesInError "500"
  [created] <- fakeInvoiceIds fake
  r `shouldSatisfy` namesInError ("; invoice " <> created <> " is cancelled")
  map frBody <$> apiRequests fake "POST" ["invoices", created, "status"] `shouldReturn` [J.encode (J.object ["status" .= ("Invalid" :: Text)])]

testFakeCreatePostFailureUncancelled :: IO ()
testFakeCreatePostFailureUncancelled = withProvider $ \fake p -> do
  failAfterCalls 1 fake 2 500
  r <- pCreateInvoice p (SPMCrypto CCBtc) fiftyFourDollars
  [created] <- fakeInvoiceIds fake
  r `shouldSatisfy` namesInError ("; invoice " <> created <> " is left open, as its cancel failed: cancel invoice failed: HTTP 500")
  length <$> apiRequests fake "POST" ["invoices", created, "status"] `shouldReturn` 1

testFakeCreateWrongMethod :: IO ()
testFakeCreateWrongMethod = withProvider $ \fake p -> do
  usePaymentMethodsFixture fake "payment-methods-xmr"
  r <- pCreateInvoice p (SPMCrypto CCBtc) fiftyFourDollars
  r `shouldSatisfy` namesInError "offers no BTC-CHAIN"
  r `shouldSatisfy` namesInError "XMR-CHAIN"

testFakeCreateNoDestination :: IO ()
testFakeCreateNoDestination = withProvider $ \fake p -> do
  usePaymentMethodsFixture fake "payment-methods-no-destination"
  r <- pCreateInvoice p (SPMCrypto CCBtc) fiftyFourDollars
  r `shouldSatisfy` namesInError "has no destination"

testFakeCreateNoAmount :: IO ()
testFakeCreateNoAmount = withProvider $ \fake p -> do
  usePaymentMethodsFixture fake "payment-methods-no-amount"
  r <- pCreateInvoice p (SPMCrypto CCBtc) fiftyFourDollars
  r `shouldSatisfy` namesInError "has no amount"

testFakeOversizeAnswer :: IO ()
testFakeOversizeAnswer = withProvider $ \fake p -> do
  ProviderInvoice {piProviderRef = invRef} <- createdInvoice p (SPMCrypto CCBtc)
  answerOversize fake True
  pReadInvoice p invRef >>= (`shouldSatisfy` namesInError "over 10485760 bytes")
  answerOversize fake False
  pReadInvoice p invRef >>= \case
    Right _ -> pure ()
    Left e -> expectationFailure ("the next read must recover, and got " <> show e)

testFakeStalledAnswer :: IO ()
testFakeStalledAnswer = withProviderConfigured (\cfg -> cfg {bTimeoutMicros = 300000, bCheckoutTimeoutMicros = 900000}) $ \fake p -> do
  ProviderInvoice {piProviderRef = invRef} <- createdInvoice p (SPMCrypto CCBtc)
  answerStalled fake True
  start <- getCurrentTime
  pReadInvoice p invRef `shouldReturn` Left (ProviderTimeout "read invoice")
  readEnd <- getCurrentTime
  pCreateInvoice p (SPMCrypto CCBtc) fiftyFourDollars >>= (`shouldSatisfy` namesInError "create invoice failed: timed out")
  createEnd <- getCurrentTime
  diffUTCTime readEnd start `shouldSatisfy` (< 0.9)
  diffUTCTime createEnd readEnd `shouldSatisfy` (>= 0.9)
  diffUTCTime createEnd start `shouldSatisfy` (< 3)
  answerStalled fake False
  pReadInvoice p invRef >>= \case
    Right _ -> pure ()
    Left e -> expectationFailure ("the next read must recover, and got " <> show e)

testFakeRead500 :: IO ()
testFakeRead500 = withProvider $ \fake p -> do
  ProviderInvoice {piProviderRef = invRef} <- createdInvoice p (SPMCrypto CCBtc)
  setInvoiceState fake invRef ["status" .= ("Settled" :: Text), "paymentMethodPaid" .= ("0.00050000" :: Text)]
  failNextCalls fake 1 500
  r <- pReadInvoice p invRef
  r `shouldSatisfy` namesInError "500"
  pReadInvoice p invRef `shouldReturn` Right (Just (SigSettled halfMilliBtc fixtureSettledAt))

testProviderCallReset :: IO ()
testProviderCallReset = withResetServer $ \url -> do
  manager <- newTlsManager
  (headers, r) <- providerCall manager 5000000 "read invoice" (T.pack url) id
  headers `shouldBe` []
  r `shouldSatisfy` either (not . isTimeout) (const False)

testFakeWebhookSecretWiring :: IO ()
testFakeWebhookSecretWiring = withProvider $ \fake p -> do
  let configured = bWebhookSecret (fbConfig fake)
      b = webhookEvent "InvoiceSettled" ref
  pVerifyWebhook p readTime (webhookSigHeader configured b) (LB.toStrict b) `shouldBe` Right (Just $ WEPayment ref)
  pVerifyWebhook p readTime (webhookSigHeader (configured <> "0") b) (LB.toStrict b) `shouldSatisfy` isRefused

-- | An amount assertion only proves the adapter reads paymentMethodPaid rather than totalPaid while
-- the two differ in the fixture, so this checks that directly.
totalPaidStaysDistinguishable :: HasCallStack => Text -> IO ()
totalPaidStaysDistinguishable name = do
  v <- fixtureResponse name
  case paymentMethodsIn v of
    [] -> expectationFailure (T.unpack name <> " carries no payment method")
    ms -> mapM_ distinguishable ms
  where
    distinguishable m
      | paidNothing m = pure ()
      | otherwise = KM.lookup "totalPaid" m `shouldNotBe` KM.lookup "paymentMethodPaid" m
    paidNothing m = case KM.lookup "paymentMethodPaid" m of
      Just (J.String t) -> (J.decodeStrict (TE.encodeUtf8 t) :: Maybe Scientific) == Just 0
      _ -> False

paymentMethodsIn :: J.Value -> [J.Object]
paymentMethodsIn = \case
  J.Object o -> [o | KM.member "paymentMethodPaid" o] <> concatMap paymentMethodsIn (KM.elems o)
  J.Array vs -> concatMap paymentMethodsIn (toList vs)
  _ -> []

testFixturesGuardTotalPaid :: IO ()
testFixturesGuardTotalPaid =
  mapM_
    totalPaidStaysDistinguishable
    ["payment-methods-btc", "payment-methods-xmr", "payment-methods-ln", "invoice-list", "invoice-list-alien-status", "invoice-list-alien-method"]

-- | With due equal to paymentMethodFee a fixture cannot tell which field the adapter reads, and
-- reading the fee would report a part-paid invoice as covered.
dueStaysDistinguishable :: HasCallStack => Text -> IO ()
dueStaysDistinguishable name = do
  v <- fixtureResponse name
  case paymentMethodsIn v of
    [] -> expectationFailure (T.unpack name <> " carries no payment method")
    ms -> mapM_ distinguishable ms
  where
    distinguishable m = case (KM.lookup "due" m, KM.lookup "paymentMethodFee" m) of
      (Just d, Just f) -> d `shouldNotBe` f
      _ -> pure ()

testFixturesGuardDue :: IO ()
testFixturesGuardDue =
  mapM_
    dueStaysDistinguishable
    ["payment-methods-btc", "payment-methods-xmr", "payment-methods-ln", "invoice-list", "invoice-list-alien-status", "invoice-list-alien-method"]

testFakeRate :: IO ()
testFakeRate = withProvider $ \fake p -> do
  readRate <- maybe (failWith "btcpay offers no current rate") pure (pCurrentRate p)
  readRate CCBtc `shouldReturn` Right (Rate "108000.12" 108000.12)
  setRates fake (J.toJSON [rateEntry "XMR_USD" [] (Just "168.25")])
  readRate CCXmr `shouldReturn` Right (Rate "168.25" 168.25)
  map (lookup "currencyPair" . frQuery) <$> apiRequests fake "GET" ["rates"] `shouldReturn` [Just (Just "BTC_USD"), Just (Just "XMR_USD")]

testFakeRateLn :: IO ()
testFakeRateLn = withProvider $ \fake p -> do
  readRate <- maybe (failWith "btcpay offers no current rate") pure (pCurrentRate p)
  readRate CCLn `shouldReturn` Right (Rate "108000.12" 108000.12)
  map (lookup "currencyPair" . frQuery) <$> apiRequests fake "GET" ["rates"] `shouldReturn` [Just (Just "BTC_USD")]

rateEntry :: Text -> [Text] -> Maybe Text -> J.Value
rateEntry pair errors rate = J.object ["currencyPair" .= pair, "errors" .= errors, "rate" .= rate]

testFakeRateRefusals :: IO ()
testFakeRateRefusals = withProvider $ \fake p -> do
  readRate <- maybe (failWith "btcpay offers no current rate") pure (pCurrentRate p)
  failNextCalls fake 1 500
  readRate CCBtc >>= (`shouldSatisfy` namesInError "HTTP 500")
  let refusedFor answer what = do
        setRates fake (J.toJSON answer)
        readRate CCBtc >>= (`shouldSatisfy` namesInError what)
  refusedFor [rateEntry "XMR_USD" [] (Just "168.25")] "BTC_USD"
  refusedFor [rateEntry "BTC_USD" ["coingecko: rate limited"] Nothing] "rate limited"
  refusedFor [rateEntry "BTC_USD" [] Nothing] "no rate"
  refusedFor [rateEntry "BTC_USD" [] (Just "0")] "not above 0"
  refusedFor [rateEntry "BTC_USD" [] (Just "-108000.12")] "not above 0"

testFakeInvoicePolicy :: IO ()
testFakeInvoicePolicy = withFakeBTCPay $ \fake -> do
  highSpeed <- btcpayProvider (fbConfig fake) {bSpeedPolicy = HighSpeed}
  mediumSpeed <- btcpayProvider (fbConfig fake)
  ProviderInvoice {piProviderRef = madeHigh} <- createdInvoice highSpeed (SPMCrypto CCBtc)
  ProviderInvoice {piProviderRef = madeMedium} <- createdInvoice mediumSpeed (SPMCrypto CCBtc)
  forM_ [madeHigh, madeMedium] $ \r -> setInvoiceState fake r ["status" .= ("Settled" :: Text), "paymentMethodPaid" .= ("0.00050000" :: Text)]
  pReadInvoice mediumSpeed madeHigh `shouldReturn` Right (Just (SigSettled (uncreditable UCHighSpeed halfMilliBtc) fixtureSettledAt))
  pReadInvoice highSpeed madeMedium `shouldReturn` Right (Just (SigSettled halfMilliBtc fixtureSettledAt))

testFakeListMoved :: IO ()
testFakeListMoved = withProvider $ \_ p ->
  pListOpen p
    `shouldReturn` movedOnly
      [ (listSettledRef, SigSettled halfMilliBtc fixtureSettledAt),
        (listProcessingRef, SigFunded xmrReceived PaidInFull)
      ]

testFakeListWindow :: IO ()
testFakeListWindow = withProvider $ \fake p -> do
  askedAt <- getCurrentTime
  _ <- pListOpen p
  answeredAt <- getCurrentTime
  gets <- apiRequests fake "GET" ["invoices"]
  case gets of
    [listed] -> do
      lookup "includePaymentMethods" (frQuery listed) `shouldBe` Just (Just "true")
      case join (lookup "startDate" (frQuery listed)) >>= readMaybe . B8.unpack of
        Nothing -> expectationFailure ("no readable startDate in " <> show (frQuery listed))
        Just sent -> do
          let window = truncate settleWindow + 60 * toInteger fakeExpiryMinutes
              seconds t = floor (utcTimeToPOSIXSeconds t) :: Integer
          sent `shouldSatisfy` \s -> s >= seconds askedAt - window && s <= seconds answeredAt - window
    _ -> expectationFailure ("expected one list request, got " <> show (length gets))

testFakeListAlienStatus :: IO ()
testFakeListAlienStatus = withProvider $ \fake p -> do
  useListFixture fake "invoice-list-alien-status"
  r <- pListOpen p
  lpMoved <$> r `shouldBe` Right [(listSettledRef, SigSettled halfMilliBtc fixtureSettledAt)]
  skippedReason r >>= (`shouldSatisfy` T.isInfixOf "Frobnicated")

testFakeListAlienMethod :: IO ()
testFakeListAlienMethod = withProvider $ \fake p -> do
  useListFixture fake "invoice-list-alien-method"
  r <- pListOpen p
  lpMoved <$> r `shouldBe` Right [(listSettledRef, SigSettled halfMilliBtc fixtureSettledAt)]
  skippedReason r >>= (`shouldSatisfy` T.isInfixOf "BTC-LNURL")

testFakeListNoPaymentMethods :: IO ()
testFakeListNoPaymentMethods = withProvider $ \fake p -> do
  useListFixture fake "invoice-list-no-payment-methods"
  r <- pListOpen p
  r `shouldSatisfy` namesInError "paymentMethods"

testFakeListNoId :: IO ()
testFakeListNoId = withProvider $ \fake p -> do
  useListFixture fake "invoice-list-no-id"
  r <- pListOpen p
  (skippedRef, reason) <- skipped r
  skippedRef `shouldBe` Nothing
  reason `shouldSatisfy` T.isInfixOf "id"
