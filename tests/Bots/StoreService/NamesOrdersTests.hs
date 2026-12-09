{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Bots.StoreService.NamesOrdersTests
  ( namesOrdersTests,
    Ctx (..),
    Order (..),
    withOrders,
    withOrdersVia,
    withOrdersOn,
    withOrdersCancelling,
    withSettings,
    blockedRequests,
    recordingHandlers,
    configured,
    testNamesConfig,
    codesOnly,
    aliceOrder,
    secretOf,
    orderRegistration,
    orderDisputeDays,
    revealOf,
    withReveal,
    fieldsOf,
    fieldsJSON,
    inObject,
    orderTime,
    orderSeconds,
    seconds,
    placeOrder,
    placed,
    post,
    settleNow,
    settled,
    invoiceRegistration,
    registrationOf,
    keyA,
    keyB,
    ownerAText,
    ownerBText,
    yearsDuration,
    codeRoutes,
    issueCode,
    signedCodeBody,
    postRegister,
    registered,
    registrationById,
    registrationsOf,
    advance,
    malformedTerms,
    listName,
    threeYears,
    bakers,
    newerTerms,
    olderTerms,
    communityTerms,
    communityTermsOf,
    termsChanged,
    communityEntry,
    termsEntry,
    otherCommunityTerms,
    listOnChain,
    namesAs,
  )
where

import Bots.StoreService.FakeBTCPay (FakeBTCPay (..), setInvoiceState, withFakeBTCPay)
import Bots.StoreService.FakeEthNode
import Bots.StoreService.FakeHttp (nextFakeId)
import Bots.StoreService.NamesContractsTests (alice, answerRegistered, answerRegistrar, minPriceCentsPerYear, nameExpiresCall, noncesCall, registrarOf, rentPriceAnswer, rentPriceCall, reservedNamesCall)
import Bots.StoreService.NamesStoreTests (btc, codeReg, commitFixture, hashFixture, order, ownerA, ownerB, placeCode, placePaid, reveal, t0)
import Bots.StoreService.WebTests
import Control.Concurrent (ThreadId, myThreadId, threadDelay)
import Control.Concurrent.Async (async, concurrently, wait)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import qualified Control.Exception as E
import Control.Arrow ((&&&))
import Control.Monad (forM_, replicateM_, void)
import Crypto.Random (ChaChaDRG)
import Data.Aeson ((.=))
import qualified Data.Aeson as J
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Pair, parseMaybe)
import qualified Data.ByteArray as BA
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sort)
import qualified Data.Map.Strict as M
import Data.Maybe (fromJust, fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import qualified Data.Text.IO as TIO
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.Word (Word64)
import Network.HTTP.Client (defaultManagerSettings, newManager, responseBody, responseHeaders)
import Network.HTTP.Types (Header, hContentType, status200, status401, status404, status500)
import Network.Wai (Application, requestHeaders, responseLBS, strictRequestBody)
import qualified Network.Wai.Handler.Warp as Warp
import Simplex.Chat.Badges.Code (formatNameCode, nameLength, nameLengthInt, randomNamePrepaidCode)
import Simplex.Chat.Badges.Ledger (addMonths)
import Simplex.Chat.Badges.Types (BadgeCodePaymentStatus (..))
import Simplex.Chat.PaymentService.Types (CardProvider (..), CryptoCurrency (..), CurrencyAmount (..), InvoiceId (..), InvoiceStatus (..), PaymentProvider (..), ServicePaymentDestination (..), ServicePaymentMethod (..))
import Simplex.Messaging.Agent.Store.Common (DBStore, withConnection, withTransaction)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.Secp256k1 (Secp256k1PrivateKey, mkPrivateKey, signRecoverable)
import Simplex.Messaging.Encoding (EncList (..), Encoding (..))
import Simplex.Messaging.Encoding.String (TextEncoding (textDecode), strDecode, strEncode)
import Simplex.Messaging.Eth.Address (Address, addressFromPrivateKey, unAddress)
import Simplex.Messaging.Names.Record (USDCents)
import Simplex.Messaging.SimplexName (LabelHash (..), SimplexTLD (..), labelHash)
import Simplex.Messaging.SystemTime (RoundedSystemTime (..), SystemSeconds, roundedToUTCTime)
import Simplex.Messaging.Util (safeDecodeUtf8, tshow)
import StoreService.Config (ChainConfig (..), NamesConfig (..), NodeConfig (..), SaleConfig (..), ServiceConfig (..), providerTimeoutMicros)
import StoreService.Names.Abi (AbiValue (..), abiBytes, abiTuple, hex, selector, uint256)
import StoreService.Names.Chain (Hex32 (..), TxHash (..))
import StoreService.Names.Contracts (Contracts (ctDeadline, ctViewSlots), newContracts)
import StoreService.Names.Codes (CodeRefusal (..), prepaidCodeHash)
import StoreService.Names.Community (AcceptanceAsked (..))
import StoreService.Names.Orders (OrdersEnv (..))
import qualified StoreService.Names.Orders as Orders
import StoreService.Names.Phases (RegistrationId (..), awaitChange, newPhases)
import StoreService.Names.Registration (DisputeDays, Registration (..), acceptanceDigest, makeCommitment, methodDisputeDays, minDisputeDays, policyDomain, registerIntentDigest, sponsorDomain, termsKind)
import StoreService.Group.Command (SaleCmd (..))
import StoreService.Names.Sale (SaleState (..), newSaleState, openSale, testerOrdersCap, waitingPerAddress, waitingPerNetwork)
import StoreService.Names.Signatures (AgreedTerms (..), NameCommandTag (..), OrderFields (..), RequestKeyBinding (..), orderMessage, parseChecksumAddress, personalDigest, requestMessage)
import StoreService.Names.Store
import StoreService.Names.Turns (newTurns, withCodeTurn)
import StoreService.Names.Unavailable (ListRefusal (..), addUnavailable, matchesEntry, normalizedName, readUnavailable, removeUnavailable, unavailableName)
import StoreService.Names.View (PaidWith (PWInvoice), PhaseView (PVClosed, PVCommitted, PVEnded, PVFailed, PVRegistered, PVScreening, PVTaken, PVUnpaid), RegistrationView (..), Signing (SAwaiting, SLapsed, SSigned), ToSign (TSRead, TSUnread), addressText, phaseView, readToSign, registrationView, toRegistrationView)
import StoreService.Orders (Release (..), cancelNameInvoices, cancelOpenInvoice, expireOverdue, finishScreening, settleOrder, settleOrderAs)
import StoreService.Providers.BitcoinNode (payerHashes, scriptHash)
import StoreService.Poller (cleanupInterval, cleanupReadsPerPass, cleanupUnpaid, drainHints, newPollerEnv, newReadHints, queueReadHint, runOnePass, unpaidRetention)
import StoreService.Providers.BTCPay (btcpayProvider)
import StoreService.Service (runSaleCmd)
import StoreService.Providers (Funded (..), Methods (..), OrderDraft (..), PaymentSignal (..), Provider (..), ProviderError (..), ProviderInvoice (..), checkMethods, methodFailed, newMethods)
import StoreService.Sanctions (ListedAddress (..), ListedHash (..), Sanctions (..), SanctionsList (..), Screening (..), newSanctions, parseSanctions, sanctionsPass, screenOwner)
import StoreService.Store.Invoices (CreateError (..), InvoiceKind (..), InvoicePayment (..), InvoiceProduct (..), InvoiceRow (..), NewInvoice (..), OverdueInvoice (..), createInvoiceRows, getInvoice, getInvoiceByProviderRef, overdueInvoices, unpaidRefs)
import StoreService.Waiters (Waiters, newWaiters)
import StoreService.Web.Http (HttpEnv (..), Limit (..), codeLimit, invoicesLimit, saltedKey, takeToken)
import StoreService.Web.Names (Route (..), namesApp)
import StoreService.Web.Names.Codes (codeCheckHandler)
import StoreService.Web.Names.Orders (Invoicing (..), invoiceWaiting, legacyCodeOrderHandler)
import StoreService.Web.Names.Queue (QueueStep (..), queuePass)
import StoreService.Web.Server (WebEnv (..), newWebEnv, webApp, webSettings)
import System.Directory (createDirectoryIfMissing, removeFile, setModificationTime)
import System.Timeout (timeout)
import Test.Hspec
import UnliftIO.Temporary (withTempDirectory)

namesOrdersTests :: Spec
namesOrdersTests = describe "StoreService names: orders" $ do
  describe "paid orders" $ do
    it "places an order as an unpaid live registration and answers the name invoice view, recorded for the page" testPaidOrder
    it "answers an exact resend with its invoice, also with a new timestamp and signature, and refuses one signed outside the timestamp window" testExactResend
    it "answers an exact resend after its order went past unpaid, before any chain read" testResendPastUnpaid
    it "reads an exact resend's unpaid invoice past its expiry as expired, and its lapsed commitment as lapsed, writing neither" testResendReadsTime
    it "refuses a resend differing in any one field, or a new commitment, with a bare order_exists" testOneFieldDiffers
    it "refuses an order carrying another wallet's commitment without disclosing anything" testForeignCommitment
    it "refuses a bad signature, or another signer's" testBadSignature
    it "refuses an order without a reveal, or whose reveal is not the order's label, commitment, owner's intent, its payment's dispute days, sponsor nonce or acceptance, or a week ahead, and names a refused link, reaching no provider" testOrderRevealRefusals
    it "takes a timestamp within 600 seconds of the clock, also near the top of Word64" testStaleTimestamp
    it "lets one of two concurrent orders for one owner and name win, the other never reaching the provider" testConcurrentOrders
    it "cancels the provider invoice and logs it when the order's insert fails" testInsertFailureCancels
    it "checks the duration within the slack, before and after the term start" testDurationSlack
    it "answers catalog_changed with the chain price" testCatalogChanged
    it "counts toward the checkouts of every client only an order that reaches the provider, and a card order past the spent BTCPay ones" testOrdersLimitForAll
    it "answers name_taken for a registered, reserved or being registered name" testNameTaken
    it "answers name_taken for a name containing an entry of the list, or equal to a short one, at a paid and a code order, before any provider call or code reservation, as entries are added and removed" testNameUnavailable
    it "reads a name's letters and digits in lower case, each digit as the letter it stands for, and matches an entry of 5 letters or more anywhere in it, a shorter one only as the whole name" testNormalizedNames
    it "keeps the list in its file: an entry added is appended, one removed is left out, a repeat, one without letters or no file is refused, and a line without letters stops the start" testUnavailableFile
    it "answers address_refused for an owner on the sanctions list, at a paid and a code order, before any provider call or code reservation, and records the list's oldest read time with another owner's order" testOwnerListed
    it "refuses a paid and a code order, of the old and the new form, without the version of the sanctions restrictions, with 0 or with 2^31, before any provider call or code reservation, and stores the version sent" testDeclarationRequired
    it "reads the sanctions file: source lines, evm and btc hashes, several addresses of one hash, and refuses a malformed line, naming its line" testSanctionsFile
    it "re-reads a changed sanctions file, alerting once for a missing or malformed file, which keeps the last list, and for a source read more than 2 days ago" testSanctionsPass
    it "maps the output scripts that paid an invoice to the hashes of the sanctions file" testScriptHash
    it "reads the payers of transactions from a bitcoin node: in a block found by its time, in the mempool by the outputs it spends, and refuses an unconfirmed parent, a transaction older than its invoice and a wrong password" testBitcoinNodeClient
    it "keeps a name paid in bitcoin held while its payers are screened, then queues it, or holds the payment and frees the name for a listed payer, showing both as screening; credits a taken order only for unlisted payers" testPayerScreening
    it "answers name_check_unavailable when a status or price read fails, or the price is under the floor, reaching no provider" testNameCheckUnavailable
    it "refuses a body over 16384 bytes, accepting the longest order in the old and the new form" testSizes
    it "refuses a malformed owner, an unknown method, price or kind, and an order outside 6-63 letters" testFormats
    it "parses an order only with every field well formed, sealed of at most 11095 characters and terms of the agreed format" testOrderFormats
    it "answers after the name's turn, so a slow reader of one answer holds no other order for the name, paid or by code, answered at once" testSlowReaderHoldsNoTurn
  describe "code orders" $ do
    it "places a code order as a queued live registration holding its code, answering only its id" testCodeOrder
    it "answers an exact resend with its id in any phase, the code spent or not, also after the terms changed on chain, before any chain read" testCodeResend
    it "refuses a resend differing in any one field, the code included, with a bare order_exists" testCodeOneFieldDiffers
    it "refuses a bad signature, or another signer's, before the code check, a reveal signed over a card's dispute days, and a refused link, reserving nothing" testCodeBadSignature
    it "refuses a code order meeting an open invoice for the name with order_exists" testCodeMeetsInvoice
    it "closes an overdue paid order of the same wallet and name, removing its reveal and cancelling its invoice after" testCodeClosesOverdue
    it "refuses each code that cannot pay with its tag" testCodeRefusals
    it "checks the duration for the code's years" testCodeYears
    it "checks a community name's code order for 2 years, whatever its code's years, keeping the code's" testCommunityCodeYears
    it "answers name_taken and name_check_unavailable before the code's state and cover, leaving the code unreserved" testCodeNameChecks
    it "refuses a body over 16384 bytes, a missing or malformed code and a malformed order, accepting the longest order" testCodeSizes
    it "runs code orders in the code's turn, one of two spending one code for two names winning, the other answered code_reserved" testConcurrentCodeOrders
    it "answers the code's refusal when its reservation fails in the insert, writing nothing" testCodeNotReservable
  describe "terms" $ do
    it "answers terms_changed with the current terms and community, listed or not, creating nothing, and takes an ini-only name under the general terms" testTermsChanged
    it "takes only the current terms of the name's kind: not an old version, other terms or the other kind, listed or not" testCheckTerms
    it "accepts the community terms for a listed name as viem signs them, storing them" testCommunityTerms
    it "takes orders of one kind of name under their terms after the other kind's terms changed" testOtherKindTerms
    it "answers terms_unavailable, before any payment, while the terms of the name's kind are not set, of a link the service does not take, or of a text not fetched now, with Retry-After, creating nothing" testTermsUnavailable
    it "answers an exact resend after the terms changed on chain, and takes the same fields under the new terms as another order" testResendAfterBump
    it "takes an order after a restart while the terms host answers 404, with the text stored before it" testTermsAfterRestart
    it "checks the terms after the existing orders, the timestamp and the duration, with the listing's read, before the name check and the price" testTermsCheckOrder
    it "answers terms_changed for a code order under old terms, listed or not, leaving the code unreserved, and accepts the community terms" testCodeTermsChanged
    it "checks a code order's terms after the timestamp, with the listing's read, before the name check and the code's state" testCodeTermsCheckOrder
    it "checks a community name's order for 2 years at their price, whatever years the configuration gives, storing those years" testCommunityInvoiceYears
  describe "closed orders" $ do
    it "accepts a new order of the same wallet and name after a cancel" testOrderAfterCancel
    it "closes an overdue order of the same wallet and name before the poller marks it, cancelling its invoice after" testOverdueClosed
    it "names no other order in a closed order's view, after a new order of the same wallet and name" testClosedNamesNoOther
    it "records a payment of the closed order as a late payment, changing nothing of it and leaving the newer order alone" testLatePaymentAfterNewOrder
    it "keeps an overdue order whose invoice holds money, refusing the next order, and settles it" testFundedOverdueKept
    it "alerts on a late payment as BTCPay reports it for an expired, cancelled or swept invoice, once, the order's reveal removed at its close" testLateBTCPayPayments
    it "alerts once on money read while open when the provider then closes the invoice, also after a restart" testOneLateAlert
    it "answers cancel with funded, not_open, paid when settlement won, and expired with the payment read meanwhile" testCancelAnswers
    it "alerts once when a cancel expires an invoice a payment landed on while the provider was told" testCancelAlertsFunded
    it "queues an order settled while open and publishes its version" testSettlementQueues
    it "holds the name from payment: the name's other open invoices are cancelled at the provider and closed, and a new order of it is refused name_taken" testPaymentHoldsName
    it "ends taken an order paid while another paid order holds its name, the money paid for it added to its balance" testSettledWhileHeld
    it "holds the name for a failed paid order: a new order of it is refused name_taken, and a payment for it ends taken" testFailedHoldsName
    it "holds the name from a code order's placement, cancelling the name's other open invoices" testCodeOrderHoldsName
    it "writes the invoice's row when it records a payment that moves no status" testSettlementLocksInvoice
    it "sweeps each invoice on its own, skipping one whose order cannot be read" testSweepSkipsBadRow
    it "keeps out of a pass's sweep only the invoices whose read or settlement failed" testPassSweepsAroundFailures
    it "cleans up unpaid orders after 30 days, reading the provider first" testCleanup
    it "reads at most a pass's share of the provider in a cleanup, carrying the rest to the next pass" testCleanupCapped
    it "runs the day's cleanup again at the next pass when reading its orders fails" testCleanupReadFails
    it "answers 503 for a name invoice while names are off, cancelling nothing" testNamesOff
    it "makes a name invoice with a names provider and a badge invoice with a badges provider, and refuses a name order without a names provider while badges sell" testOrdersUseTheirProductsProviders
  describe "payment methods" $ do
    it "answers names.methods in the config, recorded for the page with the names Stripe account's publishable key and codes only, without the method of a failed invoice call until a later check reports it" testConfigMethods
    it "lists the methods that the providers' checks report, without those of a failed check or of an invoice call failed during the check, and the methods of a provider that refuses the check, alerting the group once" testMethodChecks
  describe "codes only" $ do
    it "answers a name invoice 403 codes_only after its format and signature checks, reaching no provider and writing nothing" testInvoiceCodesOnly
    it "sells a badge as before" testBadgeCodesOnly
  describe "sale" $ do
    it "refuses a paid order before the presale, also with an unknown testing token, and takes a code order" testBeforePresale
    it "keeps a paid order in the presale waiting without an invoice, answering its id, as again to its resend" testPresaleWaits
    it "makes the invoices once the sale is open, in the order placed, invoices_at_once a pass, for two orders of one name, the later payment ending taken" testSaleOpens
    it "closes a waiting order at its turn when a payment holds its name" testHeldAtTurn
    it "closes the waiting orders of a name once another order holds it, leaving other names waiting" testHeldClosesWaiting
    it "closes a waiting order at its turn when its name is unavailable, making no invoice" testUnavailableAtTurn
    it "keeps the orders waiting past the sale time while the sale is off" testSaleOff
    it "keeps an open invoice payable while the sale is off, its order registering" testSaleOffPays
    it "registers a code order while the sale is off" testCodeOrderSaleOff
    it "takes a test order before the presale, invoiced at once without an opening time, else from it, while the token is in the settings" testTesterBeforePresale
    it "makes a test order's invoice while earlier orders wait for the sale" testTesterBehindWaiting
    it "refuses a waiting order for a method no provider serves" testWaitingUnserved
    it "tries an order whose invoice was not made again a minute later, invoicing the next orders meanwhile, with its method unavailable until the next check" testKeptOrderPassed
    it "passes over a waiting order of an unavailable method without a provider call or a rate token, and keeps one whose method is unlisted at its turn" testUnlistedOrderSkipped
    it "invoices an order behind more orders of an unavailable method than a pass takes in the first pass, and those orders in their turn once their method is available again" testUnlistedOrderWaits
    it "invoices an order behind 14 waiting orders of an unavailable method, more than 13 times what a pass takes, in the first pass" testUnlistedOrdersLeaveWindow
    it "warns and tells the group once of the waiting orders of a method without a provider, which the queue passes over" testUnprovidedOrdersAlerted
    it "queues an order meeting the invoice ceiling while the sale is open and nothing waits" testCeilingQueues
    it "refuses an address's waiting order past 7 waiting, until one of them leaves the queue" testWaitingPerAddress
    it "refuses a network's waiting order past 100 waiting, until one of them leaves the queue" testWaitingPerNetwork
    it "admits an address whose orders left the queue after a neighbouring address's sweep removed them from the network's list" testWaitingStaleAddress
    it "counts the testing token as none past 20 test orders" testTesterOrdersCap
    it "closes the waiting orders of a name made unavailable, at once, with its own reason" testUnavailableClosesWaiting
    it "invoices the waiting orders of a service whose sale_start was removed, the sale switched off or on" testQueueWithoutSale
    it "changes a waiting order's method in its place in the queue, with the order built anew and the version of the sanctions restrictions sent last, and refuses another name secret with order_exists" testRechooseMethod
    it "cancels a waiting order for its owner only, and answers registration_changed once it no longer waits" testCancelWaiting
    it "answers names.sale in the config, with the waiting count of the queue's last pass and the orders placed since" testConfigSale
    it "answers a waiting order's place among all waiting orders, at least 1 once it has left them" testWaitingPlaces
    it "switches the sale with /sale, keeps the switch in the database, and answers its state" testSaleCommand
  describe "invoice side" $ do
    it "finds each product's invoice by its provider ref, and refuses a second invoice of one ref" testProviderRefs
    it "reads and sweeps name invoices with the badge ones" testPollerQueries
    it "agrees between the sweep and the overdue close on which invoices hold money" testFundedAgreement
  describe "registration view" $ do
    it "has the contract's fields, its view in each phase recorded for the page, and the version of the sanctions restrictions, null for an order without one" testViewFields
    it "answers every field of a failed, a requeued and a taken order" testViewStates
    it "has the terms the order signed" testViewTerms
    it "reads the intent nonce and the acceptance of the terms of the name's kind only while a committed order awaits its signature, unread when either read fails" testViewReads
    it "reads the chain only in a free view slot and within one deadline, else answers unread" testViewReadsBounded
    it "reads the order's balance, none before its first credit, and its refunded cents after a refund" testViewBalance
  describe "the new form" $ do
    it "places an order whose invoice and registration its owner reads and cancels, refusing an unknown wait, and another owner's binding reads, retries, reveals and cancels as an unknown id, as any binding a badge invoice" testNewFormOwner
    it "places a code order of its owner" testNewFormCodeOrder
    it "refuses a missing, unknown or idle session with session_expired" testNewFormSessions
    it "refuses a binding expired, over a day ahead, signed by another key or malformed, and a signature by another key or over another body, session or path" testNewFormSignatures
    it "allows every command with an empty scope, only the listed ones otherwise, and none for an unknown tag" testNewFormScope
    it "limits a client's requests at the route, before it reads the body" testNewFormRouteLimit

-- fixtures

-- 21 October 2026 09:15 UTC, the webapp's signed order vector's timestamp
orderTime :: UTCTime
orderTime = posixSecondsToUTCTime 1792574100

orderSeconds :: Word64
orderSeconds = seconds orderTime

termStart :: UTCTime
termStart = posixSecondsToUTCTime 1798761600

yearSeconds :: Word64
yearSeconds = 31536000

slackSeconds :: Int
slackSeconds = 3600

seconds :: UTCTime -> Word64
seconds = floor . utcTimeToPOSIXSeconds

-- | What the page sends: 2 paid years and the free days until the term starts.
durationAt :: UTCTime -> Word64
durationAt = yearsDuration 2

yearsDuration :: Word64 -> UTCTime -> Word64
yearsDuration years now = years * yearSeconds + fromIntegral (max 0 (toInteger (seconds termStart) - toInteger (seconds now)))

-- the webapp's wallet, BIP-39 entropy 6f2d1c9a4b7e3f80d15a2c6e9b04f7a3, accounts 0 and 1 as viem derives them
keyA, keyB :: Secp256k1PrivateKey
keyA = privateKey "14bb03a88d47f77e17be83d8fe479ab982ac8b18b5f4bdec7e40ffccb1af9325"
keyB = privateKey "e8068cb3aaf53e5c46b40aefd8b78480453a8265d158df06174ba0e49bf0f130"

privateKey :: ByteString -> Secp256k1PrivateKey
privateKey = either error id . mkPrivateKey . BA.convert . unhex

ownerAText, ownerBText :: Text
ownerAText = "0x014f9c09CcEeDEF1B713110d04D3a07d5B5D9b73"
ownerBText = "0x39ad11775d14FC8c9118Bd94f374DF3c7ad5655d"

data Order = Order
  { oLabel :: Text,
    oOwner :: Text,
    oKey :: Secp256k1PrivateKey,
    oSecret :: Hex32,
    oContact :: Maybe Text,
    oChannel :: Maybe Text,
    oCommitment :: Maybe Hex32,
    oAcceptanceNonce :: Word64,
    oSealed :: Text,
    oDuration :: Word64,
    oMethod :: Text,
    oPrice :: USDCents,
    oTerms :: Text,
    oTimestamp :: Word64
  }

aliceOrder :: Order
aliceOrder =
  Order
    { oLabel = "alicebakery",
      oOwner = ownerAText,
      oKey = keyA,
      oSecret = secretOf 1,
      oContact = Nothing,
      oChannel = Nothing,
      oCommitment = Nothing,
      oAcceptanceNonce = 0,
      oSealed = "sealed-alicebakery-1",
      oDuration = durationAt orderTime,
      oMethod = "btc",
      oPrice = alicePrice,
      oTerms = plainTerms,
      oTimestamp = seconds orderTime
    }

-- the launch price of 11 letters for 2 years
alicePrice :: USDCents
alicePrice = 10000

secretOf :: Int -> Hex32
secretOf n = Hex32 $ C.sha256Hash $ BC.pack $ "commitment " <> show n

orderRegistration :: Order -> Registration
orderRegistration Order {oLabel, oOwner, oSecret, oContact, oChannel, oDuration} =
  Registration
    { rLabel = oLabel,
      rTLD = TLDSimplex,
      rOwner = either (error . show) id $ parseChecksumAddress oOwner,
      rDuration = oDuration,
      rSecret = oSecret,
      rResolver = fakeResolver,
      rContactLink = oContact,
      rChannelLink = oChannel
    }

fieldsOf :: Order -> OrderFields
fieldsOf o@Order {oLabel, oCommitment, oSealed, oDuration, oTerms} =
  OrderFields {ofLabelHash = labelHash oLabel, ofLength = lengthOf (T.length oLabel), ofDuration = oDuration, ofCommitment = fromMaybe (makeCommitment $ orderRegistration o) oCommitment, ofSealed = oSealed, ofAgreedTerms = agreed oTerms}

aliceCommitment :: Hex32
aliceCommitment = ofCommitment $ fieldsOf aliceOrder

revealDeadline :: Order -> SystemSeconds
revealDeadline Order {oTimestamp} = RoundedSystemTime $ fromIntegral $ oTimestamp + 7 * 86400

orderDisputeDays :: Order -> DisputeDays
orderDisputeDays Order {oMethod} = maybe minDisputeDays methodDisputeDays $ textDecode oMethod

revealOf :: TVar ChaChaDRG -> Order -> IO J.Value
revealOf g o@Order {oKey, oTerms, oAcceptanceNonce} = do
  let r@Registration {rLabel, rSecret = Hex32 secret, rContactLink, rChannelLink} = orderRegistration o
      deadline = revealDeadline o
      AgreedTerms {communityName, termsHash = Hex32 termsHash} = agreed oTerms
      sign digest = either error id <$> signRecoverable g oKey digest
  intent <- sign $ registerIntentDigest (sponsorDomain fakeChainId fakeSponsor) r (orderDisputeDays o) 0 deadline
  acceptance <- sign $ acceptanceDigest (policyDomain fakeChainId fakeNamePolicy) (termsKind communityName) (makeCommitment r) (Hex32 termsHash) oAcceptanceNonce deadline
  pure $
    J.object
      [ "label" .= rLabel,
        "secret" .= hex secret,
        "records" .= J.object ["contact" .= rContactLink, "channel" .= rChannelLink],
        "nonce" .= (0 :: Int),
        "deadline" .= deadline,
        "signature" .= hex (smpEncode intent),
        "acceptance" .= J.object ["termsHash" .= hex termsHash, "nonce" .= oAcceptanceNonce, "signature" .= hex (smpEncode acceptance)]
      ]

withReveal :: TVar ChaChaDRG -> Order -> J.Object -> IO J.Object
withReveal g o body = (\rv -> KM.insert "reveal" rv body) <$> revealOf g o

signedBody :: TVar ChaChaDRG -> Order -> IO J.Object
signedBody g o@Order {oKey, oTimestamp} = do
  sig <- either error id <$> signRecoverable g oKey (personalDigest $ orderMessage (fieldsOf o) oTimestamp)
  withReveal g o $ withSignature (hex $ smpEncode sig) (unsignedBody o)

unsignedBody :: Order -> J.Object
unsignedBody o@Order {oOwner, oMethod, oPrice, oTimestamp} =
  KM.fromList
    [ ("kind", "name"),
      ("order", J.object ["owner" J..= oOwner, "fields" J..= fieldsJSON (fieldsOf o), "timestamp" J..= oTimestamp]),
      ("method", J.String oMethod),
      ("price", J.toJSON oPrice),
      ("declaration", J.Number 1)
    ]

fieldsJSON :: OrderFields -> J.Value
fieldsJSON OrderFields {ofLabelHash = LabelHash lh, ofLength, ofDuration, ofCommitment, ofSealed, ofAgreedTerms = AgreedTerms {communityName, termsHash}} =
  J.object
    [ "labelHash" J..= hex lh,
      "length" J..= nameLengthInt ofLength,
      "duration" J..= ofDuration,
      "commitment" J..= ofCommitment,
      "sealed" J..= ofSealed,
      "terms" J..= J.object ["communityName" J..= communityName, "termsHash" J..= termsHash]
    ]

withSignature :: Text -> J.Object -> J.Object
withSignature sig = inOrder $ KM.insert "signature" (J.String sig)

inOrder :: (J.Object -> J.Object) -> J.Object -> J.Object
inOrder = inObject "order"

inFields :: (J.Object -> J.Object) -> J.Object -> J.Object
inFields = inOrder . inObject "fields"

inObject :: J.Key -> (J.Object -> J.Object) -> J.Object -> J.Object
inObject k f o = case KM.lookup k o of
  Just (J.Object inner) -> KM.insert k (J.Object $ f inner) o
  _ -> o

data Ctx = Ctx
  { cStore :: DBStore,
    -- | Another store over the same database, as a second process opens one.
    cOpenStore :: IO DBStore,
    cNode :: FakeEthNode,
    cOrders :: OrdersEnv,
    cWeb :: WebEnv,
    cClient :: WebClient,
    cStub :: IORef StubState,
    cClock :: IORef UTCTime,
    cRandom :: TVar ChaChaDRG,
    cIps :: IORef Int,
    cHandlers :: TVar [ThreadId]
  }

testNamesConfig :: FakeEthNode -> NamesConfig
testNamesConfig node =
  NamesConfig
    { nTLD = TLDSimplex,
      nYears = 2,
      nTermStart = termStart,
      nTermSlackSeconds = slackSeconds,
      nRevealMarginSeconds = 900,
      nMaxDryRunFailures = 5,
      nMaxSentFailures = 5,
      nCodesOnly = False,
      nRecordEditsPerYear = 3,
      nMinPriceCentsPerYear = minPriceCentsPerYear,
      nCommunity = M.empty,
      nUnavailableFile = Nothing,
      nSale = Nothing,
      nBTCPay = Just testBTCPayConfig,
      nStripe = Nothing,
      nChain = fakeChainConfig node
    }

-- | Each invoice the stub creates gets its own provider ref, and a card invoice its client secret.
freshRefs :: Provider -> Provider
freshRefs p = p {pCreateInvoice = \method draft -> pCreateInvoice p method draft >>= traverse fresh}
  where
    fresh pinv = do
      n <- atomically nextFakeId
      let ref = "pref-" <> tshow n
      pure $ case pProvider p of
        PPStripe -> pinv {piProviderRef = ref, piDestination = SPDCard CPStripe ("pi_secret_" <> tshow n)}
        _ -> pinv {piProviderRef = ref}

withOrders :: (Ctx -> IO a) -> IO a
withOrders = withOrdersVia id

-- | With the providers changed as a test needs them.
withOrdersVia :: (Provider -> Provider) -> (Ctx -> IO a) -> IO a
withOrdersVia via action = withServiceStores $ \open -> withOrdersOn open via action

-- | Over the stores the action opens.
withOrdersOn :: IO DBStore -> (Provider -> Provider) -> (Ctx -> IO a) -> IO a
withOrdersOn cOpenStore via action = cOpenStore >>= \cStore -> withFakeEthNode $ \cNode -> do
  cRandom <- C.newRandom
  ct <- newContracts cStore TLDSimplex minPriceCentsPerYear =<< fakeChainClient cRandom cNode
  turns <- newTurns
  phases <- newPhases
  sale <- newSaleState
  cClock <- newIORef orderTime
  cStub <- newIORef (newStubState (Right sampleProviderInvoice))
  cIps <- newIORef 1
  answerAvailable cNode
  createDirectoryIfMissing True "tests/tmp"
  withTempDirectory "tests/tmp" "names-orders" $ \root -> do
    staticDir <- prepareStaticDir root
    Right unavailable <- readUnavailable (Just $ root <> "/unavailable.txt")
    sanctions <- newSanctions (Just $ root <> "/sanctioned-addresses.txt")
    let crypto = via $ freshRefs (stubProvider cStub)
        card = via $ freshRefs (stubProvider cStub) {pProvider = PPStripe}
    methods <- newMethods [crypto, card]
    let cfg = (testServiceConfig staticDir True) {btcpay = Just testBTCPayConfig, names = Just (testNamesConfig cNode)}
        cOrders = OrdersEnv {oeStore = cStore, oeConfig = testNamesConfig cNode, oeContracts = ct, oeTurns = turns, oePhases = phases, oeNow = readIORef cClock, oeReport = \_ -> pure (), oeUnavailable = unavailable, oeSanctions = sanctions, oeSale = sale, oeMethods = methods}
    waiters <- newWaiters
    hints <- newReadHints
    built <- newWebEnv cStore cfg waiters hints [crypto, card] [crypto, card] Nothing
    let cWeb = built {weOrders = Just cOrders}
    mgr <- newManager defaultManagerSettings
    cHandlers <- newTVarIO []
    Warp.testWithApplicationSettings (webSettings (listener cfg)) (pure $ recordingHandlers cHandlers $ ordersApp cWeb cOrders) $ \port ->
      action Ctx {cStore, cOpenStore, cNode, cOrders, cWeb, cClient = (mgr, "http://127.0.0.1:" <> show port), cStub, cClock, cRandom, cIps, cHandlers}

-- | The context's store, chain, providers and clock with its names settings changed, as after a restart.
configured :: (NamesConfig -> NamesConfig) -> Ctx -> Ctx
configured change ctx@Ctx {cOrders, cWeb} = ctx {cOrders = orders, cWeb = cWeb {weConfig = (weConfig cWeb) {names = Just namesCfg}, weOrders = Just orders}}
  where
    namesCfg = change (oeConfig cOrders)
    orders = cOrders {oeConfig = namesCfg}

codesOnly :: NamesConfig -> NamesConfig
codesOnly cfg = cfg {nCodesOnly = True}

-- | Another server of the orders routes over the context with its names settings changed.
withSettings :: (NamesConfig -> NamesConfig) -> Ctx -> (Ctx -> IO a) -> IO a
withSettings change ctx action = do
  let ctx'@Ctx {cOrders, cWeb, cHandlers} = configured change ctx
  mgr <- newManager defaultManagerSettings
  Warp.testWithApplicationSettings (webSettings (listener $ weConfig cWeb)) (pure $ recordingHandlers cHandlers $ ordersApp cWeb cOrders) $ \port ->
    action ctx' {cClient = (mgr, "http://127.0.0.1:" <> show port)}

ordersApp :: WebEnv -> OrdersEnv -> Application
ordersApp web orders req respond = fromMaybe (webApp web req respond) (namesApp (weHttp web) (codeRoutes orders (weNameProviders web) (weWaiters web)) req respond)

recordingHandlers :: TVar [ThreadId] -> Application -> Application
recordingHandlers handlers app req respond = myThreadId >>= \t -> atomically (modifyTVar' handlers (t :)) >> app req respond

blockedRequests :: HasCallStack => Ctx -> Int -> IO ()
blockedRequests Ctx {cHandlers} = blockedInSTM (readTVarIO cHandlers)

-- | The routes as namesRoutes registers them, since a NamesEnv needs a running chat controller.
codeRoutes :: OrdersEnv -> [Provider] -> Waiters -> [Text] -> Maybe Route
codeRoutes orders providers waiters = \case
  ["api", "name", "register"] -> Just Route {rMethod = "POST", rLimit = codeLimit, rHandler = legacyCodeOrderHandler orders providers waiters}
  ["api", "code", "check"] -> Just Route {rMethod = "POST", rLimit = codeLimit, rHandler = codeCheckHandler (oeStore orders)}
  _ -> Nothing

-- | alicebakery and dynamis available, at the launch prices for 2 years.
answerAvailable :: FakeEthNode -> IO ()
answerAvailable node = do
  answerRegistrar node
  setBlock node 100 (seconds orderTime)
  forM_ [nameExpiresCall, dynamisExpiresCall] $ \call -> answerCall node (registrarOf node) call $ Returns $ uint256 (0 :: Int)
  forM_ [reservedNamesCall, dynamisReservedCall] $ \call -> answerCall node fakeNamePolicy call $ Returns $ uint256 (0 :: Int)
  answerCall node fakeController (rentPriceCall 11) $ Returns $ rentPriceAnswer 10000
  answerCall node fakeController (rentPriceCall 7) $ Returns $ rentPriceAnswer 20000

-- viem: nameExpires and reservedNames of labelhash("dynamis")
dynamisExpiresCall, dynamisReservedCall :: ByteString
dynamisExpiresCall = unhex "d6e4fa8678b602f03f164366531da963764c1f2fdfd588d0487daf2aa261ca799e5ffe33"
dynamisReservedCall = unhex "389c074878b602f03f164366531da963764c1f2fdfd588d0487daf2aa261ca799e5ffe33"

-- | Each request from its own client network, so the create and checkout limits count none twice.
post :: Ctx -> String -> LB.ByteString -> IO (Int, Maybe J.Object)
post ctx@Ctx {cClient} path body = do
  client <- clientHeader ctx
  answerOf <$> webRequestBody cClient "POST" path [(hContentType, "application/json"), client] body

clientHeader :: Ctx -> IO Header
clientHeader Ctx {cIps} = do
  n <- atomicModifyIORef' cIps (\i -> (i + 1, i))
  pure ("X-Forwarded-For", BC.pack $ "198." <> show (n `div` 250) <> "." <> show (n `mod` 250 + 1) <> ".1")

postOrder :: Ctx -> J.Object -> IO (Int, Maybe J.Object)
postOrder ctx = post ctx "/api/invoice" . J.encode

placeOrder :: Ctx -> Order -> IO (Int, Maybe J.Object)
placeOrder ctx o = signedBody (cRandom ctx) o >>= postOrder ctx

-- | A placed order's invoice id, failing the test unless the order was accepted.
placed :: Ctx -> Order -> IO (InvoiceId, J.Object)
placed ctx o =
  placeOrder ctx o >>= \case
    (200, Just v) | Just (J.String invId) <- KM.lookup "invoiceId" v -> pure (InvoiceId invId, v)
    other -> error $ "order refused: " <> show other

registrationOf :: J.Object -> J.Object
registrationOf v = case KM.lookup "registration" v of
  Just (J.Object r) -> r
  _ -> error "no registration in the view"

advance :: Ctx -> NominalDiffTime -> IO ()
advance Ctx {cClock} by = modifyIORef' cClock (addUTCTime by)

registrationsOf :: Ctx -> Address -> IO [NameRegistrationOrder]
registrationsOf Ctx {cStore} owner = withTransaction cStore (`findRegistrations` owner)

invoiceRegistration :: Ctx -> InvoiceId -> IO NameRegistrationOrder
invoiceRegistration Ctx {cStore} invId =
  getInvoice cStore invId >>= \case
    Just InvoiceRow {irProduct = IPName rid} -> withTransaction cStore $ \db -> fromJust <$> getRegistration db rid
    other -> error $ "not a name invoice: " <> show other

settleNow :: Ctx -> InvoiceId -> PaymentSignal -> IO InvoiceStatus
settleNow Ctx {cStore, cWeb, cOrders, cClock} invId signal = readIORef cClock >>= settleOrder cStore (weWaiters cWeb) (Just $ oePhases cOrders) invId signal

settled :: PaymentSignal
settled = SigSettled (rcv 10000 (Just "0.00156")) orderTime

textOf :: Text -> Maybe J.Object -> Text
textOf k v = case (`fieldOf` k) =<< v of
  Just (J.String t) -> t
  other -> error $ T.unpack k <> ": " <> show other

objectOf :: J.Value -> J.Object
objectOf = \case
  J.Object o -> o
  v -> error $ "not an object: " <> show v

-- tests

testPaidOrder :: IO ()
testPaidOrder = withOrders $ \ctx -> do
  (invId, v) <- placed ctx aliceOrder
  sort (KM.keys v)
    `shouldBe` sort ["invoiceId", "status", "amount", "currency", "expiresAt", "kind", "registration", "address", "cryptoAmount", "cryptoCurrency", "requiredConfirmations"]
  fieldOf v "kind" `shouldBe` Just "name"
  fieldOf v "status" `shouldBe` Just "open"
  fieldOf v "amount" `shouldBe` Just (J.Number 10000)
  fieldOf v "currency" `shouldBe` Just "usd"
  fieldOf v "expiresAt" `shouldBe` Just (J.toJSON $ addUTCTime (45 * 60) orderTime)
  let r = registrationOf v
  fieldOf r "phase" `shouldBe` Just (phaseValue "unpaid" [])
  fieldOf r "version" `shouldBe` Just (J.Number 1)
  fieldOf r "owner" `shouldBe` Just (J.String ownerAText)
  fieldOf r "labelHash" `shouldBe` Just (J.String $ hex $ (\(LabelHash h) -> h) alice)
  fieldOf r "price" `shouldBe` Just (J.Number 10000)
  fieldOf r "duration" `shouldBe` Just (J.toJSON $ durationAt orderTime)
  fieldOf r "terms" `shouldBe` Just (J.toJSON $ agreed plainTerms)
  let reference = "name:" <> hex (unHex32 $ orderHash ownerA (fieldsOf aliceOrder) (OTInvoice (SPMCrypto CCBtc) 10000))
  stubCalls (cStub ctx) `shouldReturn` [StubCreate (SPMCrypto CCBtc) OrderDraft {odAmount = CurrencyAmount 10000, odCurrency = "usd", odReference = reference}]
  reg <- invoiceRegistration ctx invId
  (nrPhase reg, nrVersion reg, nrYears reg, nrPrice reg, nrPayment reg) `shouldBe` (OUnpaid invId, 1, 2, 10000, OPInvoice (SPMCrypto CCBtc) invId)
  nrOrderHash reg `shouldBe` orderHash ownerA (fieldsOf aliceOrder) (OTInvoice (SPMCrypto CCBtc) 10000)
  nrAgreedTerms reg `shouldBe` agreed plainTerms
  answerFixture "invoice-view-btc" (200, Just $ KM.insert "invoiceId" "invoice" v)

-- | Appendix C's order: alicebakery with no links, signed with the general terms' hash.
vectorOrder :: Order
vectorOrder =
  aliceOrder
    { oSecret = Hex32 $ unhex "d67bb185babef492b23920618fa6c5d2dfd160b0dfe0b5e4befa3718392be262",
      oSealed = "AAAAAAAAAAAAAAAACWgxqMk-UKfpra_Zh6vc4KNBR6SX1WYpGb4COoWCCbM0bisYCH14WLzghp8hqi_-KyXSi4qf_DAdP_M4bFetD0s",
      oDuration = 69292800,
      oTimestamp = 1792828800
    }

vectorSignature :: Text
vectorSignature = "0x9fb22e344357679a4deffdd3d75d6bfb6be860e4d2d307661445812dc4e134c051b726fc8ae16aaf4df17c615b2eeac4e10953524691b186bff2e6b68268d0b31b"

-- | Appendix C's duration is the page's at 21 October 2026 00:00 UTC, before its timestamp,
-- so the term starts later by as much for the vector to pass the duration check at its timestamp.
vectorTermStart :: NamesConfig -> NamesConfig
vectorTermStart cfg = cfg {nTermStart = posixSecondsToUTCTime $ fromIntegral $ oTimestamp vectorOrder + oDuration vectorOrder - 2 * yearSeconds}

testExactResend :: IO ()
testExactResend = withOrders $ \ctx -> do
  body <- signedBody (cRandom ctx) aliceOrder
  (invId, first') <- placed ctx aliceOrder
  advance ctx 60
  resigned <- placed ctx aliceOrder {oTimestamp = seconds orderTime + 60}
  resigned `shouldBe` (invId, first')
  advance ctx 600
  postOrder ctx body `shouldReturn` refusedWith 400 "bad_request"
  length <$> stubCalls (cStub ctx) `shouldReturn` 1
  length <$> registrationsOf ctx ownerA `shouldReturn` 1

testResendPastUnpaid :: IO ()
testResendPastUnpaid = withOrders $ \ctx -> do
  (invId, _) <- placed ctx aliceOrder
  settleNow ctx invId settled `shouldReturn` ISPaid
  setFault (cNode ctx) "eth_call" HttpFailure
  (status, v) <- placeOrder ctx aliceOrder {oTimestamp = seconds orderTime + 1}
  status `shouldBe` 200
  ((`fieldOf` "invoiceId") =<< v) `shouldBe` Just (J.String $ (\(InvoiceId t) -> t) invId)
  ((`fieldOf` "status") =<< v) `shouldBe` Just "paid"
  (phaseOf . registrationOf =<< v) `shouldBe` Just "queued"

testResendReadsTime :: IO ()
testResendReadsTime = do
  withOrders $ \ctx -> do
    (invId, _) <- placed ctx aliceOrder
    advance ctx (45 * 60 + 1)
    (status, v) <- placeOrder ctx aliceOrder {oTimestamp = seconds orderTime + 45 * 60 + 1}
    (status, (`fieldOf` "status") =<< v, phaseOf . registrationOf =<< v) `shouldBe` (200, Just "expired", Just "unpaid")
    fmap irStatus <$> getInvoice (cStore ctx) invId `shouldReturn` Just ISOpen
  withOrders $ \ctx@Ctx {cStore, cClock} -> do
    (invId, _) <- placed ctx aliceOrder
    settleNow ctx invId settled `shouldReturn` ISPaid
    r <- invoiceRegistration ctx invId
    now <- readIORef cClock
    let lapse = fromIntegral $ seconds now + 600
        lapsing = OCommitted Commit {cmTx = Nothing, cmRevealAfter = RoundedSystemTime $ lapse - 3600, cmRevealBefore = RoundedSystemTime lapse}
    Written version <- withTransaction cStore $ \db ->
      updateRegistration db r {nrPhase = lapsing, nrReveal = Nothing} now
    let signingOf v = case phaseFieldOf v "signature" of
          Just (J.Object s) -> fieldOf s "type"
          _ -> Nothing
        resend = (\(status, v) -> (status, (`fieldOf` "status") =<< v, (phaseOf &&& signingOf) . registrationOf <$> v)) <$> (readIORef cClock >>= \at -> placeOrder ctx aliceOrder {oTimestamp = seconds at})
    resend `shouldReturn` (200, Just "paid", Just (Just "committed", Just "awaiting"))
    advance ctx 601
    resend `shouldReturn` (200, Just "paid", Just (Just "committed", Just "lapsed"))
    (nrPhase &&& nrVersion) <$> invoiceRegistration ctx invId `shouldReturn` (lapsing, version)

testOneFieldDiffers :: IO ()
testOneFieldDiffers = withOrders $ \ctx -> do
  void $ placed ctx aliceOrder
  let variants =
        [ aliceOrder {oLabel = "dynamis", oCommitment = Just aliceCommitment},
          aliceOrder {oSecret = secretOf 2},
          aliceOrder {oMethod = "xmr"},
          aliceOrder {oDuration = oDuration aliceOrder + 1},
          aliceOrder {oSealed = "sealed-alicebakery-2"}
        ]
  forM_ variants $ \o -> placeOrder ctx o `shouldReturn` refusedWith 409 "order_exists"
  length <$> stubCalls (cStub ctx) `shouldReturn` 1

testForeignCommitment :: IO ()
testForeignCommitment = withOrders $ \ctx -> do
  void $ placed ctx aliceOrder
  placeOrder ctx aliceOrder {oOwner = ownerBText, oKey = keyB, oLabel = "dynamis", oPrice = 20000, oCommitment = Just aliceCommitment}
    `shouldReturn` refusedWith 409 "order_exists"
  placeOrder ctx aliceOrder {oOwner = ownerBText, oKey = keyB, oCommitment = Just aliceCommitment}
    `shouldReturn` refusedWith 409 "order_exists"
  length <$> registrationsOf ctx ownerB `shouldReturn` 0

testBadSignature :: IO ()
testBadSignature = withOrders $ \ctx -> do
  byB <- signedBody (cRandom ctx) aliceOrder {oKey = keyB}
  postOrder ctx byB `shouldReturn` refusedWith 400 "bad_request"
  good <- signedBody (cRandom ctx) aliceOrder
  postOrder ctx (inOrder (KM.delete "signature") good) `shouldReturn` refusedWith 400 "bad_request"
  stubCalls (cStub ctx) `shouldReturn` []

testOrderRevealRefusals :: IO ()
testOrderRevealRefusals = withOrders $ \ctx@Ctx {cRandom, cNode} -> do
  body <- signedBody cRandom aliceOrder
  otherKeys <- revealOf cRandom aliceOrder {oKey = keyB}
  let inReveal = inObject "reveal"
      badRequest = refusedWith 400 "bad_request"
      linkRefused kind = (400, Just $ KM.fromList [("type", "invalid_link"), ("kind", kind)])
  postOrder ctx (KM.delete "reveal" body) `shouldReturn` badRequest
  postOrder ctx (inReveal (KM.insert "label" "alicebakers") body) `shouldReturn` badRequest
  postOrder ctx (inReveal (KM.insert "secret" (J.String $ hex $ unHex32 $ secretOf 2)) body) `shouldReturn` badRequest
  postOrder ctx (KM.insert "reveal" otherKeys body) `shouldReturn` badRequest
  postOrder ctx (KM.insert "method" "card" body) `shouldReturn` badRequest
  cardBody <- signedBody cRandom aliceOrder {oMethod = "card"}
  postOrder ctx (KM.insert "method" "btc" cardBody) `shouldReturn` badRequest
  postOrder ctx (inReveal (KM.insert "deadline" (J.toJSON $ oTimestamp aliceOrder + 7 * 86400 + 601)) body) `shouldReturn` badRequest
  placeOrder ctx aliceOrder {oAcceptanceNonce = 1} `shouldReturn` badRequest
  answerCall cNode fakeSponsor noncesCall $ Returns $ uint256 (1 :: Int)
  postOrder ctx body `shouldReturn` badRequest
  answerCall cNode fakeSponsor noncesCall $ Returns $ uint256 (0 :: Int)
  placeOrder ctx aliceOrder {oContact = Just "https://smp8.simplex.im/a#contact"} `shouldReturn` linkRefused "contact"
  placeOrder ctx aliceOrder {oChannel = Just "https://smp8.simplex.im/a#lrdvu2d8A1GumSmoKb2krQmtKhWXq-tyGpHuM7aMwsw"} `shouldReturn` linkRefused "channel"
  stubCalls (cStub ctx) `shouldReturn` []
  registrationsOf ctx ownerA `shouldReturn` []
  void $ placed ctx aliceOrder

testStaleTimestamp :: IO ()
testStaleTimestamp = do
  let at offset = fromIntegral (toInteger (seconds orderTime) + offset)
  let stale = Left $ Orders.ORBadRequest "the timestamp is outside the window"
  forM_ [-601, 601] $ \offset -> Orders.checkTimestamp orderTime (at offset) `shouldBe` stale
  -- near the top of Word64, where a sum in the timestamp's own type would wrap
  Orders.checkTimestamp orderTime maxBound `shouldBe` stale
  forM_ [-600, 600] $ \offset -> Orders.checkTimestamp orderTime (at offset) `shouldBe` Right ()

-- | The provider is slow, so without the name's turn both orders would pass the existing-order check and create an invoice.
testConcurrentOrders :: IO ()
testConcurrentOrders = withOrdersVia (\p -> p {pCreateInvoice = \m d -> threadDelay 300000 >> pCreateInvoice p m d}) $ \ctx -> do
  (a, b) <- concurrently (placeOrder ctx aliceOrder) (placeOrder ctx aliceOrder {oSecret = secretOf 2})
  sort [fst a, fst b] `shouldBe` [200, 409]
  filter ((== 409) . fst) [a, b] `shouldBe` [refusedWith 409 "order_exists"]
  length <$> registrationsOf ctx ownerA `shouldReturn` 1
  length <$> stubCalls (cStub ctx) `shouldReturn` 1

-- | The stub gives every invoice one ref, so the second order's insert breaks the unique ref.
testInsertFailureCancels :: IO ()
testInsertFailureCancels = withOrdersVia (\p -> p {pCreateInvoice = \m d -> fmap (\i -> i {piProviderRef = "pref-same"}) <$> pCreateInvoice p m d}) $ \ctx -> do
  void $ placed ctx aliceOrder
  -- a listener that answers the handler's exception instead of rethrowing it into the test
  mgr <- newManager defaultManagerSettings
  logs <- Warp.withApplication (pure $ webApp $ cWeb ctx) $ \port -> do
    let answering = ctx {cClient = (mgr, "http://127.0.0.1:" <> show port)}
    capturingStderr $ fst <$> placeOrder answering aliceOrder {oLabel = "dynamis", oPrice = 20000, oSecret = secretOf 2} `shouldReturn` 500
  logs `shouldSatisfy` T.isInfixOf "invoice pref-same is cancelled at the provider"
  calls <- stubCalls (cStub ctx)
  [r | StubCancel r <- calls] `shouldBe` ["pref-same"]

testDurationSlack :: IO ()
testDurationSlack = withFakeEthNode $ \node -> do
  let checked now = Orders.checkDuration (testNamesConfig node) now 2
      slack = fromIntegral slackSeconds
      early = durationAt orderTime
      later = addUTCTime 86400 termStart
      refused = Left $ Orders.ORBadRequest "the duration is not the paid years with the free days"
  forM_ [early + slack + 1, early - slack - 1] $ \d -> checked orderTime d `shouldBe` refused
  forM_ [early + slack, early - slack] $ \d -> checked orderTime d `shouldBe` Right ()
  -- after the term start no free days are left, and fewer than the paid years are refused
  durationAt later `shouldBe` 2 * yearSeconds
  forM_ [2 * yearSeconds - 1, 2 * yearSeconds + slack + 1] $ \d -> checked later d `shouldBe` refused
  checked later (2 * yearSeconds + slack) `shouldBe` Right ()

testCatalogChanged :: IO ()
testCatalogChanged = withOrders $ \ctx -> do
  placeOrder ctx aliceOrder {oPrice = 9000} `shouldReturn` (409, Just $ KM.fromList [("type", "catalog_changed"), ("price", J.Number 10000)])
  stubCalls (cStub ctx) `shouldReturn` []

testOrdersLimitForAll :: IO ()
testOrdersLimitForAll = withOrders $ \ctx -> do
  replicateM_ (lmPerMinute btcpayLimit) $ fst <$> placeOrder ctx aliceOrder {oPrice = 9000} `shouldReturn` 409
  void $ placed ctx aliceOrder
  replicateM_ (lmPerMinute btcpayLimit - 1) $ takeToken (weHttp $ cWeb ctx) btcpayLimit ""
  let dynamis = aliceOrder {oLabel = "dynamis", oPrice = 20000, oSecret = secretOf 2}
  limitedAnswer <- placeOrder ctx dynamis
  fmap (KM.delete "retryAfter") <$> limitedAnswer `shouldBe` refusedWith 429 "rate_limited"
  void $ placed ctx dynamis {oMethod = "card"}
  length <$> stubCalls (cStub ctx) `shouldReturn` 2
  where
    btcpayLimit = invoicesLimit (SPMCrypto CCBtc)

testNameTaken :: IO ()
testNameTaken = withOrders $ \ctx@Ctx {cNode = node} -> do
  answerCall node fakeNamePolicy reservedNamesCall $ Returns $ uint256 (1 :: Int)
  placeOrder ctx aliceOrder `shouldReturn` refusedWith 409 "name_taken"
  answerCall node fakeNamePolicy reservedNamesCall $ Returns $ uint256 (0 :: Int)
  answerRegistered node (cResolverOf node)
  answerCall node (registrarOf node) nameExpiresCall $ Returns $ uint256 (seconds orderTime + yearSeconds)
  placeOrder ctx aliceOrder `shouldReturn` refusedWith 409 "name_taken"
  answerCall node (registrarOf node) nameExpiresCall $ Returns $ uint256 (0 :: Int)
  -- another wallet's order of the name being registered here
  Right () <- placePaid (cStore ctx) "other" ownerB (order "alicebakery" 9) (addUTCTime 3600 t0)
  other <- withTransaction (cStore ctx) $ \db -> fromJust <$> getRegistration db (RegistrationId "other")
  Written _ <- withTransaction (cStore ctx) $ \db -> updateRegistration db other {nrPhase = ORegistering commitFixture $ TxHash $ hashFixture 9} t0
  placeOrder ctx aliceOrder `shouldReturn` refusedWith 409 "name_taken"
  stubCalls (cStub ctx) `shouldReturn` []
  where
    cResolverOf = cResolver . fakeChainConfig

testNameUnavailable :: IO ()
testNameUnavailable = withOrders $ \ctx@Ctx {cNode = node, cOrders = OrdersEnv {oeUnavailable}} -> do
  forM_ ["alic-bakery", "alicebak3ry", "i-s-i-s", "alicebakers", "crisisplans"] $ \label -> do
    let LabelHash h = labelHash label
    answerCall node (registrarOf node) (selector "nameExpires(uint256)" <> h) $ Returns $ uint256 (0 :: Int)
    answerCall node fakeNamePolicy (selector "reservedNames(bytes32)" <> h) $ Returns $ uint256 (0 :: Int)
  addUnavailable oeUnavailable "Bakery" `shouldReturn` Right "bakery"
  addUnavailable oeUnavailable "ISIS" `shouldReturn` Right "isis"
  (code, issued) <- issueCode ctx 8 2 id
  placeOrder ctx aliceOrder `shouldReturn` refusedWith 409 "name_taken"
  register ctx code aliceOrder `shouldReturn` refusedWith 409 "name_taken"
  forM_ (zip [2 ..] [("alic-bakery", alicePrice), ("alicebak3ry", alicePrice), ("i-s-i-s", 20000)]) $ \(n, (label, price)) ->
    placeOrder ctx aliceOrder {oLabel = label, oPrice = price, oSecret = secretOf n} `shouldReturn` refusedWith 409 "name_taken"
  stubCalls (cStub ctx) `shouldReturn` []
  pcReservedBy <$> readCode ctx issued `shouldReturn` Nothing
  forM_ (zip [5 ..] ["alicebakers", "crisisplans"]) $ \(n, label) -> void $ placed ctx aliceOrder {oLabel = label, oSecret = secretOf n}
  removeUnavailable oeUnavailable "bakery" `shouldReturn` Right "bakery"
  void $ placed ctx aliceOrder {oSecret = secretOf 7}

testNormalizedNames :: IO ()
testNormalizedNames = do
  map normalizedName ["Ali-ce", "h4m4s", "1s1s", "b0k0-h4r4m", "x2y6z7", "8a9e"] `shouldBe` ["alice", "hamas", "lsls", "bokoharam", "xzybzt", "bage"]
  map (matchesEntry "crisisplans") ["isis", "crisis", "plans"] `shouldBe` [False, True, True]
  map (`matchesEntry` "isis") ["isis", "isisa"] `shouldBe` [True, False]

testUnavailableFile :: IO ()
testUnavailableFile = do
  createDirectoryIfMissing True "tests/tmp"
  withTempDirectory "tests/tmp" "unavailable" $ \dir -> do
    let path = dir <> "/unavailable.txt"
    Right u <- readUnavailable (Just path)
    addUnavailable u "Hamas" `shouldReturn` Right "hamas"
    addUnavailable u "Boko-Haram" `shouldReturn` Right "bokoharam"
    addUnavailable u "h4m4s" `shouldReturn` Left (LRListed "hamas")
    addUnavailable u "--" `shouldReturn` Left LRNoLetters
    removeUnavailable u "HAMAS" `shouldReturn` Right "hamas"
    removeUnavailable u "hamas" `shouldReturn` Left (LRNotListed "hamas")
    T.lines <$> TIO.readFile path `shouldReturn` ["bokoharam"]
    Right again <- readUnavailable (Just path)
    unavailableName again "boko-haram1" `shouldReturn` True
    unavailableName again "hamas1" `shouldReturn` False
    TIO.writeFile path "bokoharam\n\n--\n"
    either id (const "read") <$> readUnavailable (Just path) `shouldReturn` "names.unavailable_file: line 3 has no letters or digits"
  Right none <- readUnavailable Nothing
  addUnavailable none "hamas" `shouldReturn` Left LRNoFile

keyC :: Secp256k1PrivateKey
keyC = privateKey "4c0883a69102937d6231471b5dbb6204fe5129617082792ae468d01a3f362318"

evmHash :: Address -> Text
evmHash = T.drop 2 . hex . unAddress

testOwnerListed :: IO ()
testOwnerListed = withOrders $ \ctx@Ctx {cNode = node, cRandom, cStore, cOrders = OrdersEnv {oeSanctions}} -> do
  Just sanctions@Sanctions {sFile} <- pure oeSanctions
  ownerC <- addressFromPrivateKey cRandom keyC
  let listedOrder = aliceOrder {oOwner = addressText ownerC, oKey = keyC}
      LabelHash bakersHash = labelHash "alicebakers"
      screenedAt = Just $ posixSecondsToUTCTime 1796464800
  answerCall node (registrarOf node) (selector "nameExpires(uint256)" <> bakersHash) $ Returns $ uint256 (0 :: Int)
  answerCall node fakeNamePolicy (selector "reservedNames(bytes32)" <> bakersHash) $ Returns $ uint256 (0 :: Int)
  void $ placed ctx aliceOrder {oLabel = "dynamis", oPrice = 20000, oSecret = secretOf 2}
  TIO.writeFile sFile $ T.unlines ["# ofac 2026-12-06T10:00:00Z 1", "# seco 2026-12-05T10:00:00Z 1", "evm:" <> evmHash ownerC <> "\t" <> addressText ownerC <> "\tofac:1 seco:2"]
  sanctionsPass sanctions (\_ -> pure ())
  (code, issued) <- issueCode ctx 8 2 id
  calls <- stubCalls (cStub ctx)
  invoiceRefused <- placeOrder ctx listedOrder
  invoiceRefused `shouldBe` refusedWith 403 "address_refused"
  answerFixture "invoice-address-refused" invoiceRefused
  codeRefused <- register ctx code listedOrder
  codeRefused `shouldBe` refusedWith 403 "address_refused"
  answerFixture "register-address-refused" codeRefused
  stubCalls (cStub ctx) `shouldReturn` calls
  pcReservedBy <$> readCode ctx issued `shouldReturn` Nothing
  void $ placed ctx aliceOrder
  void $ registered ctx code aliceOrder {oLabel = "alicebakers", oSecret = secretOf 3}
  withConnection cStore (\db -> DB.query_ db "SELECT label, sanctions_read_at FROM sx_badge_service_name_registrations ORDER BY label" :: IO [(Text, Maybe UTCTime)])
    `shouldReturn` [("alicebakers", screenedAt), ("alicebakery", screenedAt), ("dynamis", Nothing)]

testSanctionsFile :: IO ()
testSanctionsFile = do
  let evmKey = "evm:" <> T.replicate 20 "ab"
      btcKey = "btc:751e76e8199196d454941c45d1b3a323f1433bd6"
  parseSanctions (T.unlines ["# ofac 2026-12-06T10:00:00Z 2", "# uk 2026-12-06T09:00:00Z 1", "", evmKey <> "\t0xabab\tofac:1", evmKey <> "\tTRwq\tofac:2 uk:3", btcKey <> "\t1BgG\tseco:4"])
    `shouldBe` Right
      SanctionsList
        { slSources = [("ofac", posixSecondsToUTCTime 1796551200), ("uk", posixSecondsToUTCTime 1796547600)],
          slHashes =
            M.fromList
              [ (LHEvm $ BC.replicate 20 '\xab', [ListedAddress "0xabab" "ofac:1", ListedAddress "TRwq" "ofac:2 uk:3"]),
                (LHBtc $ unhex "751e76e8199196d454941c45d1b3a323f1433bd6", [ListedAddress "1BgG" "seco:4"])
              ]
        }
  parseSanctions (T.unlines ["# ofac 2026-12-06T10:00:00Z 1", "evm:abab\t0xabab\tofac:1"]) `shouldBe` Left "line 2: a hash of another length or not hex"
  parseSanctions "# ofac yesterday 1\n" `shouldBe` Left "line 1: a source line without an ISO 8601 time"
  parseSanctions "0xabab ofac:1\n" `shouldBe` Left "line 1: neither a source line nor a hash, an address and its entries"
  parseSanctions "# ofac 2026-12-06T10:00:00Z 1\nxmr:abab\t44d\tofac:1\n" `shouldBe` Left "line 2: a hash other than evm: or btc:"
  parseSanctions "" `shouldBe` Left "no source line"
  parseSanctions (evmKey <> "\t0xabab\tofac:1\n") `shouldBe` Left "no source line"

testScriptHash :: IO ()
testScriptHash = do
  let keyHash = "751e76e8199196d454941c45d1b3a323f1433bd6"
      program = BC.concat (replicate 32 "1f")
      hashOf = Just . LHBtc . unhex
  scriptHash (unhex $ "76a914" <> keyHash <> "88ac") `shouldBe` hashOf keyHash
  scriptHash (unhex $ "a914" <> keyHash <> "87") `shouldBe` hashOf keyHash
  scriptHash (unhex $ "0014" <> keyHash) `shouldBe` hashOf keyHash
  scriptHash (unhex $ "0020" <> program) `shouldBe` hashOf program
  scriptHash (unhex $ "5120" <> program) `shouldBe` hashOf program
  scriptHash (unhex "210279be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798ac") `shouldBe` hashOf keyHash
  scriptHash (unhex "410479be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798483ada7726a3c4655da4fbfc0e1108a8fd17b448a68554199c47d08ffb10d4b8ac")
    `shouldBe` hashOf "91b24bf9f5288532960ac687abb035127b1d28a5"
  scriptHash (unhex $ "0015" <> keyHash) `shouldBe` Nothing
  scriptHash (unhex "6a0401020304") `shouldBe` Nothing

testBitcoinNodeClient :: IO ()
testBitcoinNodeClient = do
  manager <- newManager defaultManagerSettings
  Warp.testWithApplication (pure fakeNode) $ \port -> do
    let node = NodeConfig {ncUrl = "http://127.0.0.1:" <> tshow port, ncUser = "store", ncPassword = "secret"}
        since = posixSecondsToUTCTime 1796499940
        payers n = payerHashes manager providerTimeoutMicros n since
        keyHash = LHBtc $ BC.replicate 20 '\x11'
        program = LHBtc $ BC.replicate 20 '\x22'
    payers node ["tx-a"] `shouldReturn` Right (Just [keyHash])
    payers node ["tx-m"] `shouldReturn` Right (Just [program])
    payers node ["tx-a", "tx-m", "tx-a"] `shouldReturn` Right (Just [keyHash, program])
    payers node ["tx-late"] `shouldReturn` Right (Just [LHBtc $ BC.replicate 20 '\x33'])
    payers node ["tx-u"] `shouldReturn` Right Nothing
    payers node ["tx-a", "tx-u"] `shouldReturn` Right Nothing
    payers node ["tx-gone"] `shouldReturn` Left (ProviderError "bitcoin node: transaction tx-gone is in no block since its invoice was created")
    Left (ProviderDenied refused) <- payers node {ncPassword = "wrong"} ["tx-a"]
    refused `shouldSatisfy` T.isPrefixOf "bitcoin node getbestblockhash failed: HTTP 401"
  where
    fakeNode :: Application
    fakeNode req respond = do
      body <- strictRequestBody req
      let reply status v = respond $ responseLBS status [(hContentType, "application/json")] (J.encode v)
          ok result = reply status200 $ J.object ["result" .= result, "error" .= J.Null, "id" .= ("store" :: Text)]
          unknown = reply status500 $ J.object ["result" .= J.Null, "error" .= J.object ["code" .= (-5 :: Int), "message" .= ("No such transaction" :: Text)], "id" .= ("store" :: Text)]
          spending prev = ok $ J.object ["vin" .= [J.object ["txid" .= (prev :: Text), "vout" .= (0 :: Int)]]]
          script scriptHex = J.object ["scriptPubKey" .= J.object ["hex" .= (scriptHex :: Text)]]
      if lookup "Authorization" (requestHeaders req) /= Just "Basic c3RvcmU6c2VjcmV0"
        then reply status401 J.Null
        else case J.decode body >>= parseMaybe (J.withObject "call" $ \o -> (,) <$> o J..: "method" <*> o J..: "params") :: Maybe (Text, [J.Value]) of
          Just ("getbestblockhash", []) -> ok ("b2" :: Text)
          Just ("getblock", [J.String h, _]) -> maybe unknown ok (lookup h blocks)
          Just ("getrawtransaction", [J.String "tx-m", _]) -> spending "prev-m"
          Just ("getrawtransaction", [J.String "tx-u", _]) -> spending "prev-u"
          Just ("getrawtransaction", [J.String "tx-a", J.Number 2, J.String "b1"]) ->
            ok $ J.object ["vin" .= [J.object ["prevout" .= script ("76a914" <> T.replicate 20 "11" <> "88ac")], J.object ["coinbase" .= ("03" :: Text)]]]
          Just ("getrawtransaction", [J.String "tx-late", J.Number 2, J.String "o5"]) ->
            ok $ J.object ["vin" .= [J.object ["prevout" .= script ("a914" <> T.replicate 20 "33" <> "87")]]]
          Just ("gettxout", [J.String "prev-m", J.Number 0, J.Bool False]) -> ok $ script ("0014" <> T.replicate 20 "22")
          Just ("gettxout", _) -> ok J.Null
          _ -> unknown
    blocks = [("b2", block 1796500900 [] (Just "b1")), ("b1", block 1796500300 ["tx-a"] (Just "o12"))] <> [(old n, block (1796489000 - n) ["tx-late" | n == 5] (if n > 0 then Just (old (n - 1)) else Nothing)) | n <- [0 .. 12]]
    old :: Int -> Text
    old n = "o" <> tshow n
    block :: Int -> [Text] -> Maybe Text -> J.Value
    block time txs previous = J.object $ ["time" .= time, "tx" .= txs] <> maybe [] (\p -> ["previousblockhash" .= p]) previous

testPayerScreening :: IO ()
testPayerScreening = do
  withOrders $ \ctx@Ctx {cStore, cOrders = OrdersEnv {oePhases}} -> do
    (invId, _) <- placed ctx aliceOrder
    settleScreened ctx invId `shouldReturn` ISPaid
    r <- invoiceRegistration ctx invId
    (nrPhase r, orderLive r) `shouldBe` (OScreening, True)
    withTransaction cStore (`labelHolder` nrLabelHash r) `shouldReturn` Just (nrId r)
    viewOf ctx invId `shouldReturn` (Just "screening", Just (J.Bool True))
    now <- readIORef (cClock ctx)
    finishScreening cStore (Just oePhases) invId (Just t0) (Screened $ Just t0) now `shouldReturn` Just "its name order is queued"
    finishScreening cStore (Just oePhases) invId (Just t0) (Screened $ Just t0) now `shouldReturn` Nothing
    nrPhase <$> invoiceRegistration ctx invId `shouldReturn` OQueued
    viewOf ctx invId `shouldReturn` (Just "queued", Nothing)
    screeningOf cStore `shouldReturn` [(Just t0, Nothing)]
  withOrders $ \ctx@Ctx {cStore, cOrders = OrdersEnv {oePhases}} -> do
    (invId, _) <- placed ctx aliceOrder
    settleScreened ctx invId `shouldReturn` ISPaid
    now <- readIORef (cClock ctx)
    let listed = [ListedAddress "1BgG" "seco:4", ListedAddress "bc1q" "ofac:1", ListedAddress "1BgG" "seco:4"]
    finishScreening cStore (Just oePhases) invId (Just t0) (Listed listed) now `shouldReturn` Just "its name order is held and its name is free"
    r <- invoiceRegistration ctx invId
    (nrPhase r, orderLive r) `shouldBe` (OHeld, False)
    withTransaction cStore (`labelHolder` nrLabelHash r) `shouldReturn` Nothing
    viewOf ctx invId `shouldReturn` (Just "screening", Just (J.Bool True))
    screeningOf cStore `shouldReturn` [(Just t0, Just "1BgG: seco:4; bc1q: ofac:1")]
    session <- newSessionOf ctx
    (pk, binding) <- bindingOf ctx keyA ownerA [] 3600
    foundPhases . snd <$> sendNames ctx session pk (namesRequest binding ["type" .= ("find" :: Text)]) `shouldReturn` [J.String "screening"]
  forM_ [(Screened (Just t0), "its taken order is credited its price", Just alicePrice, Just "taken"), (Listed [ListedAddress "1BgG" "seco:4"], "its taken order is credited nothing", Nothing, Just "screening")] $ \(screening, outcome, credited, shown) ->
    withOrders $ \ctx@Ctx {cStore, cOrders = OrdersEnv {oePhases}} -> do
      (aliceInv, _) <- placed ctx aliceOrder
      (bobInv, _) <- placed ctx (bobOrder 2)
      settleScreened ctx aliceInv `shouldReturn` ISPaid
      settleScreened ctx bobInv `shouldReturn` ISPaid
      NameRegistrationOrder {nrId, nrPhase, nrVersion = takenVersion} <- invoiceRegistration ctx bobInv
      nrPhase `shouldBe` OTaken orderTime
      fmap blAmount <$> withTransaction cStore (`getBalance` nrId) `shouldReturn` Nothing
      fst <$> viewOf ctx bobInv `shouldReturn` Just "screening"
      now <- readIORef (cClock ctx)
      finishScreening cStore (Just oePhases) bobInv (Just t0) screening now `shouldReturn` Just outcome
      fmap blAmount <$> withTransaction cStore (`getBalance` nrId) `shouldReturn` credited
      fst <$> viewOf ctx bobInv `shouldReturn` shown
      released <- invoiceRegistration ctx bobInv
      (nrVersion released > takenVersion) `shouldBe` isJust credited
  where
    settleScreened Ctx {cStore, cWeb, cOrders, cClock} invId = readIORef cClock >>= settleOrderAs Screen cStore (weWaiters cWeb) (Just $ oePhases cOrders) invId settled
    viewOf ctx invId = do
      (_, view) <- answerOf <$> webGet (cClient ctx) ("/api/invoice/" <> T.unpack (invoiceText invId))
      pure (phaseOf . registrationOf =<< view, (`fieldOf` "screening") =<< view)
    screeningOf st = withConnection st (\db -> DB.query_ db "SELECT sanctions_read_at, held_for FROM sx_badge_service_invoices WHERE screened_at IS NOT NULL" :: IO [(Maybe UTCTime, Maybe Text)])
    invoiceText (InvoiceId t) = t
    foundPhases = \case
      Just o | Just (J.Array rs) <- fieldOf o "registrations" -> [p | J.Object r <- foldr (:) [] rs, Just p <- [fieldOf r "phase"]]
      _ -> []

testSanctionsPass :: IO ()
testSanctionsPass = do
  createDirectoryIfMissing True "tests/tmp"
  withTempDirectory "tests/tmp" "sanctions" $ \dir -> do
    let path = dir <> "/sanctioned-addresses.txt"
        listed = either (error . show) id $ parseChecksumAddress ownerAText
    now <- posixSecondsToUTCTime . fromInteger . floor . utcTimeToPOSIXSeconds <$> getCurrentTime
    alerts <- newIORef []
    Just s <- newSanctions (Just path)
    let pass = sanctionsPass s (\a -> modifyIORef' alerts (a :))
        taken = reverse <$> atomicModifyIORef' alerts (\as -> ([], as))
        isoAt = T.pack . iso8601Show
        noList = "sanctions: no list is read from " <> T.pack path <> ", so no wallet is screened; sales continue"
    pass
    unread <- taken
    map (T.isInfixOf "cannot be read, so the last list read is kept") unread `shouldBe` [True, False]
    drop 1 unread `shouldBe` [noList]
    pass
    taken `shouldReturn` []
    TIO.writeFile path $ T.unlines ["# ofac " <> isoAt now <> " 1", "# seco " <> isoAt (addUTCTime (-3 * 86400) now) <> " 0", "evm:" <> evmHash listed <> "\t" <> ownerAText <> "\tofac:1"]
    pass
    taken
      `shouldReturn` [ "sanctions: the seco list was read at " <> isoAt (addUTCTime (-3 * 86400) now) <> ", more than 2 days ago; sales continue",
                       "sanctions: the uk list is not in " <> T.pack path <> "; sales continue"
                     ]
    screenOwner (Just s) listed `shouldReturn` Listed [ListedAddress ownerAText "ofac:1"]
    pass
    taken `shouldReturn` []
    TIO.writeFile path "# ofac yesterday 1\n"
    setModificationTime path (addUTCTime 60 now)
    pass
    taken `shouldReturn` ["sanctions: " <> T.pack path <> " is malformed, so the last list read is kept: line 1: a source line without an ISO 8601 time"]
    screenOwner (Just s) listed `shouldReturn` Listed [ListedAddress ownerAText "ofac:1"]
    TIO.writeFile path ""
    setModificationTime path (addUTCTime 120 now)
    pass
    taken `shouldReturn` ["sanctions: " <> T.pack path <> " is malformed, so the last list read is kept: no source line"]
    screenOwner (Just s) listed `shouldReturn` Listed [ListedAddress ownerAText "ofac:1"]
    removeFile path
    pass
    map (T.isInfixOf "cannot be read, so the last list read is kept") <$> taken `shouldReturn` [True]
  screenOwner Nothing (either (error . show) id $ parseChecksumAddress ownerAText) `shouldReturn` Screened Nothing

testNameCheckUnavailable :: IO ()
testNameCheckUnavailable = withOrders $ \ctx@Ctx {cNode = node} -> do
  setFault node "eth_getBlockByNumber" HttpFailure
  placeOrder ctx aliceOrder `shouldReturn` refusedWith 503 "name_check_unavailable"
  clearFault node "eth_getBlockByNumber"
  answerCall node fakeController (rentPriceCall 11) $ Reverts ""
  placeOrder ctx aliceOrder `shouldReturn` refusedWith 503 "name_check_unavailable"
  answerCall node fakeController (rentPriceCall 11) $ Returns $ rentPriceAnswer 9999
  placeOrder ctx aliceOrder {oPrice = 9999} `shouldReturn` refusedWith 503 "name_check_unavailable"
  stubCalls (cStub ctx) `shouldReturn` []
  registrationsOf ctx ownerA `shouldReturn` []

testSizes :: IO ()
testSizes = withOrders $ \ctx -> do
  padded <- KM.insert "padding" (J.String $ T.replicate 16384 "a") <$> signedBody (cRandom ctx) aliceOrder
  postOrder ctx padded `shouldReturn` refusedWith 400 "bad_request"
  longest <- signedBody (cRandom ctx) aliceOrder {oSealed = T.replicate 11095 "a"}
  LB.length (J.encode longest) `shouldSatisfy` (< 16384)
  fst <$> postOrder ctx longest `shouldReturn` 200
  byA <- namesAs ctx keyA ownerA
  longestCommand <- orderCommand ctx aliceOrder {oLabel = "dynamis", oPrice = 20000, oSecret = secretOf 2, oSealed = T.replicate 11095 "a"}
  fst <$> byA longestCommand `shouldReturn` 200

testOrderFormats :: IO ()
testOrderFormats = do
  g <- C.newRandom
  good <- signedBody g aliceOrder
  longest <- signedBody g aliceOrder {oSealed = T.replicate 11095 "a"}
  let sentOrder body = Orders.parseBody "order" (fromMaybe J.Null $ KM.lookup "order" body) :: Either Orders.OrderRefusal Orders.SentOrder
      parses body = case sentOrder body >>= Orders.legacyOrderRequest of
        Left (Orders.ORBadRequest _) -> False
        _ -> True
      with k v = inOrder (KM.insert k v) good
      withField k v = inFields (KM.insert k v) good
      without k = inFields (KM.delete k) good
  map parses [good, longest] `shouldBe` [True, True]
  void (sentOrder $ withField "terms" (J.String "2026-10-01")) `shouldSatisfy` \case
    Left (Orders.ORBadRequest reason) -> "$.fields.terms" `T.isInfixOf` reason
    _ -> False
  forM_
    ( [ withField "labelHash" (J.String $ T.toUpper $ hex $ (\(LabelHash h) -> h) alice),
        withField "commitment" (J.String "0x1234"),
        with "owner" (J.String $ T.toLower ownerAText),
        withField "duration" (J.Number (-1)),
        with "timestamp" "1792574100",
        withField "length" (J.Number 1e30),
        withField "length" "11",
        without "sealed",
        withField "sealed" (J.String $ T.replicate 11096 "a"),
        without "terms",
        withField "terms" (J.Number 20261023),
        inOrder (KM.delete "signature") good
      ]
        <> map (withField "terms" . J.String) malformedTerms
    )
    $ \body -> (body, parses body) `shouldBe` (body, False)

testFormats :: IO ()
testFormats = withOrders $ \ctx -> do
  good <- signedBody (cRandom ctx) aliceOrder
  let with k v = KM.insert k v good
      lowerOwner = J.String $ T.toLower ownerAText
  forM_
    [ inOrder (KM.insert "owner" lowerOwner) good,
      with "method" "eth",
      with "price" (J.Number 100.5),
      KM.delete "kind" good,
      with "kind" "badge"
    ]
    $ \body -> postOrder ctx body `shouldReturn` refusedWith 400 "bad_request"
  forM_ [5, 64] $ \len -> postOrder ctx (inFields (KM.insert "length" (J.Number len)) good) `shouldReturn` refusedWith 400 "invalid_name"
  stubCalls (cStub ctx) `shouldReturn` []

-- | The name on the operator's community list.
listName :: Text -> NamesConfig -> NamesConfig
listName label cfg = cfg {nCommunity = M.insert (labelHash label) bakers (nCommunity cfg)}

threeYears :: NamesConfig -> NamesConfig
threeYears cfg = cfg {nYears = 3}

bakers :: Text
bakers = "bakers and bakeries in Portugal"

newerTerms, olderTerms :: Text
newerTerms = T.drop 2 $ hex fakeNewGeneralTerms
olderTerms = T.drop 2 $ hex $ C.sha256Hash "older general terms"

-- | The terms a listed name's order signs, with the hash of the policy's community terms.
communityTerms :: Text
communityTerms = communityTermsOf fakeCommunityTerms

communityTermsOf :: ByteString -> Text
communityTermsOf h = "community/" <> T.drop 2 (hex h)

-- | terms_changed with the current terms of the name's kind and its community entry.
termsChanged :: ByteString -> Maybe Text -> (Int, Maybe J.Object)
termsChanged text community =
  ( 409,
    Just $
      KM.fromList
        [ ("type", "terms_changed"),
          ("terms", termsEntry text),
          ("community", maybe J.Null (communityEntry . Just) community)
        ]
  )

-- | Community terms other than the policy's.
otherCommunityTerms :: Text
otherCommunityTerms = communityTermsOf fakeNewCommunityTerms

-- | A listed name's community entry: the ini's text and its years.
communityEntry :: Maybe Text -> J.Value
communityEntry for = J.object $ maybe [] (\f -> ["for" .= f]) for <> ["years" .= (2 :: Int)]

termsEntry :: ByteString -> J.Value
termsEntry text = J.object ["hash" .= hex (fakeTermsHash text), "link" .= fakeTermsLink text]

-- | The policy lists the name as a community name.
listOnChain :: Ctx -> Text -> IO ()
listOnChain Ctx {cNode} label = listCommunityName cNode $ labelHash label

-- | Signed as sent, so only their format refuses them.
malformedTerms :: [Text]
malformedTerms = ["", T.replicate 74 "a", "2026-10-01", T.toUpper plainTerms, "community " <> plainTerms, "community+" <> plainTerms, "communit\233/" <> plainTerms]

-- | alicebakery's ini line without the policy's listing is a plain name.
testCheckTerms :: IO ()
testCheckTerms = withOrders $ \ctx0 -> withSettings (listName "dynamis" . listName "alicebakery") ctx0 $ \ctx@Ctx {cOrders = OrdersEnv {oeConfig, oeContracts}} -> do
  listOnChain ctx "dynamis"
  let dynamis = aliceOrder {oLabel = "dynamis", oSecret = secretOf 2, oPrice = 20000}
      checked o = Orders.checkTerms oeConfig oeContracts (fieldsOf o)
      changed o = (\v -> ((oLabel o, oTerms o), v)) . (\case Left (Orders.ORTermsChanged _ _) -> True; _ -> False) <$> checked o
  forM_ ([aliceOrder {oTerms = t} | t <- [olderTerms, communityTerms, newerTerms]] <> [dynamis {oTerms = t} | t <- [plainTerms, olderTerms, otherCommunityTerms, "community/" <> newerTerms]]) $ \o ->
    changed o `shouldReturn` ((oLabel o, oTerms o), True)
  mapM checked [aliceOrder, dynamis {oTerms = communityTerms}] `shouldReturn` [Right (), Right ()]

testTermsChanged :: IO ()
testTermsChanged = withOrders $ \ctx0 -> withSettings (listName "dynamis" . listName "alicebakery") ctx0 $ \ctx -> do
  listOnChain ctx "dynamis"
  let dynamis = aliceOrder {oLabel = "dynamis", oSecret = secretOf 2, oPrice = 20000}
  placeOrder ctx aliceOrder {oTerms = olderTerms} `shouldReturn` termsChanged fakeGeneralTermsText Nothing
  placeOrder ctx dynamis {oTerms = plainTerms} `shouldReturn` termsChanged fakeCommunityTermsText (Just bakers)
  stubCalls (cStub ctx) `shouldReturn` []
  registrationsOf ctx ownerA `shouldReturn` []
  (invId, v) <- placed ctx dynamis {oTerms = communityTerms}
  fieldOf (registrationOf v) "terms" `shouldBe` Just (J.toJSON $ agreed communityTerms)
  nrAgreedTerms <$> invoiceRegistration ctx invId `shouldReturn` agreed communityTerms
  void $ placed ctx aliceOrder

testOtherKindTerms :: IO ()
testOtherKindTerms = withOrders $ \ctx0 -> withSettings (listName "dynamis") ctx0 $ \ctx@Ctx {cNode = node} -> do
  listOnChain ctx "dynamis"
  let dynamis = aliceOrder {oLabel = "dynamis", oSecret = secretOf 2, oPrice = 20000, oTerms = communityTerms}
  setGeneralTerms node fakeNewGeneralTermsText
  (community, _) <- placed ctx dynamis
  setCommunityTerms node fakeNewCommunityTermsText
  (plain, _) <- placed ctx aliceOrder {oTerms = newerTerms}
  mapM (fmap nrAgreedTerms . invoiceRegistration ctx) [community, plain] `shouldReturn` map agreed [communityTerms, newerTerms]

testTermsUnavailable :: IO ()
testTermsUnavailable = withOrders $ \ctx0 -> withSettings (listName "dynamis") ctx0 $ \ctx@Ctx {cNode = node} -> do
  listOnChain ctx "dynamis"
  (code, issued) <- issueCode ctx 8 2 id
  let dynamis = aliceOrder {oLabel = "dynamis", oSecret = secretOf 2, oPrice = 20000, oTerms = communityTerms}
      unavailable = (503, Just $ KM.fromList [("type", "terms_unavailable"), ("wait", J.Null)])
  setCommunityTerms node ""
  placeOrder ctx dynamis `shouldReturn` unavailable
  setGeneralTerms node ""
  placeOrder ctx aliceOrder `shouldReturn` unavailable
  termsUnset <- register ctx code aliceOrder
  termsUnset `shouldBe` unavailable
  answerFixture "register-terms-unavailable" termsUnset
  answerCall node fakeNamePolicy (selector "generalTermsLink()") $ Returns $ abiTuple [Dynamic $ abiBytes "https://example.org/terms.md"]
  placeOrder ctx aliceOrder `shouldReturn` unavailable
  setGeneralTerms node fakeNewGeneralTermsText
  answerText node (fakeTermsPath fakeNewGeneralTermsText) $ TextAnswer status404 [] ""
  placeOrder ctx aliceOrder {oTerms = newerTerms} `shouldReturn` (503, Just $ KM.fromList [("type", "terms_unavailable"), ("wait", J.Number 30)])
  r <- signedBody (cRandom ctx) aliceOrder {oTerms = newerTerms} >>= webRequestBody (cClient ctx) "POST" "/api/invoice" [(hContentType, "application/json")] . J.encode
  (statusOf r, lookup "Retry-After" $ responseHeaders r) `shouldSatisfy` \(status, retryAfter) -> status == 503 && maybe False (> "0") retryAfter
  stubCalls (cStub ctx) `shouldReturn` []
  pcReservedBy <$> readCode ctx issued `shouldReturn` Nothing
  registrationsOf ctx ownerA `shouldReturn` []

testCommunityTerms :: IO ()
testCommunityTerms = withOrders $ \ctx0 -> withSettings (listName "alicebakery" . vectorTermStart) ctx0 $ \ctx -> do
  listOnChain ctx "alicebakery"
  writeIORef (cClock ctx) (posixSecondsToUTCTime $ fromIntegral $ oTimestamp vectorOrder)
  (postOrder ctx =<< withReveal (cRandom ctx) vectorOrder (withSignature vectorSignature $ unsignedBody vectorOrder)) `shouldReturn` termsChanged fakeCommunityTermsText (Just bakers)
  let community = vectorOrder {oTerms = communityTerms}
      communitySignature = "0x11ade94c79f14bdfde60b23f60f217206b7fd6b29504a2e3020eaef5dabbf24c39330b92099ce6564c36c0a2e484c91a5a9cfa341285a05a169bafbb1dfd1cb01c"
  KM.delete "reveal" <$> signedBody (cRandom ctx) community >>= (`shouldBe` withSignature communitySignature (unsignedBody community))
  (status, v) <- postOrder ctx =<< withReveal (cRandom ctx) community (withSignature communitySignature (unsignedBody community))
  (status, (`fieldOf` "terms") . registrationOf =<< v, (`fieldOf` "community") . registrationOf =<< v)
    `shouldBe` (200, Just (J.toJSON $ agreed communityTerms), Just (communityEntry $ Just bakers))

testTermsAfterRestart :: IO ()
testTermsAfterRestart = withOrders $ \ctx@Ctx {cNode, cOpenStore, cOrders, cRandom} -> do
  void $ placed ctx aliceOrder
  answerText cNode (fakeTermsPath fakeGeneralTermsText) $ TextAnswer status404 [] ""
  st <- cOpenStore
  ct <- newContracts st TLDSimplex minPriceCentsPerYear =<< fakeChainClient cRandom cNode
  withSettings id ctx {cOrders = cOrders {oeContracts = ct}} $ \restarted ->
    void $ placed restarted aliceOrder {oOwner = ownerBText, oKey = keyB, oSecret = secretOf 3}
  fetchedTexts cNode `shouldReturn` [fakeTermsPath fakeGeneralTermsText]

testResendAfterBump :: IO ()
testResendAfterBump = withOrders $ \ctx -> do
  body <- signedBody (cRandom ctx) aliceOrder
  (invId@(InvoiceId invText), view) <- placed ctx aliceOrder
  setGeneralTerms (cNode ctx) fakeNewGeneralTermsText
  advance ctx 60
  let later = aliceOrder {oTimestamp = seconds orderTime + 60}
  postOrder ctx body `shouldReturn` (200, Just view)
  placed ctx later `shouldReturn` (invId, view)
  placeOrder ctx later {oTerms = newerTerms} `shouldReturn` refusedWith 409 "order_exists"
  fst <$> post ctx ("/api/invoice/" <> T.unpack invText <> "/cancel") "" `shouldReturn` 200
  (newer, _) <- placed ctx later {oTerms = newerTerms}
  newer `shouldNotBe` invId
  [n, o] <- mapM (invoiceRegistration ctx) [newer, invId]
  (nrAgreedTerms n, nrAgreedTerms o) `shouldBe` (agreed newerTerms, agreed plainTerms)
  nrOrderHash n `shouldNotBe` nrOrderHash o
  (status, v) <- postOrder ctx body
  (status, (`fieldOf` "invoiceId") =<< v, (`fieldOf` "status") =<< v) `shouldBe` (200, Just (J.String invText), Just "expired")

testTermsCheckOrder :: IO ()
testTermsCheckOrder = withOrders $ \ctx@Ctx {cNode = node} -> do
  let old = aliceOrder {oTerms = olderTerms}
  void $ placed ctx aliceOrder {oOwner = ownerBText, oKey = keyB, oSecret = secretOf 5}
  placeOrder ctx old {oOwner = ownerBText, oKey = keyB, oSecret = secretOf 6} `shouldReturn` refusedWith 409 "order_exists"
  placeOrder ctx old {oTimestamp = seconds orderTime + 601} `shouldReturn` refusedWith 400 "bad_request"
  placeOrder ctx old {oDuration = oDuration old + fromIntegral slackSeconds + 1} `shouldReturn` refusedWith 400 "bad_request"
  placeOrder ctx old {oPrice = 9000} `shouldReturn` termsChanged fakeGeneralTermsText Nothing
  answerCall node fakeNamePolicy reservedNamesCall $ Returns $ uint256 (1 :: Int)
  placeOrder ctx old `shouldReturn` termsChanged fakeGeneralTermsText Nothing
  setFault node "eth_call" HttpFailure
  placeOrder ctx old `shouldReturn` refusedWith 503 "name_check_unavailable"
  length <$> stubCalls (cStub ctx) `shouldReturn` 1

-- code orders

-- | A prepaid code as the operator issues it, with its text as the page sends it.
issueCode :: Ctx -> Int -> Int -> (NewPrepaidCode -> NewPrepaidCode) -> IO (Text, PrepaidCode)
issueCode Ctx {cStore, cRandom} len years change = do
  code <- randomNamePrepaidCode cRandom (fromJust $ nameLength len)
  let new = change NewPrepaidCode {npcCodeHash = prepaidCodeHash code, npcMinLength = len, npcYears = years, npcPaymentStatus = CPSPaid, npcExpiresAt = Nothing, npcIssuer = FromConsole}
  stored <- withTransaction cStore $ \db ->
    insertPrepaidCode db new orderTime >>= \case
      Right codeId -> getPrepaidCodeById db codeId
      Left e -> error $ "code not issued: " <> show e
  pure (formatNameCode code, stored)

unissuedCode :: Ctx -> Int -> IO Text
unissuedCode Ctx {cRandom} len = formatNameCode <$> randomNamePrepaidCode cRandom (fromJust $ nameLength len)

readCode :: Ctx -> PrepaidCode -> IO PrepaidCode
readCode Ctx {cStore} PrepaidCode {pcId} = withTransaction cStore (`getPrepaidCodeById` pcId)

-- | The body of /api/name/register: the order's fields and the code, without a kind, method or price.
signedCodeBody :: Ctx -> Text -> Order -> IO J.Object
signedCodeBody ctx code o = KM.insert "code" (J.String code) . KM.delete "kind" . KM.delete "method" . KM.delete "price" <$> signedBody (cRandom ctx) o

postRegister :: Ctx -> J.Object -> IO (Int, Maybe J.Object)
postRegister ctx = post ctx "/api/name/register" . J.encode

register :: Ctx -> Text -> Order -> IO (Int, Maybe J.Object)
register ctx code o = signedCodeBody ctx code o >>= postRegister ctx

-- | A code order's registration id, failing the test unless the order was accepted with that alone.
registered :: Ctx -> Text -> Order -> IO RegistrationId
registered ctx code o =
  register ctx code o >>= \case
    (200, Just v) | [("registrationId", J.String rid)] <- KM.toList v -> pure $ RegistrationId rid
    other -> error $ "code order refused: " <> show other

registrationAnswer :: RegistrationId -> (Int, Maybe J.Object)
registrationAnswer (RegistrationId rid) = (200, Just $ KM.fromList [("registrationId", J.String rid)])

registrationById :: Ctx -> RegistrationId -> IO NameRegistrationOrder
registrationById Ctx {cStore} rid = withTransaction cStore $ \db -> fromJust <$> getRegistration db rid

testCodeOrder :: IO ()
testCodeOrder = withOrders $ \ctx -> do
  (code, issued@PrepaidCode {pcId, pcCodeHash}) <- issueCode ctx 8 2 id
  rid <- registered ctx code aliceOrder
  r <- registrationById ctx rid
  (nrPhase r, nrVersion r, nrYears r, nrPrice r, nrPayment r) `shouldBe` (OQueued, 1, 2, 0, OPCode pcId)
  (nrOwner r, nrDuration r, nrCommitment r, nrSealed r, nrAgreedTerms r) `shouldBe` (ownerA, durationAt orderTime, ofCommitment (fieldsOf aliceOrder), oSealed aliceOrder, agreed plainTerms)
  nrOrderHash r `shouldBe` orderHash ownerA (fieldsOf aliceOrder) (OTCode pcCodeHash)
  held <- readCode ctx issued
  (pcReservedBy held, pcReservedAt held, pcSpentAt held) `shouldBe` (Just rid, Just orderTime, Nothing)
  stubCalls (cStub ctx) `shouldReturn` []

testCodeResend :: IO ()
testCodeResend = withOrders $ \ctx -> do
  (code, PrepaidCode {pcId}) <- issueCode ctx 8 2 id
  body <- signedCodeBody ctx code aliceOrder
  rid <- registered ctx code aliceOrder
  advance ctx 60
  register ctx code aliceOrder {oTimestamp = seconds orderTime + 60} `shouldReturn` registrationAnswer rid
  setGeneralTerms (cNode ctx) fakeNewGeneralTermsText
  register ctx code aliceOrder `shouldReturn` registrationAnswer rid
  register ctx code aliceOrder {oTerms = newerTerms, oTimestamp = seconds orderTime + 60} `shouldReturn` refusedWith 409 "order_exists"
  r <- registrationById ctx rid
  now <- readIORef (cClock ctx)
  withTransaction (cStore ctx) $ \db -> do
    updateRegistration db r {nrPhase = ORegistered (RoundedSystemTime $ fromIntegral $ seconds now + 31536000) Nothing now} now `shouldReturn` Written 2
    spendLandedPrepaidCode db pcId rid now `shouldReturn` True
  advance ctx 3600
  setFault (cNode ctx) "eth_call" HttpFailure
  postRegister ctx body `shouldReturn` refusedWith 400 "bad_request"
  register ctx code aliceOrder {oTimestamp = seconds orderTime + 3660} `shouldReturn` registrationAnswer rid
  length <$> registrationsOf ctx ownerA `shouldReturn` 1

testCodeTermsChanged :: IO ()
testCodeTermsChanged = withOrders $ \ctx0 -> withSettings (listName "dynamis") ctx0 $ \ctx -> do
  listOnChain ctx "dynamis"
  (code, issued) <- issueCode ctx 7 2 id
  let dynamis = aliceOrder {oLabel = "dynamis", oSecret = secretOf 2}
  register ctx code aliceOrder {oTerms = olderTerms} `shouldReturn` termsChanged fakeGeneralTermsText Nothing
  communityChanged <- register ctx code dynamis {oTerms = plainTerms}
  communityChanged `shouldBe` termsChanged fakeCommunityTermsText (Just bakers)
  answerFixture "register-terms-changed" communityChanged
  pcReservedBy <$> readCode ctx issued `shouldReturn` Nothing
  rid <- registered ctx code dynamis {oTerms = communityTerms}
  nrAgreedTerms <$> registrationById ctx rid `shouldReturn` agreed communityTerms
  pcReservedBy <$> readCode ctx issued `shouldReturn` Just rid

testCommunityInvoiceYears :: IO ()
testCommunityInvoiceYears = withOrders $ \ctx0 -> withSettings (threeYears . listName "dynamis") ctx0 $ \ctx -> do
  listOnChain ctx "dynamis"
  let dynamis = aliceOrder {oLabel = "dynamis", oSecret = secretOf 2, oPrice = 20000, oTerms = communityTerms}
  placeOrder ctx dynamis {oDuration = yearsDuration 3 orderTime} `shouldReturn` refusedWith 400 "bad_request"
  fst <$> placeOrder ctx dynamis `shouldReturn` 200
  map nrYears <$> registrationsOf ctx ownerA `shouldReturn` [3]

testCodeTermsCheckOrder :: IO ()
testCodeTermsCheckOrder = withOrders $ \ctx@Ctx {cStore, cNode = node} -> do
  let old = aliceOrder {oTerms = olderTerms}
  (code, _) <- issueCode ctx 8 2 id
  register ctx code old {oTimestamp = seconds orderTime + 601} `shouldReturn` refusedWith 400 "bad_request"
  register ctx code old {oDuration = oDuration old + fromIntegral slackSeconds + 1} `shouldReturn` refusedWith 400 "bad_request"
  (reserved, reservedCode) <- issueCode ctx 8 2 id
  placeCode cStore "holder" ownerB (order "holderone" 1) reservedCode `shouldReturn` Right ()
  (long, _) <- issueCode ctx 12 2 id
  (unpaid, _) <- issueCode ctx 8 2 $ \c -> c {npcPaymentStatus = CPSUnpaid}
  forM_ [reserved, long, unpaid] $ \c -> register ctx c old `shouldReturn` termsChanged fakeGeneralTermsText Nothing
  answerCall node fakeNamePolicy reservedNamesCall $ Returns $ uint256 (1 :: Int)
  register ctx code old `shouldReturn` termsChanged fakeGeneralTermsText Nothing
  setFault node "eth_call" HttpFailure
  register ctx code old `shouldReturn` refusedWith 503 "name_check_unavailable"
  length <$> registrationsOf ctx ownerA `shouldReturn` 0

testCodeOneFieldDiffers :: IO ()
testCodeOneFieldDiffers = withOrders $ \ctx -> do
  (code, _) <- issueCode ctx 7 2 id
  (other, otherCode) <- issueCode ctx 8 2 id
  void $ registered ctx code aliceOrder
  let variants =
        [ (code, aliceOrder {oLabel = "dynamis", oCommitment = Just aliceCommitment}),
          (code, aliceOrder {oSecret = secretOf 2}),
          (code, aliceOrder {oDuration = oDuration aliceOrder + 1}),
          (code, aliceOrder {oSealed = "sealed-alicebakery-2"}),
          (other, aliceOrder)
        ]
  forM_ variants $ \(c, o) -> register ctx c o `shouldReturn` refusedWith 409 "order_exists"
  -- the same fields as a paid order are another order
  placeOrder ctx aliceOrder `shouldReturn` refusedWith 409 "order_exists"
  pcReservedBy <$> readCode ctx otherCode `shouldReturn` Nothing
  length <$> registrationsOf ctx ownerA `shouldReturn` 1

testCodeBadSignature :: IO ()
testCodeBadSignature = withOrders $ \ctx -> do
  (code, issued) <- issueCode ctx 8 2 id
  register ctx code aliceOrder {oKey = keyB} `shouldReturn` refusedWith 400 "bad_request"
  good <- signedCodeBody ctx code aliceOrder
  postRegister ctx (inOrder (KM.delete "signature") good) `shouldReturn` refusedWith 400 "bad_request"
  unknown <- unissuedCode ctx 8
  register ctx unknown aliceOrder {oKey = keyB} `shouldReturn` refusedWith 400 "bad_request"
  register ctx code aliceOrder {oMethod = "card"} `shouldReturn` refusedWith 400 "bad_request"
  register ctx code aliceOrder {oContact = Just "https://smp8.simplex.im/a#contact"} `shouldReturn` (400, Just $ KM.fromList [("type", "invalid_link"), ("kind", "contact")])
  pcReservedBy <$> readCode ctx issued `shouldReturn` Nothing
  length <$> registrationsOf ctx ownerA `shouldReturn` 0

testCodeMeetsInvoice :: IO ()
testCodeMeetsInvoice = withOrders $ \ctx -> do
  (code, issued) <- issueCode ctx 8 2 id
  void $ placed ctx aliceOrder
  register ctx code aliceOrder `shouldReturn` refusedWith 409 "order_exists"
  register ctx code aliceOrder {oSecret = secretOf 2} `shouldReturn` refusedWith 409 "order_exists"
  -- another wallet sending the open order's commitment
  register ctx code aliceOrder {oOwner = ownerBText, oKey = keyB, oCommitment = Just aliceCommitment} `shouldReturn` refusedWith 409 "order_exists"
  pcReservedBy <$> readCode ctx issued `shouldReturn` Nothing
  length <$> registrationsOf ctx ownerA `shouldReturn` 1
  length <$> registrationsOf ctx ownerB `shouldReturn` 0

testCodeClosesOverdue :: IO ()
testCodeClosesOverdue = withOrders $ \ctx -> do
  (code, _) <- issueCode ctx 8 2 id
  (short, _) <- issueCode ctx 12 2 id
  (oldInv, _) <- placed ctx aliceOrder {oMethod = "card"}
  -- past the card invoice's 60 minutes, before any sweep
  advance ctx (61 * 60)
  now <- readIORef (cClock ctx)
  let next = aliceOrder {oSecret = secretOf 2, oTimestamp = seconds now, oDuration = durationAt now}
  register ctx short next `shouldReturn` refusedWith 409 "code_not_covering"
  orderLive <$> invoiceRegistration ctx oldInv `shouldReturn` True
  rid <- registered ctx code next
  Just oldRow <- getInvoice (cStore ctx) oldInv
  irStatus oldRow `shouldBe` ISExpired
  old <- invoiceRegistration ctx oldInv
  (nrPhase old, nrVersion old, nrReveal old) `shouldBe` (OClosed ICExpired, 2, Nothing)
  nrPhase <$> registrationById ctx rid `shouldReturn` OQueued
  calls <- stubCalls (cStub ctx)
  [c | c@StubCancel {} <- calls] `shouldBe` [StubCancel (irProviderRef oldRow)]

testCodeRefusals :: IO ()
testCodeRefusals = withOrders $ \ctx@Ctx {cStore} -> do
  unknown <- unissuedCode ctx 8
  let typo = T.init unknown <> (if T.last unknown == '0' then "1" else "0")
      ownerCode = "SN-DWPHS-6JBFR-ZR1MA-T5HQ9-P17QM-F5GM5"
  forM_ [unknown, typo, ownerCode, "not a code"] $ \c -> register ctx c aliceOrder `shouldReturn` refusedWith 400 "code_invalid"
  (reserved, reservedCode) <- issueCode ctx 8 2 id
  placeCode cStore "holder" ownerB (order "holderone" 1) reservedCode `shouldReturn` Right ()
  reservedAnswer <- register ctx reserved aliceOrder
  reservedAnswer `shouldBe` refusedWith 409 "code_reserved"
  answerFixture "register-code-reserved" reservedAnswer
  (expired, _) <- issueCode ctx 8 2 $ \c -> c {npcExpiresAt = Just orderTime}
  register ctx expired aliceOrder `shouldReturn` refusedWith 409 "code_expired"
  (unpaid, _) <- issueCode ctx 8 2 $ \c -> c {npcPaymentStatus = CPSUnpaid}
  register ctx unpaid aliceOrder `shouldReturn` refusedWith 409 "payment_pending"
  length <$> registrationsOf ctx ownerA `shouldReturn` 0

testCodeYears :: IO ()
testCodeYears = withOrders $ \ctx -> do
  (code, _) <- issueCode ctx 8 5 id
  register ctx code aliceOrder `shouldReturn` refusedWith 400 "bad_request"
  rid <- registered ctx code aliceOrder {oDuration = yearsDuration 5 orderTime}
  (nrYears &&& nrDuration) <$> registrationById ctx rid `shouldReturn` (5, yearsDuration 5 orderTime)

testCommunityCodeYears :: IO ()
testCommunityCodeYears = withOrders $ \ctx0 -> withSettings (listName "dynamis") ctx0 $ \ctx -> do
  listOnChain ctx "dynamis"
  (code, _) <- issueCode ctx 7 5 id
  let dynamis = aliceOrder {oLabel = "dynamis", oSecret = secretOf 2, oTerms = communityTerms}
  register ctx code dynamis {oDuration = yearsDuration 5 orderTime} `shouldReturn` refusedWith 400 "bad_request"
  rid <- registered ctx code dynamis
  (nrYears &&& nrDuration) <$> registrationById ctx rid `shouldReturn` (5, yearsDuration 2 orderTime)

testCodeNameChecks :: IO ()
testCodeNameChecks = withOrders $ \ctx@Ctx {cNode = node} -> do
  (code, issued) <- issueCode ctx 8 2 id
  (long, _) <- issueCode ctx 12 2 id
  let unreserved = pcReservedBy <$> readCode ctx issued `shouldReturn` Nothing
  answerCall node fakeNamePolicy reservedNamesCall $ Returns $ uint256 (1 :: Int)
  taken <- register ctx code aliceOrder
  taken `shouldBe` refusedWith 409 "name_taken"
  answerFixture "register-name-taken" taken
  register ctx long aliceOrder `shouldReturn` refusedWith 409 "name_taken"
  answerCall node fakeNamePolicy reservedNamesCall $ Returns $ uint256 (0 :: Int)
  unreserved
  setFault node "eth_call" HttpFailure
  register ctx code aliceOrder `shouldReturn` refusedWith 503 "name_check_unavailable"
  register ctx long aliceOrder `shouldReturn` refusedWith 503 "name_check_unavailable"
  unreserved
  length <$> registrationsOf ctx ownerA `shouldReturn` 0
  clearFault node "eth_call"
  void $ registered ctx code aliceOrder

testCodeSizes :: IO ()
testCodeSizes = withOrders $ \ctx -> do
  (code, _) <- issueCode ctx 8 2 id
  padded <- KM.insert "padding" (J.String $ T.replicate 16384 "a") <$> signedCodeBody ctx code aliceOrder
  postRegister ctx padded `shouldReturn` refusedWith 400 "bad_request"
  good <- signedCodeBody ctx code aliceOrder
  let with k v = KM.insert k v good
      withField k v = inFields (KM.insert k v) good
  forM_ [KM.delete "code" good, with "code" (J.Number 8), withField "labelHash" (J.String "0x1234")] $ \body ->
    postRegister ctx body `shouldReturn` refusedWith 400 "bad_request"
  forM_ ["[]", "{"] $ \body -> post ctx "/api/name/register" body `shouldReturn` refusedWith 400 "bad_request"
  -- the formats and the length come before the code
  forM_ [5, 64] $ \len -> postRegister ctx (KM.insert "code" "not a code" $ withField "length" (J.Number len)) `shouldReturn` refusedWith 400 "invalid_name"
  longest <- signedCodeBody ctx code aliceOrder {oSealed = T.replicate 11095 "a"}
  LB.length (J.encode longest) `shouldSatisfy` (< 16384)
  fst <$> postRegister ctx longest `shouldReturn` 200

-- | Both orders wait while the test holds the code's turn, so neither checks or reserves the code outside it.
testConcurrentCodeOrders :: IO ()
testConcurrentCodeOrders = withOrders $ \ctx -> do
  (code, issued@PrepaidCode {pcCodeHash}) <- issueCode ctx 7 2 id
  entered <- newEmptyMVar
  release <- newEmptyMVar
  holder <- async $ withCodeTurn (oeTurns $ cOrders ctx) pcCodeHash $ putMVar entered () >> takeMVar release
  takeMVar entered
  orders <- async $ concurrently (register ctx code aliceOrder) (register ctx code aliceOrder {oLabel = "dynamis", oSecret = secretOf 2})
  timeout 300000 (wait orders) >>= (`shouldSatisfy` isNothing)
  pcReservedBy <$> readCode ctx issued `shouldReturn` Nothing
  putMVar release ()
  wait holder
  (a, b) <- wait orders
  sort [fst a, fst b] `shouldBe` [200, 409]
  filter ((== 409) . fst) [a, b] `shouldBe` [refusedWith 409 "code_reserved"]
  [(_, winner)] <- pure $ filter ((== 200) . fst) [a, b]
  pcReservedBy <$> readCode ctx issued `shouldReturn` Just (RegistrationId $ textOf "registrationId" winner)
  length <$> registrationsOf ctx ownerA `shouldReturn` 1

-- | A writer outside this process, which takes no turn here, reserves or revokes the code between the check and the insert.
testCodeNotReservable :: IO ()
testCodeNotReservable = withOrders $ \ctx@Ctx {cStore} -> do
  (_, reservedLate) <- issueCode ctx 8 2 id
  placeCode cStore "outsider" ownerB (order "holderone" 1) reservedLate `shouldReturn` Right ()
  (_, revokedLate) <- issueCode ctx 8 2 id
  withTransaction cStore $ \db -> void $ revokePrepaidCode db (pcCodeHash revokedLate) orderTime
  forM_ [(reservedLate, CRReserved), (revokedLate, CRInvalid)] $ \(stale, refusal) -> do
    let new = codeReg "late" ownerA (fieldsOf aliceOrder) stale
    placedOrder <- Orders.placeOrder (cOrders ctx) orderTime ownerA (fieldsOf aliceOrder) (Orders.codeOrderInsert new stale)
    either Just (const Nothing) placedOrder `shouldBe` Just (Orders.ORCode refusal)
  length <$> registrationsOf ctx ownerA `shouldReturn` 0

-- | A response held before it is written, as for a client that reads it slowly, must not hold the name's turn.
testSlowReaderHoldsNoTurn :: IO ()
testSlowReaderHoldsNoTurn = withOrders $ \ctx@Ctx {cWeb, cOrders} -> do
  (codeA, _) <- issueCode ctx 7 2 id
  (codeB, _) <- issueCode ctx 7 2 id
  writing <- newEmptyMVar
  release <- newEmptyMVar
  let app = ordersApp cWeb cOrders
      slow req respond
        | isJust (lookup slowReader $ requestHeaders req) = app req $ \r -> putMVar writing () >> takeMVar release >> respond r
        | otherwise = app req respond
  mgr <- newManager defaultManagerSettings
  Warp.testWithApplication (pure slow) $ \port -> do
    let c = ctx {cClient = (mgr, "http://127.0.0.1:" <> show port)}
        slowPost path body = statusOf <$> webRequestBody (cClient c) "POST" path [(hContentType, "application/json"), (slowReader, "1")] (J.encode body)
        whileHeld first second answered = do
          held <- async first
          takeMVar writing
          timeout 2000000 second >>= (`shouldSatisfy` maybe False ((== answered) . fst))
          putMVar release ()
          wait held `shouldReturn` 200
        byB o = o {oOwner = ownerBText, oKey = keyB, oSecret = secretOf 2}
    whileHeld (signedBody (cRandom c) aliceOrder >>= slowPost "/api/invoice") (placeOrder c $ byB aliceOrder) 200
    let dynamis = aliceOrder {oLabel = "dynamis", oSecret = secretOf 3}
    whileHeld (signedCodeBody c codeA dynamis >>= slowPost "/api/name/register") (register c codeB (byB dynamis) {oSecret = secretOf 4}) 409
  where
    slowReader = "x-slow-reader"

testOrderAfterCancel :: IO ()
testOrderAfterCancel = withOrders $ \ctx -> do
  (invId@(InvoiceId invText), _) <- placed ctx aliceOrder
  (status, v) <- post ctx ("/api/invoice/" <> T.unpack invText <> "/cancel") ""
  status `shouldBe` 200
  ((`fieldOf` "status") =<< v) `shouldBe` Just "expired"
  ((`fieldOf` "version") . registrationOf =<< v) `shouldBe` Just (J.Number 2)
  old <- invoiceRegistration ctx invId
  orderLive old `shouldBe` False
  (newInvId, _) <- placed ctx aliceOrder {oSecret = secretOf 2, oTimestamp = seconds orderTime + 1}
  newInvId `shouldNotBe` invId
  orderLive <$> invoiceRegistration ctx newInvId `shouldReturn` True

testOverdueClosed :: IO ()
testOverdueClosed = withOrders $ \ctx -> do
  (oldInv, _) <- placed ctx aliceOrder {oMethod = "card"}
  -- a card invoice expires after the session's 60 minutes; this is past it, before any sweep
  advance ctx (61 * 60)
  now <- readIORef (cClock ctx)
  -- a refused order closes nothing
  placeOrder ctx aliceOrder {oSecret = secretOf 2, oTimestamp = seconds now} `shouldReturn` refusedWith 400 "bad_request"
  orderLive <$> invoiceRegistration ctx oldInv `shouldReturn` True
  (newInv, _) <- placed ctx aliceOrder {oMethod = "card", oSecret = secretOf 2, oTimestamp = seconds now, oDuration = durationAt now}
  Just oldRow <- getInvoice (cStore ctx) oldInv
  irStatus oldRow `shouldBe` ISExpired
  old <- invoiceRegistration ctx oldInv
  (nrPhase old, nrVersion old) `shouldBe` (OClosed ICExpired, 2)
  orderLive <$> invoiceRegistration ctx newInv `shouldReturn` True
  calls <- stubCalls (cStub ctx)
  [c | c@StubCancel {} <- calls] `shouldBe` [StubCancel (irProviderRef oldRow)]

testClosedNamesNoOther :: IO ()
testClosedNamesNoOther = withOrders $ \ctx -> do
  let invoiceText (InvoiceId t) = t
  (firstInv, _) <- placed ctx aliceOrder
  fst <$> post ctx ("/api/invoice/" <> T.unpack (invoiceText firstInv) <> "/cancel") "" `shouldReturn` 200
  now <- readIORef (cClock ctx)
  (secondInv, _) <- placed ctx aliceOrder {oSecret = secretOf 2, oTimestamp = seconds now, oDuration = durationAt now}
  (_, view) <- answerOf <$> webGet (cClient ctx) ("/api/invoice/" <> T.unpack (invoiceText firstInv))
  let closed = registrationOf <$> view
  (closed >>= (`fieldOf` "phase")) `shouldBe` Just (J.object ["type" J..= ("closed" :: Text), "closedBy" J..= ("cancelled" :: Text)])
  (closed >>= (`fieldOf` "replacedBy")) `shouldBe` Nothing
  orderLive <$> invoiceRegistration ctx secondInv `shouldReturn` True

testLatePaymentAfterNewOrder :: IO ()
testLatePaymentAfterNewOrder = withOrders $ \ctx -> do
  (oldInv, _) <- placed ctx aliceOrder
  advance ctx (46 * 60)
  now <- readIORef (cClock ctx)
  (newInv, _) <- placed ctx aliceOrder {oSecret = secretOf 2, oTimestamp = seconds now, oDuration = durationAt now}
  closed <- invoiceRegistration ctx oldInv
  nrPhase closed `shouldBe` OClosed ICExpired
  Just InvoiceRow {irProviderRef} <- getInvoice (cStore ctx) oldInv
  logs <- capturingStderr $ settleNow ctx oldInv settled `shouldReturn` ISPaid
  logs `shouldSatisfy` T.isInfixOf ("invoice " <> irProviderRef <> " received money after its order closed; it stays unpaid, and its money is credited to the order's balance")
  invoiceRegistration ctx oldInv `shouldReturn` closed
  new <- invoiceRegistration ctx newInv
  (nrPhase new, nrVersion new) `shouldBe` (OUnpaid newInv, 1)
  settleNow ctx newInv settled `shouldReturn` ISPaid
  (nrPhase <$> invoiceRegistration ctx newInv) `shouldReturn` OQueued

-- | Paid in full at minute 44 of 45 and confirming after; a second tab's order at minute 46 must not refund it.
testFundedOverdueKept :: IO ()
testFundedOverdueKept = withOrders $ \ctx -> do
  (inv, _) <- placed ctx aliceOrder
  advance ctx (44 * 60)
  settleNow ctx inv (SigFunded (rcv 10000 (Just "0.00156")) PaidInFull) `shouldReturn` ISOpen
  advance ctx (2 * 60)
  now <- readIORef (cClock ctx)
  placeOrder ctx aliceOrder {oSecret = secretOf 2, oTimestamp = seconds now, oDuration = durationAt now} `shouldReturn` refusedWith 409 "order_exists"
  r <- invoiceRegistration ctx inv
  nrPhase r `shouldBe` OUnpaid inv
  withTransaction (cStore ctx) (\db -> closeOverdue db r now) `shouldReturn` Nothing
  (irStatus <$>) <$> getInvoice (cStore ctx) inv `shouldReturn` Just ISOpen
  settleNow ctx inv settled `shouldReturn` ISPaid
  nrPhase <$> invoiceRegistration ctx inv `shouldReturn` OQueued

-- | The real BTCPay adapter against the fake: a payment into an expired invoice reads Expired with PaidLate,
-- into a cancelled one Invalid, and into one only we closed New and paid in part.
testLateBTCPayPayments :: IO ()
testLateBTCPayPayments = withFakeBTCPay $ \fake -> do
  btcpay <- btcpayProvider (fbConfig fake)
  withOrdersVia (const btcpay) $ \ctx@Ctx {cStore = st, cWeb} -> do
    poller <- newPollerEnv st (weWaiters cWeb) (Just $ oePhases $ cOrders ctx) (weHints cWeb) (weProviders cWeb) (weNameProviders cWeb) (poll $ weConfig cWeb)
    let refOf inv = maybe (error "no invoice") irProviderRef <$> getInvoice st inv
        readAt ref = queueReadHint (weHints cWeb) ref >> drainHints poller
        paidLate ref fields = capturingStderr $ setInvoiceState fake ref fields >> readAt ref
        alerted ref = T.isInfixOf ("invoice " <> ref <> " received money after its order closed")
        later = addUTCTime 3600 orderTime
    (expired, _) <- placed ctx aliceOrder
    expiredRef <- refOf expired
    setInvoiceState fake expiredRef ["status" .= ("Expired" :: Text)]
    readAt expiredRef
    (irStatus <$>) <$> getInvoice st expired `shouldReturn` Just ISExpired
    paidLate expiredRef ["additionalStatus" .= ("PaidLate" :: Text), "paymentMethodPaid" .= ("0.00050000" :: Text)] >>= (`shouldSatisfy` alerted expiredRef)
    capturingStderr (readAt expiredRef) >>= (`shouldNotSatisfy` alerted expiredRef)
    (cancelled, _) <- placed ctx aliceOrder {oLabel = "dynamis", oPrice = 20000, oSecret = secretOf 2}
    cancelledRef <- refOf cancelled
    cancelOpenInvoice st (weWaiters cWeb) (Just $ oePhases $ cOrders ctx) cancelled later `shouldReturn` True
    paidLate cancelledRef ["status" .= ("Invalid" :: Text), "paymentMethodPaid" .= ("0.00078000" :: Text)] >>= (`shouldSatisfy` alerted cancelledRef)
    (swept, _) <- placed ctx aliceOrder {oOwner = ownerBText, oKey = keyB, oSecret = secretOf 3}
    sweptRef <- refOf swept
    overdue <- overdueOf st swept
    expireOverdue st (weWaiters cWeb) (Just $ oePhases $ cOrders ctx) later later [overdue] `shouldReturn` [swept]
    paidLate sweptRef ["paymentMethodPaid" .= ("0.00025000" :: Text)] >>= (`shouldSatisfy` alerted sweptRef)
    forM_ [(expired, ICExpired), (cancelled, ICCancelled), (swept, ICExpired)] $ \(inv, how) -> do
      r <- invoiceRegistration ctx inv
      (nrPhase r, nrReveal r) `shouldBe` (OClosed how, Nothing)

-- | Paid in part while open, then expired by BTCPay with the same figures: one late payment line, none from a restarted poller.
testOneLateAlert :: IO ()
testOneLateAlert = withOrders $ \ctx@Ctx {cStore = st, cWeb} -> do
  (inv, _) <- placed ctx aliceOrder
  Just InvoiceRow {irProviderRef = ref} <- getInvoice st inv
  let paid = rcv 5000 (Just "0.00078")
      newPoller = newPollerEnv st (weWaiters cWeb) (Just $ oePhases $ cOrders ctx) (weHints cWeb) (weProviders cWeb) (weNameProviders cWeb) (poll $ weConfig cWeb)
      readWith poller = capturingStderr $ queueReadHint (weHints cWeb) ref >> drainHints poller
      refunds = length . T.breakOnAll ("invoice " <> ref <> " received money after")
  poller <- newPoller
  setSignals (cStub ctx) [(ref, SigFunded paid PaidInPart)]
  refunds <$> readWith poller `shouldReturn` 0
  setSignals (cStub ctx) [(ref, SigClosed paid PaidInPart)]
  logs <- readWith poller
  refunds logs `shouldBe` 1
  logs `shouldSatisfy` T.isInfixOf ("invoice " <> ref <> " received money after its order closed; it stays unpaid, and its money is credited to the order's balance once confirmed, else alerted")
  restarted <- newPoller
  refunds <$> readWith restarted `shouldReturn` 0
  nrPhase <$> invoiceRegistration ctx inv `shouldReturn` OClosed ICExpired

testCancelAnswers :: IO ()
testCancelAnswers = withOrders $ \ctx -> do
  let cancel = cancelAt ctx
  (funded, _) <- placed ctx aliceOrder
  settleNow ctx funded (SigFunded (rcv 5000 (Just "0.00078")) PaidInPart) `shouldReturn` ISOpen
  cancel funded `shouldReturn` refusedWith 409 "funded"
  (other, _) <- placed ctx aliceOrder {oLabel = "dynamis", oPrice = 20000, oSecret = secretOf 2}
  fst <$> cancel other `shouldReturn` 200
  cancel other `shouldReturn` refusedWith 409 "not_open"
  cancel (InvoiceId "no-such-invoice") `shouldReturn` refusedWith 404 "not_found"
  -- the provider settles the invoice, or reads a payment into it, while taking the cancel
  withOrdersCancelling settled $ \ctx' -> do
    (invId, _) <- placed ctx' aliceOrder
    (status, v) <- cancelAt ctx' invId
    (status, (`fieldOf` "status") =<< v, phaseOf . registrationOf =<< v) `shouldBe` (200, Just "paid", Just "queued")
  withOrdersCancelling (SigFunded (rcv 0 Nothing) PaidInFull) $ \ctx' -> do
    (invId, _) <- placed ctx' aliceOrder
    (status, v) <- cancelAt ctx' invId
    (status, (`fieldOf` "status") =<< v, (`fieldOf` "paidInFull") =<< v) `shouldBe` (200, Just "expired", Just (J.Bool True))
    r <- invoiceRegistration ctx' invId
    (orderLive r, nrVersion r) `shouldBe` (False, 2)
  where
    cancelAt c (InvoiceId t) = post c ("/api/invoice/" <> T.unpack t <> "/cancel") ""

-- | Cancel takes the invoice row and decides on the payment it then reads, as settlement does.
testCancelAlertsFunded :: IO ()
testCancelAlertsFunded = withOrdersCancelling (SigFunded paid PaidInPart) $ \ctx -> do
  (invId, _) <- placed ctx aliceOrder
  Just InvoiceRow {irProviderRef} <- getInvoice (cStore ctx) invId
  let alert = "invoice " <> irProviderRef <> " received money after"
  logs <- capturingStderr $ do
    (status, v) <- post ctx ("/api/invoice/" <> T.unpack (invoiceText invId) <> "/cancel") ""
    (status, (`fieldOf` "status") =<< v, (`fieldOf` "cryptoAmountPaid") =<< v) `shouldBe` (200, Just "expired", Just "0.00078")
  length (T.breakOnAll alert logs) `shouldBe` 1
  capturingStderr (settleNow ctx invId (SigClosed paid PaidInPart) `shouldReturn` ISExpired) >>= (`shouldNotSatisfy` T.isInfixOf alert)
  nrPhase <$> invoiceRegistration ctx invId `shouldReturn` OClosed ICCancelled
  where
    paid = rcv 5000 (Just "0.00078")
    invoiceText (InvoiceId t) = t

testNamesOff :: IO ()
testNamesOff = withOrders $ \ctx -> do
  (invId@(InvoiceId t), _) <- placed ctx aliceOrder
  Just InvoiceRow {irProviderRef} <- getInvoice (cStore ctx) invId
  mgr <- newManager defaultManagerSettings
  Warp.testWithApplication (pure $ webApp (cWeb ctx) {weOrders = Nothing}) $ \port -> do
    let off = ctx {cClient = (mgr, "http://127.0.0.1:" <> show port)}
    logs <- capturingStderr $ do
      answerOf <$> webGet (cClient off) ("/api/invoice/" <> T.unpack t) `shouldReturn` refusedWith 503 "provider_unavailable"
      post off ("/api/invoice/" <> T.unpack t <> "/cancel") "" `shouldReturn` refusedWith 503 "provider_unavailable"
    logs `shouldSatisfy` T.isInfixOf ("invoice " <> irProviderRef <> " is a name's, and this service sells no names")
    logs `shouldNotSatisfy` T.isInfixOf t
  calls <- stubCalls (cStub ctx)
  [c | c@StubCancel {} <- calls] `shouldBe` []
  (irStatus <$>) <$> getInvoice (cStore ctx) invId `shouldReturn` Just ISOpen

testInvoiceCodesOnly :: IO ()
testInvoiceCodesOnly = withOrders $ \open -> withSettings codesOnly open $ \ctx -> do
  placeOrder ctx aliceOrder `shouldReturn` refusedWith 403 "codes_only"
  postOrder ctx (KM.fromList [("kind", "name")]) `shouldReturn` refusedWith 400 "bad_request"
  stubCalls (cStub ctx) `shouldReturn` []
  registrationsOf ctx ownerA `shouldReturn` []
  -- nothing the refusals left meets the same order placed with codes_only off
  void $ placed open aliceOrder

saleIn :: NominalDiffTime -> NamesConfig -> NamesConfig
saleIn = saleAtOnce 2

saleAtOnce :: Int -> NominalDiffTime -> NamesConfig -> NamesConfig
saleAtOnce atOnce opensIn cfg = cfg {nSale = Just SaleConfig {scStart = addUTCTime opensIn orderTime, scPresaleHours = 24, scTestingToken = Just testerToken, scInvoicesAtOnce = atOnce}}

testerToken :: Text
testerToken = "tester-token-0123456789abcdef"

dynamisOrder :: Order
dynamisOrder = aliceOrder {oLabel = "dynamis", oPrice = 20000, oSealed = "sealed-dynamis-1"}

queueOnce :: Ctx -> IO [QueueStep]
queueOnce Ctx {cOrders, cWeb} = queuePass cOrders (weHttp cWeb) (weConfig cWeb) (weNameProviders cWeb) (fromJust $ nSale $ oeConfig cOrders)

waited :: Ctx -> Order -> IO RegistrationId
waited ctx o =
  placeOrder ctx o >>= \case
    (200, Just v) | [("registrationId", J.String rid)] <- KM.toList v -> pure $ RegistrationId rid
    other -> error $ "order not waiting: " <> show other

testerOrder :: Ctx -> Order -> [Pair] -> IO (Int, Maybe J.Object)
testerOrder ctx o testing = do
  orderAs <- namesAs ctx (oKey o) (addressOf $ oOwner o)
  command <- orderCommand ctx o
  orderAs (command <> testing)

invoiceOf :: Ctx -> RegistrationId -> IO InvoiceId
invoiceOf ctx rid =
  nrPhase <$> registrationById ctx rid >>= \case
    OUnpaid invId -> pure invId
    phase -> error $ "no invoice: " <> show phase

testBeforePresale :: IO ()
testBeforePresale = withOrders $ \ctx -> withSettings (saleIn $ 48 * 3600) ctx $ \ctx' -> do
  placeOrder ctx' aliceOrder `shouldReturn` refusedWith 403 "codes_only"
  testerOrder ctx' aliceOrder ["testingToken" .= ("unknown-token-0123456789abcdef" :: Text)] `shouldReturn` refusedWith 403 "codes_only"
  stubCalls (cStub ctx') `shouldReturn` []
  registrationsOf ctx' ownerA `shouldReturn` []
  (code, _) <- issueCode ctx' 8 2 id
  rid <- registered ctx' code aliceOrder
  nrPhase <$> registrationById ctx' rid `shouldReturn` OQueued

testPresaleWaits :: IO ()
testPresaleWaits = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx' -> do
  rid <- waited ctx' aliceOrder
  r <- registrationById ctx' rid
  (nrPhase r, nrPayment r, nrPrice r) `shouldBe` (OWaiting, OPAwaiting btc, alicePrice)
  placeOrder ctx' aliceOrder `shouldReturn` registrationAnswer rid
  queueOnce ctx' `shouldReturn` []
  nrPhase <$> registrationById ctx' rid `shouldReturn` OWaiting
  stubCalls (cStub ctx') `shouldReturn` []

testSaleOpens :: IO ()
testSaleOpens = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx' -> do
  [aliceRid, bobRid, dynamisRid] <- mapM (waited ctx') [aliceOrder, bobOrder 2, dynamisOrder]
  queueOnce ctx' `shouldReturn` []
  advance ctx' 3600
  queueOnce ctx' `shouldReturn` [QSDone INWritten, QSDone INWritten]
  nrPhase <$> registrationById ctx' dynamisRid `shouldReturn` OWaiting
  queueOnce ctx' `shouldReturn` [QSDone INWritten]
  void $ invoiceOf ctx' dynamisRid
  aliceInv <- invoiceOf ctx' aliceRid
  bobInv <- invoiceOf ctx' bobRid
  settleNow ctx' aliceInv settled `shouldReturn` ISPaid
  settleNow ctx' bobInv settled `shouldReturn` ISPaid
  nrPhase <$> registrationById ctx' aliceRid `shouldReturn` OQueued
  nrPhase <$> registrationById ctx' bobRid >>= \case
    OTaken _ -> pure ()
    phase -> expectationFailure $ "not taken: " <> show phase
  queueOnce ctx' `shouldReturn` []

testHeldAtTurn :: IO ()
testHeldAtTurn = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx' -> do
  [aliceRid, _, bobRid] <- mapM (waited ctx') [aliceOrder, dynamisOrder, bobOrder 2]
  advance ctx' 3600
  queueOnce ctx' `shouldReturn` [QSDone INWritten, QSDone INWritten]
  aliceInv <- invoiceOf ctx' aliceRid
  settleNow ctx' aliceInv settled `shouldReturn` ISPaid
  creates <- length . filter (\case StubCreate {} -> True; _ -> False) <$> stubCalls (cStub ctx')
  queueOnce ctx' `shouldReturn` [QSDone INClosed]
  nrPhase <$> registrationById ctx' bobRid `shouldReturn` OClosed ICCancelled
  length . filter (\case StubCreate {} -> True; _ -> False) <$> stubCalls (cStub ctx') `shouldReturn` creates

testHeldClosesWaiting :: IO ()
testHeldClosesWaiting = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx'@Ctx {cStore, cWeb, cOrders = OrdersEnv {oePhases}} -> do
  [aliceRid, dynamisRid] <- mapM (waited ctx') [aliceOrder, dynamisOrder]
  (code, _) <- issueCode ctx' 8 2 id
  bobRid <- registered ctx' code (bobOrder 2)
  cancelNameInvoices cStore (weWaiters cWeb) (Just oePhases) [] bobRid
  nrPhase <$> registrationById ctx' aliceRid `shouldReturn` OClosed ICCancelled
  nrReveal <$> registrationById ctx' aliceRid `shouldReturn` Nothing
  nrPhase <$> registrationById ctx' dynamisRid `shouldReturn` OWaiting

testUnavailableAtTurn :: IO ()
testUnavailableAtTurn = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx'@Ctx {cOrders = OrdersEnv {oeUnavailable}} -> do
  rid <- waited ctx' aliceOrder
  addUnavailable oeUnavailable "bakery" `shouldReturn` Right "bakery"
  advance ctx' 3600
  queueOnce ctx' `shouldReturn` [QSDone INClosed]
  nrPhase <$> registrationById ctx' rid `shouldReturn` OClosed ICUnavailable
  stubCalls (cStub ctx') `shouldReturn` []

testSaleOff :: IO ()
testSaleOff = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx'@Ctx {cStore} -> do
  rid <- waited ctx' aliceOrder
  withTransaction cStore getSaleOn `shouldReturn` True
  withTransaction cStore (`setSaleOn` False)
  advance ctx' 3600
  queueOnce ctx' `shouldReturn` []
  nrPhase <$> registrationById ctx' rid `shouldReturn` OWaiting
  withTransaction cStore getSaleOn `shouldReturn` False
  withTransaction cStore (`setSaleOn` True)
  queueOnce ctx' `shouldReturn` [QSDone INWritten]
  void $ invoiceOf ctx' rid

testSaleOffPays :: IO ()
testSaleOffPays = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx'@Ctx {cStore} -> do
  rid <- waited ctx' aliceOrder
  advance ctx' 3600
  queueOnce ctx' `shouldReturn` [QSDone INWritten]
  inv <- invoiceOf ctx' rid
  withTransaction cStore (`setSaleOn` False)
  settleNow ctx' inv settled `shouldReturn` ISPaid
  nrPhase <$> registrationById ctx' rid `shouldReturn` OQueued

testCodeOrderSaleOff :: IO ()
testCodeOrderSaleOff = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx'@Ctx {cStore} -> do
  withTransaction cStore (`setSaleOn` False)
  (code, _) <- issueCode ctx' 8 2 id
  rid <- registered ctx' code aliceOrder
  nrPhase <$> registrationById ctx' rid `shouldReturn` OQueued

testTesterBeforePresale :: IO ()
testTesterBeforePresale = withOrders $ \ctx -> withSettings (saleIn $ 48 * 3600) ctx $ \ctx' -> do
  (status, v) <- testerOrder ctx' dynamisOrder ["testingToken" .= testerToken]
  (status, isJust $ (`fieldOf` "invoiceId") =<< v) `shouldBe` (200, True)
  (_, w) <- testerOrder ctx' aliceOrder ["testingToken" .= testerToken, "testingOpensAt" .= (seconds orderTime + 600)]
  let rid = RegistrationId $ textOf "registrationId" w
  nrPhase <$> registrationById ctx' rid `shouldReturn` OWaiting
  queueOnce ctx' `shouldReturn` []
  advance ctx' 600
  queueOnce (configured withoutToken ctx') `shouldReturn` []
  queueOnce ctx' `shouldReturn` [QSDone INWritten]
  void $ invoiceOf ctx' rid
  where
    withoutToken cfg = cfg {nSale = (\sale -> sale {scTestingToken = Nothing}) <$> nSale cfg}

testTesterBehindWaiting :: IO ()
testTesterBehindWaiting = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx' -> do
  earlier <- waited ctx' dynamisOrder
  (_, w) <- testerOrder ctx' aliceOrder ["testingToken" .= testerToken]
  let tester = RegistrationId $ textOf "registrationId" w
  nrPhase <$> registrationById ctx' tester `shouldReturn` OWaiting
  queueOnce ctx' `shouldReturn` [QSDone INWritten]
  void $ invoiceOf ctx' tester
  nrPhase <$> registrationById ctx' earlier `shouldReturn` OWaiting

testWaitingUnserved :: IO ()
testWaitingUnserved = withOrdersVia (\p -> p {pProvider = PPCrypto}) $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx' -> do
  placeOrder ctx' aliceOrder {oMethod = "card"} `shouldReturn` refusedWith 503 "provider_unavailable"
  registrationsOf ctx' ownerA `shouldReturn` []

testKeptOrderPassed :: IO ()
testKeptOrderPassed = withOrdersVia refusingCard $ \ctx -> withSettings (saleAtOnce 1 3600) ctx $ \ctx' -> do
  [cardRid, bobRid] <- mapM (waited ctx') [aliceOrder {oMethod = "card"}, bobOrder 2]
  advance ctx' 3600
  queueOnce ctx' `shouldReturn` [QSDone INKept]
  readTVarIO (msAvailable $ oeMethods $ cOrders ctx') `shouldReturn` [btc, SPMCrypto CCXmr]
  queueOnce ctx' `shouldReturn` [QSDone INWritten]
  void $ invoiceOf ctx' bobRid
  queueOnce ctx' `shouldReturn` []
  nrPhase <$> registrationById ctx' cardRid `shouldReturn` OWaiting
  atomically $ writeTVar (msAvailable $ oeMethods $ cOrders ctx') [btc, SPMCrypto CCXmr, SPMCard CPStripe]
  advance ctx' 61
  queueOnce ctx' `shouldReturn` [QSDone INKept]
  where
    refusingCard p = case pProvider p of
      PPStripe -> p {pCreateInvoice = \_ _ -> pure $ Left $ ProviderError "refused"}
      _ -> p

testUnlistedOrderSkipped :: IO ()
testUnlistedOrderSkipped = withOrders $ \ctx -> withSettings (saleAtOnce 1 3600) ctx $ \ctx'@Ctx {cStub, cWeb, cOrders = OrdersEnv {oeMethods = Methods {msAvailable}}} -> do
  rid <- waited ctx' aliceOrder {oMethod = "xmr"}
  atomically $ writeTVar msAvailable [btc, SPMCard CPStripe]
  advance ctx' 3600
  let spend = takeToken (weHttp cWeb) (invoicesLimit btc) "" >>= maybe spend (\_ -> pure ())
  spend
  queueOnce ctx' `shouldReturn` []
  r <- registrationById ctx' rid
  invoiceWaiting (cOrders ctx') (weHttp cWeb) (weConfig cWeb) (weNameProviders cWeb) (SPMCrypto CCXmr) r `shouldReturn` INKept
  stubCalls cStub >>= \calls -> [method | StubCreate method _ <- calls] `shouldBe` []
  nrPhase <$> registrationById ctx' rid `shouldReturn` OWaiting

testUnlistedOrderWaits :: IO ()
testUnlistedOrderWaits = withOrders $ \ctx -> withSettings (saleAtOnce 1 3600) ctx $ \ctx'@Ctx {cOrders = OrdersEnv {oeMethods = Methods {msAvailable}}} -> do
  [xmrRid, dynamisRid, btcRid] <- mapM (waited ctx') [aliceOrder {oMethod = "xmr"}, dynamisOrder {oMethod = "xmr"}, bobOrder 2]
  atomically $ writeTVar msAvailable [btc, SPMCard CPStripe]
  advance ctx' 3600
  queueOnce ctx' `shouldReturn` [QSDone INWritten]
  void $ invoiceOf ctx' btcRid
  queueOnce ctx' `shouldReturn` []
  atomically $ writeTVar msAvailable [btc, SPMCrypto CCXmr, SPMCard CPStripe]
  queueOnce ctx' `shouldReturn` [QSDone INWritten]
  void $ invoiceOf ctx' xmrRid
  queueOnce ctx' `shouldReturn` [QSDone INWritten]
  void $ invoiceOf ctx' dynamisRid

testUnlistedOrdersLeaveWindow :: IO ()
testUnlistedOrdersLeaveWindow = withOrders $ \ctx -> withSettings (saleAtOnce 1 3600) ctx $ \ctx'@Ctx {cStore, cOrders = OrdersEnv {oeMethods = Methods {msAvailable}}} -> do
  withTransaction cStore $ \db -> forM_ [1 .. 14] $ waitingFiller db (SPMCrypto CCXmr)
  rid <- waited ctx' aliceOrder
  atomically $ writeTVar msAvailable [btc, SPMCard CPStripe]
  advance ctx' 3600
  queueOnce ctx' `shouldReturn` [QSDone INWritten]
  void $ invoiceOf ctx' rid
  nrPhase <$> registrationById ctx' (filler 14) `shouldReturn` OWaiting

testUnprovidedOrdersAlerted :: IO ()
testUnprovidedOrdersAlerted = withOrdersVia (\p -> p {pProvider = PPCrypto}) $ \ctx@Ctx {cStore, cOrders} -> do
  reports <- newTVarIO []
  withSettings (saleAtOnce 1 3600) ctx {cOrders = cOrders {oeReport = \r -> atomically $ modifyTVar' reports (r :)}} $ \ctx' -> do
    withTransaction cStore $ \db -> forM_ [1, 2] $ waitingFiller db (SPMCard CPStripe)
    advance ctx' 3600
    queueOnce ctx' `shouldReturn` []
    queueOnce ctx' `shouldReturn` []
    readTVarIO reports `shouldReturn` ["names queue: 2 waiting orders of card are passed over, as no provider is configured for it"]
    nrPhase <$> registrationById ctx' (filler 1) `shouldReturn` OWaiting

testCeilingQueues :: IO ()
testCeilingQueues = withOrders $ \ctx -> withSettings (saleIn (-60)) ctx $ \ctx'@Ctx {cWeb} -> do
  let spend = takeToken (weHttp cWeb) (invoicesLimit btc) "" >>= maybe spend (\_ -> pure ())
  spend
  rid <- waited ctx' aliceOrder
  nrPhase <$> registrationById ctx' rid `shouldReturn` OWaiting

testWaitingPerAddress :: IO ()
testWaitingPerAddress = waitingCapped waitingPerAddress "198.0.8.1"

testWaitingPerNetwork :: IO ()
testWaitingPerNetwork = waitingCapped waitingPerNetwork "198.0.8"

testWaitingStaleAddress :: IO ()
testWaitingStaleAddress = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx'@Ctx {cIps, cWeb, cOrders = OrdersEnv {oeSale = SaleState {ssWaiting}}} -> do
  let stale = [RegistrationId $ "stale-" <> tshow n | n <- [1 .. waitingPerAddress]]
      salted = saltedKey (weHttp cWeb)
  atomically $ writeTVar ssWaiting $ M.fromList [(salted "198.0.8.1", stale), (salted "198.0.8", [])]
  rid <- writeIORef cIps 7 >> waited ctx' aliceOrder
  nrPhase <$> registrationById ctx' rid `shouldReturn` OWaiting

filler :: Int -> RegistrationId
filler n = RegistrationId $ "filler-" <> tshow n

waitingFiller :: DB.Connection -> ServicePaymentMethod -> Int -> IO Bool
waitingFiller db method n = createWaitingRegistration db fillerReg method 10000 Nothing orderTime
  where
    fillerOrder = order ("fillername" <> tshow n) (fromIntegral n)
    fillerReg = NewRegistration {nrgId = filler n, nrgOwner = ownerB, nrgOrder = fillerOrder, nrgReveal = reveal, nrgYears = 2, nrgOrderHash = orderHash ownerB fillerOrder (OTInvoice method 10000), nrgListsAt = Nothing, nrgDeclaration = DeclarationVersion 1}

waitingCapped :: Int -> Text -> IO ()
waitingCapped cap counted = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx'@Ctx {cStore, cIps, cWeb, cOrders = OrdersEnv {oeSale = SaleState {ssWaiting}}} -> do
  let fillers = [1 .. cap - 1]
  aliceRid <- writeIORef cIps 7 >> waited ctx' aliceOrder
  let keys = [saltedKey (weHttp cWeb) counted]
  withTransaction cStore $ \db -> forM_ fillers $ waitingFiller db btc
  atomically $ modifyTVar' ssWaiting $ \m -> foldr (\key -> M.insert key (map filler fillers <> [aliceRid])) m keys
  writeIORef cIps 7
  fmap (fmap (KM.delete "retryAfter")) <$> placeOrder ctx' (bobOrder 2) `shouldReturn` refusedWith 429 "rate_limited"
  r <- registrationById ctx' (filler 1)
  withTransaction cStore (\db -> updateRegistration db r {nrPhase = OClosed ICCancelled, nrReveal = Nothing} orderTime) `shouldReturn` Written 2
  bobRid <- writeIORef cIps 7 >> waited ctx' (bobOrder 2)
  nrPhase <$> registrationById ctx' bobRid `shouldReturn` OWaiting

testTesterOrdersCap :: IO ()
testTesterOrdersCap = withOrders $ \ctx -> withSettings (saleIn $ 48 * 3600) ctx $ \ctx'@Ctx {cOrders = OrdersEnv {oeSale = SaleState {ssTesterOrders}}} -> do
  atomically $ writeTVar ssTesterOrders testerOrdersCap
  testerOrder ctx' aliceOrder ["testingToken" .= testerToken] `shouldReturn` refusedWith 403 "codes_only"
  atomically $ writeTVar ssTesterOrders (testerOrdersCap - 1)
  fst <$> testerOrder ctx' aliceOrder ["testingToken" .= testerToken] `shouldReturn` 200
  readTVarIO ssTesterOrders `shouldReturn` testerOrdersCap

testUnavailableClosesWaiting :: IO ()
testUnavailableClosesWaiting = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx'@Ctx {cStore, cOrders = OrdersEnv {oeTurns, oePhases}} -> do
  [aliceRid, dynamisRid] <- mapM (waited ctx') [aliceOrder, dynamisOrder]
  orders <- withTransaction cStore labelledOrders
  Orders.closeUnavailableWaiting cStore oeTurns oePhases "alice" orders `shouldReturn` 1
  nrPhase <$> registrationById ctx' aliceRid `shouldReturn` OClosed ICUnavailable
  nrPhase <$> registrationById ctx' dynamisRid `shouldReturn` OWaiting
  orderAs <- namesAs ctx' keyA ownerA
  (status, v) <- orderAs ["type" .= ("readRegistration" :: Text), "registrationId" .= aliceRid]
  (status, (`fieldOf` "phase") =<< v) `shouldBe` (200, Just $ J.object ["type" .= ("closed" :: Text), "closedBy" .= ("unavailable" :: Text)])

testQueueWithoutSale :: IO ()
testQueueWithoutSale = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx'@Ctx {cStore} -> do
  rid <- waited ctx' aliceOrder
  withTransaction cStore (`setSaleOn` False)
  let Ctx {cOrders, cWeb} = configured (\cfg -> cfg {nSale = Nothing}) ctx'
  queuePass cOrders (weHttp cWeb) (weConfig cWeb) (weNameProviders cWeb) openSale `shouldReturn` [QSDone INWritten]
  void $ invoiceOf ctx' rid

testRechooseMethod :: IO ()
testRechooseMethod = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx'@Ctx {cStore, cRandom} -> do
  [aliceRid, _] <- mapM (waited ctx') [aliceOrder, bobOrder 2]
  placeOrder ctx' aliceOrder {oMethod = "card"} `shouldReturn` registrationAnswer aliceRid
  r <- registrationById ctx' aliceRid
  (nrPhase r, nrPayment r, nrVersion r) `shouldBe` (OWaiting, OPAwaiting (SPMCard CPStripe), 2)
  withTransaction cStore (`waitingPlace` aliceRid) `shouldReturn` (1, 2)
  placeOrder ctx' aliceOrder {oMethod = "card"} `shouldReturn` registrationAnswer aliceRid
  placeOrder ctx' aliceOrder {oSealed = "sealed-alicebakery-2"} `shouldReturn` registrationAnswer aliceRid
  placeOrder ctx' aliceOrder {oMethod = "card", oSecret = secretOf 2} `shouldReturn` refusedWith 409 "order_exists"
  (nrPayment &&& nrSealed) <$> registrationById ctx' aliceRid `shouldReturn` (OPAwaiting (SPMCrypto CCBtc), "sealed-alicebakery-2")
  nrDeclaration <$> registrationById ctx' aliceRid `shouldReturn` Just (DeclarationVersion 1)
  sentAgain <- signedBody cRandom aliceOrder {oSealed = "sealed-alicebakery-3"}
  postOrder ctx' (KM.insert "declaration" (J.Number 2) sentAgain) `shouldReturn` registrationAnswer aliceRid
  nrDeclaration <$> registrationById ctx' aliceRid `shouldReturn` Just (DeclarationVersion 2)
  stubCalls (cStub ctx') `shouldReturn` []

testCancelWaiting :: IO ()
testCancelWaiting = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx' -> do
  rid@(RegistrationId ridText) <- waited ctx' aliceOrder
  session <- newSessionOf ctx'
  (pk, binding) <- bindingOf ctx' keyA ownerA [] 3600
  (pkB, bindingB) <- bindingOf ctx' keyB (addressOf ownerBText) [] 3600
  let cancel = ["type" .= ("cancelWaiting" :: Text), "registrationId" .= ridText]
  sendNames ctx' session pkB (namesRequest bindingB cancel) `shouldReturn` refusedWith 404 "not_found"
  sendNames ctx' session pk (namesRequest binding ["type" .= ("cancelWaiting" :: Text), "registrationId" .= ("unknown" :: Text)]) `shouldReturn` refusedWith 404 "not_found"
  sendNames ctx' session pk (namesRequest binding cancel) `shouldReturn` registrationAnswer rid
  nrPhase <$> registrationById ctx' rid `shouldReturn` OClosed ICCancelled
  (status, v) <- sendNames ctx' session pk (namesRequest binding cancel)
  (status, textOf "type" v) `shouldBe` (409, "registration_changed")

testConfigSale :: IO ()
testConfigSale = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx'@Ctx {cClient} -> do
  void $ queueOnce ctx'
  void $ waited ctx' aliceOrder
  r <- webGet cClient "/api/config"
  let saleOf body = case J.decode body of
        Just (J.Object o) | Just (J.Object n) <- KM.lookup "names" o -> KM.lookup "sale" n
        _ -> Nothing
  saleOf (responseBody r) `shouldBe` Just (J.object ["presaleAt" .= (seconds orderTime + 3600 - 86400), "opensAt" .= (seconds orderTime + 3600), "open" .= False, "waiting" .= (1 :: Int)])

testWaitingPlaces :: IO ()
testWaitingPlaces = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx'@Ctx {cStore, cOrders = OrdersEnv {oeContracts}} -> do
  [aliceRid, bobRid] <- mapM (waited ctx') [aliceOrder, bobOrder 2]
  r <- registrationById ctx' bobRid
  J.toJSON <$> phaseView cStore oeContracts orderTime r `shouldReturn` J.object ["type" .= ("waiting" :: Text), "place" .= (2 :: Int), "waiting" .= (2 :: Int)]
  aliceRow <- registrationById ctx' aliceRid
  withTransaction cStore (\db -> updateRegistration db aliceRow {nrPhase = OClosed ICCancelled, nrReveal = Nothing} orderTime) `shouldReturn` Written 2
  J.toJSON <$> phaseView cStore oeContracts orderTime aliceRow `shouldReturn` J.object ["type" .= ("waiting" :: Text), "place" .= (1 :: Int), "waiting" .= (2 :: Int)]

testSaleCommand :: IO ()
testSaleCommand = withOrders $ \ctx -> withSettings (saleIn 3600) ctx $ \ctx'@Ctx {cStore, cNode, cOrders = OrdersEnv {oeConfig}} -> do
  void $ waited ctx' aliceOrder
  let sale cmd = runSaleCmd (Just oeConfig) cStore cmd >>= either (fail . T.unpack) pure
  sale (SCSale False) >>= (`shouldSatisfy` ("Sale: closed." `T.isPrefixOf`))
  withTransaction cStore getSaleOn `shouldReturn` False
  sale SCStatus >>= (`shouldSatisfy` ("Codes only: off. Waiting orders: 1, unpaid orders: 0." `T.isSuffixOf`))
  sale (SCSale True) >>= (`shouldSatisfy` ("Sale: open." `T.isPrefixOf`))
  withTransaction cStore getSaleOn `shouldReturn` True
  runSaleCmd (Just $ testNamesConfig cNode) cStore SCStatus `shouldReturn` Left "The sale has no time: [names] sale_start is not set."

testBadgeCodesOnly :: IO ()
testBadgeCodesOnly = withOrders $ \open -> withSettings codesOnly open $ \ctx@Ctx {cStore} -> do
  seedCheckoutCatalog cStore
  (status, view) <- post ctx "/api/invoice" (createBody supporterPriceId Nothing "btc" (codeHashText sampleCode))
  (status, (`fieldOf` "badgeType") =<< view) `shouldBe` (200, Just "supporter")
  stubCalls (cStub ctx) >>= \case
    [StubCreate method OrderDraft {odReference}] -> (method, Just (J.String odReference)) `shouldBe` (btc, (`fieldOf` "invoiceId") =<< view)
    other -> expectationFailure ("provider calls: " <> show other)

testConfigMethods :: IO ()
testConfigMethods = withOrdersVia refusingCard $ \ctx@Ctx {cClient, cStub, cOrders = OrdersEnv {oeMethods}} -> do
  withSettings (\cfg -> cfg {nStripe = Just namesTestStripe}) ctx $ \Ctx {cClient = cardClient} -> webGet cardClient "/api/config" >>= responseFixture "config"
  withSettings codesOnly ctx $ \Ctx {cClient = codesClient} -> webGet codesClient "/api/config" >>= responseFixture "config-codes-only"
  let methodsShown = configMethods . responseBody <$> webGet cClient "/api/config"
  methodsShown `shouldReturn` Just ["btc", "xmr", "card"]
  placeOrder ctx aliceOrder {oMethod = "card"} `shouldReturn` refusedWith 503 "provider_unavailable"
  methodsShown `shouldReturn` Just ["btc", "xmr"]
  checkMethods (\_ -> pure ()) [stubProvider cStub, (stubProvider cStub) {pProvider = PPStripe, pMethodsNow = pure $ Right [SPMCard CPStripe]}] oeMethods
  methodsShown `shouldReturn` Just ["btc", "xmr", "card"]
  where
    refusingCard p = case pProvider p of
      PPStripe -> p {pCreateInvoice = \_ _ -> pure $ Left $ ProviderError "refused"}
      _ -> p
    configMethods body = case J.decode body of
      Just (J.Object o) | Just (J.Object n) <- KM.lookup "names" o, Just (J.Success ms) <- J.fromJSON <$> KM.lookup "methods" n -> Just (ms :: [Text])
      _ -> Nothing

testMethodChecks :: IO ()
testMethodChecks = withOrders $ \Ctx {cStub, cOrders = OrdersEnv {oeMethods = methods@Methods {msAvailable}}} -> do
  reports <- newTVarIO []
  let crypto answer = (stubProvider cStub) {pMethodsNow = answer}
      card answer = (stubProvider cStub) {pProvider = PPStripe, pMethodsNow = answer}
      checked providers = checkMethods (\r -> atomically $ modifyTVar' reports (r :)) providers methods >> readTVarIO msAvailable
      xmr = SPMCrypto CCXmr
      cardMethod = SPMCard CPStripe
      denied = pure $ Left $ ProviderDenied "read store payment methods failed: HTTP 403"
  readTVarIO msAvailable `shouldReturn` [btc, xmr, cardMethod]
  checked [crypto (pure $ Right [btc]), card (pure $ Left $ ProviderError "down")] `shouldReturn` [btc]
  checked [crypto (pure $ Left $ ProviderError "down"), card (pure $ Right [cardMethod])] `shouldReturn` [cardMethod]
  checked [crypto (pure $ Right [btc, xmr]), card (pure $ Right [cardMethod])] `shouldReturn` [btc, xmr, cardMethod]
  checked [crypto (pure $ Right [btc, xmr]), card (methodFailed methods cardMethod >> pure (Right [cardMethod]))] `shouldReturn` [btc, xmr]
  checked [crypto (pure $ Right [btc, xmr]), card (pure $ Right [cardMethod])] `shouldReturn` [btc, xmr, cardMethod]
  checked [crypto denied, card (pure $ Right [cardMethod])] `shouldReturn` [btc, xmr, cardMethod]
  checked [crypto denied, card (pure $ Right [cardMethod])] `shouldReturn` [btc, xmr, cardMethod]
  length <$> readTVarIO reports `shouldReturn` 1
  checked [crypto (pure $ Right [btc]), card (pure $ Right [cardMethod])] `shouldReturn` [btc, cardMethod]
  checked [crypto denied, card (pure $ Right [cardMethod])] `shouldReturn` [btc, xmr, cardMethod]
  readTVarIO reports >>= (`shouldSatisfy` \rs -> length rs == 2 && all ("payments: crypto refused the method check" `T.isPrefixOf`) rs)
  checked [] `shouldReturn` []

testOrdersUseTheirProductsProviders :: IO ()
testOrdersUseTheirProductsProviders = withOrders $ \ctx0@Ctx {cStore} -> do
  seedCheckoutCatalog cStore
  let refusing p = p {pCreateInvoice = \_ _ -> pure $ Left $ ProviderError "the other product's account"}
      badgeOrder ctx = fst <$> post ctx "/api/invoice" (createBody supporterPriceId Nothing "btc" (codeHashText sampleCode))
  withProviders (map refusing) id ctx0 $ \ctx -> do
    fst <$> placeOrder ctx aliceOrder `shouldReturn` 200
    badgeOrder ctx `shouldReturn` 503
  withProviders id (map refusing) ctx0 $ \ctx -> fst <$> placeOrder ctx (bobOrder 1) `shouldReturn` 503
  withProviders id (const []) ctx0 $ \ctx -> do
    fst <$> placeOrder ctx (bobOrder 2) `shouldReturn` 503
    badgeOrder ctx `shouldReturn` 200

-- | Another server of the context with its badge and name providers changed.
withProviders :: ([Provider] -> [Provider]) -> ([Provider] -> [Provider]) -> Ctx -> (Ctx -> IO a) -> IO a
withProviders badges names ctx@Ctx {cWeb} action = do
  let web = cWeb {weProviders = badges (weProviders cWeb), weNameProviders = names (weNameProviders cWeb)}
  mgr <- newManager defaultManagerSettings
  Warp.testWithApplication (pure (webApp web)) $ \port -> action ctx {cWeb = web, cClient = (mgr, "http://127.0.0.1:" <> show port)}

-- | The provider's cancel settles the invoice with the signal before it answers.
withOrdersCancelling :: PaymentSignal -> (Ctx -> IO a) -> IO a
withOrdersCancelling signal action = withOrders $ \ctx -> do
  let Ctx {cWeb} = ctx
      cancelling p = p {pCancelInvoice = \ref -> settleRef ctx ref >> pCancelInvoice p ref}
      web = cWeb {weProviders = map cancelling (weProviders cWeb), weNameProviders = map cancelling (weNameProviders cWeb)}
  mgr <- newManager defaultManagerSettings
  Warp.testWithApplication (pure (webApp web)) $ \port -> action ctx {cWeb = web, cClient = (mgr, "http://127.0.0.1:" <> show port)}
  where
    settleRef ctx ref =
      getInvoiceByProviderRef (cStore ctx) ref >>= mapM_ (\InvoiceRow {irInvoiceId} -> settleNow ctx irInvoiceId signal)

testSettlementQueues :: IO ()
testSettlementQueues = withOrders $ \ctx -> do
  (invId, _) <- placed ctx aliceOrder
  NameRegistrationOrder {nrId} <- invoiceRegistration ctx invId
  parked <- newEmptyMVar
  -- the version read is pinned, so only a publish can wake the waiter
  waiter <- async $ awaitChange (oePhases $ cOrders ctx) nrId (putMVar parked () >> pure 1) 1 10000000
  takeMVar parked
  settleNow ctx invId settled `shouldReturn` ISPaid
  timeout 2000000 (wait waiter) `shouldReturn` Just True
  r <- invoiceRegistration ctx invId
  (nrPhase r, nrVersion r) `shouldBe` (OQueued, 2)

bobOrder :: Int -> Order
bobOrder n = aliceOrder {oOwner = ownerBText, oKey = keyB, oSecret = secretOf n}

invoiceRef :: Ctx -> InvoiceId -> IO Text
invoiceRef Ctx {cStore} inv = maybe (error "no invoice") irProviderRef <$> getInvoice cStore inv

testPaymentHoldsName :: IO ()
testPaymentHoldsName = withOrders $ \ctx@Ctx {cStore = st, cWeb, cStub} -> do
  poller <- newPollerEnv st (weWaiters cWeb) (Just $ oePhases $ cOrders ctx) (weHints cWeb) (weProviders cWeb) (weNameProviders cWeb) (poll $ weConfig cWeb)
  (aliceInv, _) <- placed ctx aliceOrder
  (bobInv, _) <- placed ctx (bobOrder 2)
  aliceRef <- invoiceRef ctx aliceInv
  bobRef <- invoiceRef ctx bobInv
  atomicModifyIORef' cStub $ \s -> (s {ssInvoices = M.insert aliceRef settled (ssInvoices s)}, ())
  queueReadHint (weHints cWeb) aliceRef >> drainHints poller
  nrPhase <$> invoiceRegistration ctx aliceInv `shouldReturn` OQueued
  calls <- stubCalls cStub
  [r | StubCancel r <- calls] `shouldBe` [bobRef]
  nrPhase <$> invoiceRegistration ctx bobInv `shouldReturn` OClosed ICCancelled
  fmap irStatus <$> getInvoice st bobInv `shouldReturn` Just ISExpired
  placeOrder ctx (bobOrder 3) `shouldReturn` refusedWith 409 "name_taken"

testSettledWhileHeld :: IO ()
testSettledWhileHeld = withOrders $ \ctx@Ctx {cStore = st} -> do
  (aliceInv, _) <- placed ctx aliceOrder
  (bobInv, _) <- placed ctx (bobOrder 2)
  settleNow ctx aliceInv settled `shouldReturn` ISPaid
  settleNow ctx bobInv settled `shouldReturn` ISPaid
  nrPhase <$> invoiceRegistration ctx aliceInv `shouldReturn` OQueued
  NameRegistrationOrder {nrId, nrPhase} <- invoiceRegistration ctx bobInv
  nrPhase `shouldBe` OTaken orderTime
  fmap blAmount <$> withTransaction st (`getBalance` nrId) `shouldReturn` Just alicePrice

testFailedHoldsName :: IO ()
testFailedHoldsName = withOrders $ \ctx@Ctx {cStore = st} -> do
  (aliceInv, _) <- placed ctx aliceOrder
  (bobInv, _) <- placed ctx (bobOrder 2)
  settleNow ctx aliceInv settled `shouldReturn` ISPaid
  holder <- invoiceRegistration ctx aliceInv
  Written _ <- withTransaction st $ \db -> updateRegistration db holder {nrPhase = OFailed orderTime FRRegistryRefused} orderTime
  settleNow ctx bobInv settled `shouldReturn` ISPaid
  nrPhase <$> invoiceRegistration ctx bobInv `shouldReturn` OTaken orderTime
  placeOrder ctx (bobOrder 3) `shouldReturn` refusedWith 409 "name_taken"

testCodeOrderHoldsName :: IO ()
testCodeOrderHoldsName = withOrders $ \ctx@Ctx {cStub} -> do
  (code, _) <- issueCode ctx 8 2 id
  (aliceInv, _) <- placed ctx aliceOrder
  aliceRef <- invoiceRef ctx aliceInv
  fst <$> register ctx code (bobOrder 3) `shouldReturn` 200
  calls <- stubCalls cStub
  [r | StubCancel r <- calls] `shouldBe` [aliceRef]
  nrPhase <$> invoiceRegistration ctx aliceInv `shouldReturn` OClosed ICCancelled

-- | Postgres serializes the payment with a concurrent overdue close only on this row; SQLite shows that it is written.
testSettlementLocksInvoice :: IO ()
testSettlementLocksInvoice = withOrders $ \ctx -> do
  (inv@(InvoiceId t), _) <- placed ctx aliceOrder
  advance ctx 60
  settleNow ctx inv (SigFunded (rcv 10000 (Just "0.00156")) PaidInFull) `shouldReturn` ISOpen
  now <- readIORef (cClock ctx)
  withConnection (cStore ctx) (\db -> DB.query db "SELECT updated_at, status FROM sx_badge_service_invoices WHERE invoice_id = ?" [t])
    `shouldReturn` [(now, "open" :: Text)]

testSweepSkipsBadRow :: IO ()
testSweepSkipsBadRow = withOrders $ \ctx@Ctx {cStore = st} -> do
  (bad, _) <- placed ctx aliceOrder
  (good, _) <- placed ctx aliceOrder {oLabel = "dynamis", oPrice = 20000, oSecret = secretOf 2}
  NameRegistrationOrder {nrId = RegistrationId badId} <- invoiceRegistration ctx bad
  withConnection st $ \db -> DB.execute db "UPDATE sx_badge_service_name_registrations SET phase = 'lost' WHERE registration_id = ? AND phase = ?" (badId, "unpaid" :: Text)
  let later = addUTCTime 3600 orderTime
  overdue@[OverdueInvoice {oiProviderRef = badRef}, _] <- mapM (overdueOf st) [bad, good]
  logs <- capturingStderr $ expireOverdue st (weWaiters $ cWeb ctx) (Just $ oePhases $ cOrders ctx) later later overdue `shouldReturn` [good]
  logs `shouldSatisfy` T.isInfixOf ("expiring invoice " <> badRef <> " failed")
  logs `shouldNotSatisfy` T.isInfixOf (invoiceText bad)
  (irStatus <$>) <$> getInvoice st bad `shouldReturn` Just ISOpen
  r <- invoiceRegistration ctx good
  (orderLive r, nrVersion r) `shouldBe` (False, 2)
  where
    invoiceText (InvoiceId t) = t

-- | The poller reads by the wall clock, so the orders are placed two hours ago by it.
testPassSweepsAroundFailures :: IO ()
testPassSweepsAroundFailures = do
  unreadable <- newIORef ""
  let failing p = p {pReadInvoice = \r -> readIORef unreadable >>= \u -> if r == u then pure (Left $ ProviderError "down") else pReadInvoice p r}
  withOrdersVia failing $ \ctx@Ctx {cStore = st, cWeb} -> do
    placedAt <- addUTCTime (-7200) <$> getCurrentTime
    writeIORef (cClock ctx) placedAt
    let at' o = o {oTimestamp = seconds placedAt, oDuration = durationAt placedAt}
        refOf inv = maybe (error "no invoice") irProviderRef <$> getInvoice st inv
    (poisoned, _) <- placed ctx $ at' aliceOrder
    (unread, _) <- placed ctx $ at' aliceOrder {oLabel = "dynamis", oPrice = 20000, oSecret = secretOf 2}
    (good, _) <- placed ctx $ at' aliceOrder {oOwner = ownerBText, oKey = keyB, oSecret = secretOf 3}
    NameRegistrationOrder {nrId = RegistrationId poisonedId} <- invoiceRegistration ctx poisoned
    withConnection st $ \db -> DB.execute db "UPDATE sx_badge_service_name_registrations SET phase = 'lost' WHERE registration_id = ? AND phase = ?" (poisonedId, "unpaid" :: Text)
    poisonedRef <- refOf poisoned
    refOf unread >>= writeIORef unreadable
    setSignals (cStub ctx) [(poisonedRef, SigClosed (rcv 0 Nothing) PaidInPart)]
    poller <- newPollerEnv st (weWaiters cWeb) (Just $ oePhases $ cOrders ctx) (weHints cWeb) (weProviders cWeb) (weNameProviders cWeb) (poll $ weConfig cWeb)
    void $ capturingStderr $ runOnePass poller
    mapM (fmap (irStatus <$>) . getInvoice st) [poisoned, unread, good] `shouldReturn` map Just [ISOpen, ISOpen, ISExpired]

testCleanup :: IO ()
testCleanup = withOrders $ \ctx -> testCleanupIn ctx

testCleanupIn :: Ctx -> IO ()
testCleanupIn ctx@Ctx {cStore = st} = do
  let expired = t0
      due = addUTCTime (unpaidRetention + 1) expired
      place rid n = placePaid st rid ownerA (order (T.pack ("alicebakery" <> show n)) n) expired `shouldReturn` Right ()
  mapM_ (uncurry place) [("gone", 1), ("funded", 2), ("late", 3), ("unread", 4)]
  placePaid st "recent" ownerA (order "alicebakery5" 5) (addUTCTime 3600 due) `shouldReturn` Right ()
  settleOrder st (weWaiters $ cWeb ctx) Nothing (InvoiceId "inv-funded") (SigFunded (rcv 100 (Just "0.00001")) PaidInPart) t0 `shouldReturn` ISOpen
  setSignals (cStub ctx) [(ref "late", SigClosed (rcv 5000 (Just "0.00078")) PaidInPart)]
  failing <- newIORef False
  let reading p = p {pReadInvoice = \r -> readIORef failing >>= \f -> if f && r == ref "unread" then pure (Left $ ProviderError "down") else pReadInvoice p r}
      providers = map reading (weNameProviders $ cWeb ctx)
  writeIORef failing True
  poller <- newPollerEnv st (weWaiters $ cWeb ctx) Nothing (weHints $ cWeb ctx) [] providers (poll $ weConfig $ cWeb ctx)
  logs <- capturingStderr $ cleanupUnpaid poller due
  let present rid = isJust <$> withTransaction st (`getRegistration` RegistrationId rid)
  mapM present ["gone", "funded", "late", "unread", "recent"] `shouldReturn` [False, True, True, True, True]
  isNothing <$> getInvoice st (InvoiceId "inv-gone") `shouldReturn` True
  Just InvoiceRow {irPayment = latePayment} <- getInvoice st (InvoiceId "inv-late")
  (ipCryptoPaid <$> latePayment) `shouldBe` Just (Just "0.00078")
  logs `shouldSatisfy` T.isInfixOf ("the unpaid order of invoice " <> ref "late" <> " is kept with its balance, because the invoice received a payment")
  logs `shouldSatisfy` T.isInfixOf ("the unpaid order of invoice " <> ref "unread" <> " is kept until the next run")
  reads' <- stubReads
  sort reads' `shouldBe` [ref "gone", ref "late"]
  writeIORef failing False
  cleanupUnpaid poller (addUTCTime cleanupInterval due)
  mapM present ["unread", "recent"] `shouldReturn` [False, True]
  drop (length reads') <$> stubReads `shouldReturn` [ref "unread"]
  where
    stubReads = (\calls -> [r | StubRead r <- calls]) <$> stubCalls (cStub ctx)
    ref rid = "ref-inv-" <> rid

testCleanupCapped :: IO ()
testCleanupCapped = withOrders $ \ctx@Ctx {cStore = st} -> do
  let extra = 3
      count = cleanupReadsPerPass + extra
      due = addUTCTime (unpaidRetention + 1) t0
      reads' = (\calls -> length [() | StubRead _ <- calls]) <$> stubCalls (cStub ctx)
  forM_ [1 .. count] $ \n -> placePaid st ("old" <> tshow n) ownerA (order ("oldname" <> tshow n) (fromIntegral n)) t0 `shouldReturn` Right ()
  poller <- newPollerEnv st (weWaiters $ cWeb ctx) Nothing (weHints $ cWeb ctx) (weProviders $ cWeb ctx) (weNameProviders $ cWeb ctx) (poll $ weConfig $ cWeb ctx)
  cleanupUnpaid poller due
  reads' `shouldReturn` cleanupReadsPerPass
  cleanupUnpaid poller (addUTCTime 1 due)
  reads' `shouldReturn` count
  length <$> registrationsOf ctx ownerA `shouldReturn` 0

testCleanupReadFails :: IO ()
testCleanupReadFails = withOrders $ \ctx@Ctx {cStore = st} -> do
  let due = addUTCTime (unpaidRetention + 1) t0
  placePaid st "old" ownerA (order "alicebakery" 1) t0 `shouldReturn` Right ()
  poller <- newPollerEnv st (weWaiters $ cWeb ctx) Nothing (weHints $ cWeb ctx) (weProviders $ cWeb ctx) (weNameProviders $ cWeb ctx) (poll $ weConfig $ cWeb ctx)
  -- the candidates query reads the payments table, so without it the read fails
  renameTable st "sx_badge_service_payments" "sx_badge_service_payments_away"
  logs <- capturingStderr $ void (E.try (cleanupUnpaid poller due) :: IO (Either E.SomeException ()))
  renameTable st "sx_badge_service_payments_away" "sx_badge_service_payments"
  let present = isJust <$> withTransaction st (`getRegistration` RegistrationId "old")
  present `shouldReturn` True
  cleanupUnpaid poller (addUTCTime 1 due)
  present `shouldReturn` False
  logs `shouldSatisfy` T.isInfixOf "names cleanup: the unpaid orders read failed; the next pass will run"

testProviderRefs :: IO ()
testProviderRefs = withServiceStore $ \st -> do
  Right () <- placePaid st "r1" ownerA (order "alicebakery" 1) (addUTCTime 3600 t0)
  seedBadgePrice st "price1"
  createInvoiceRows st sampleInvoice {niInvoiceId = InvoiceId "badge-1", niProviderRef = "ref-badge-1"} `shouldReturn` Right ()
  let found ref = fmap (\InvoiceRow {irInvoiceId, irProduct} -> (irInvoiceId, irProduct)) <$> getInvoiceByProviderRef st ref
  found "ref-inv-r1" `shouldReturn` Just (InvoiceId "inv-r1", IPName (RegistrationId "r1"))
  found "ref-badge-1" `shouldReturn` Just (InvoiceId "badge-1", IPBadge (niBadgeType sampleInvoice) (niMonths sampleInvoice))
  found "ref-none" `shouldReturn` Nothing
  createInvoiceRows st sampleInvoice {niInvoiceId = InvoiceId "badge-2", niCodeHash = digestFixture 2, niProviderRef = "ref-inv-r1"} `shouldReturn` Left CERefConflict

testPollerQueries :: IO ()
testPollerQueries = withServiceStore $ \st -> do
  Right () <- placePaid st "r1" ownerA (order "alicebakery" 1) (addUTCTime 3600 t0)
  unpaidRefs st (addUTCTime (-60) t0) `shouldReturn` ([], [((IKName, PPCrypto), "ref-inv-r1")])
  map oiProviderRef <$> overdueInvoices st (addUTCTime 7200 t0) `shouldReturn` ["ref-inv-r1"]
  overdueInvoices st t0 `shouldReturn` []

testFundedAgreement :: IO ()
testFundedAgreement = withServiceStore $ \st -> do
  waiters <- newWaiters
  let now = addUTCTime 3600 t0
      shapes =
        [ ("amount", Just (SigFunded (rcv 100 Nothing) PaidInPart), True),
          ("crypto", Just (SigFunded (rcv 0 (Just "0.00001")) PaidInPart), True),
          ("verdict", Just (SigFunded (rcv 0 Nothing) PaidInFull), True),
          ("nothing", Nothing, False)
        ]
  forM_ (zip [1 ..] shapes) $ \(n, (rid, signal, _)) -> do
    placePaid st rid ownerA (order ("fundname" <> rid) n) t0 `shouldReturn` Right ()
    forM_ signal $ \sig -> void $ settleOrder st waiters Nothing (InvoiceId $ "inv-" <> rid) sig t0
  listed <- map oiInvoiceId <$> overdueInvoices st now
  forM_ (zip [1 ..] shapes) $ \(n, (rid, _, funded)) -> do
    let o = order ("fundname" <> rid) n
    (InvoiceId ("inv-" <> rid) `elem` listed) `shouldBe` not funded
    [LiveOrder {loRegistration, loOverdue}] <- withTransaction st $ \db -> getLiveOrders db (ofCommitment o) ownerA (ofLabelHash o) now
    (rid, loOverdue) `shouldBe` (rid, not funded)
    closed <- withTransaction st $ \db -> closeOverdue db loRegistration now
    (rid, closed) `shouldBe` (rid, if funded then Nothing else Just (nrVersion loRegistration + 1))

testViewFields :: IO ()
testViewFields = withServiceStore $ \st -> withFakeEthNode $ \node -> do
  Right () <- placePaid st "r1" ownerA (order "alicebakery" 1) (addUTCTime 3600 t0)
  r <- withTransaction st $ \db -> fromJust <$> getRegistration db (RegistrationId "r1")
  let viewWith late phase = toRegistrationView (testNamesConfig node) r Nothing late phase
  viewWith Nothing PVUnpaid
    `shouldBe` RegistrationView
      { vwId = "r1",
        vwVersion = 1,
        vwPhase = PVUnpaid,
        vwLabelHash = Hex32 $ (\(LabelHash h) -> h) alice,
        vwLabel = Nothing,
        vwOwner = ownerA,
        vwCommitment = hashFixture 1,
        vwSealed = "sealed-alicebakery-1",
        vwYears = 2,
        vwDuration = 69292800,
        vwPrice = 20000,
        vwPayment = PWInvoice "btc" (Just $ InvoiceId "inv-r1"),
        vwDisputeDays = minDisputeDays,
        vwBalance = Nothing,
        vwLatePayment = Nothing,
        vwCommitTx = Nothing,
        vwRegisterTx = Nothing,
        vwCommunity = Nothing,
        vwTerms = agreed plainTerms,
        vwDeclaration = Just $ DeclarationVersion 1
      }
  vwLabel (toRegistrationView (testNamesConfig node) r {nrSettledAt = Just t0} Nothing Nothing PVTaken) `shouldBe` Just "alicebakery"
  let declarationOf view = case J.toJSON view of
        J.Object o -> KM.lookup "declaration" o
        _ -> Nothing
  declarationOf (viewWith Nothing PVUnpaid) `shouldBe` Just (J.Number 1)
  declarationOf (toRegistrationView (testNamesConfig node) r {nrDeclaration = Nothing} Nothing Nothing PVUnpaid) `shouldBe` Just J.Null
  map (\w -> J.toJSON (vwLatePayment $ viewWith (Just w) PVUnpaid)) [LWConfirming, LWCrediting, LWSupport] `shouldBe` ["confirming", "crediting", "support"]
  let acceptance c h = AcceptanceAsked {community = c, policy = fakeNamePolicy, termsHash = Hex32 h, nonce = 2}
      committed = PVCommitted (RoundedSystemTime 1) (RoundedSystemTime 2)
      awaiting a = committed $ SAwaiting $ TSRead 4 a
      phaseJSON :: Bool -> ByteString -> J.Value
      phaseJSON community h =
        J.object
          [ "type" .= ("committed" :: Text),
            "revealAfter" .= (1 :: Int),
            "revealBefore" .= (2 :: Int),
            "signature" .= J.object ["type" .= ("awaiting" :: Text), "toSign" .= J.object ["type" .= ("read" :: Text), "intentNonce" .= (4 :: Int), "acceptance" .= J.object ["community" .= community, "policy" .= safeDecodeUtf8 (strEncode fakeNamePolicy), "termsHash" .= hex h, "nonce" .= (2 :: Int)]]]
          ]
  J.toJSON (awaiting $ acceptance False fakeGeneralTerms) `shouldBe` phaseJSON False fakeGeneralTerms
  J.toJSON (awaiting $ acceptance True fakeCommunityTerms) `shouldBe` phaseJSON True fakeCommunityTerms
  map J.toJSON [committed (SAwaiting TSUnread), committed SSigned, committed SLapsed, PVClosed ICCancelled, PVRegistered (RoundedSystemTime 3) Nothing, PVRegistered (RoundedSystemTime 3) (Just $ RoundedSystemTime 4), PVFailed FRRegistryRefused Nothing, PVFailed FRUnread (Just t0), PVEnded]
    `shouldBe` [ J.object ["type" .= ("committed" :: Text), "revealAfter" .= (1 :: Int), "revealBefore" .= (2 :: Int), "signature" .= J.object ["type" .= ("awaiting" :: Text), "toSign" .= J.object ["type" .= ("unread" :: Text)]]],
                 J.object ["type" .= ("committed" :: Text), "revealAfter" .= (1 :: Int), "revealBefore" .= (2 :: Int), "signature" .= J.object ["type" .= ("signed" :: Text)]],
                 J.object ["type" .= ("committed" :: Text), "revealAfter" .= (1 :: Int), "revealBefore" .= (2 :: Int), "signature" .= J.object ["type" .= ("lapsed" :: Text)]],
                 J.object ["type" .= ("closed" :: Text), "closedBy" .= ("cancelled" :: Text)],
                 J.object ["type" .= ("registered" :: Text), "expiresAt" .= (3 :: Int)],
                 J.object ["type" .= ("registered" :: Text), "expiresAt" .= (3 :: Int), "disputeUntil" .= (4 :: Int)],
                 J.object ["type" .= ("failed" :: Text), "reason" .= ("registryRefused" :: Text)],
                 J.object ["type" .= ("failed" :: Text), "reason" .= ("unread" :: Text), "heldUntil" .= t0],
                 J.object ["type" .= ("ended" :: Text)]
               ]
  map J.toJSON [FRSignatureRefused, FRMonthEnded, FRUnread] `shouldBe` ["signatureRefused", "monthEnded", "unread"]
  map J.toJSON [ICExpired, ICCancelled, ICReversed, ICUnavailable] `shouldBe` ["expired", "cancelled", "reversed", "unavailable"]
  map J.toJSON [PUnpaid, PClosed, PRegistered, PEnded] `shouldBe` ["unpaid", "closed", "registered", "ended"]
  forM_
    [ ("unpaid", PVUnpaid),
      ("screening", PVScreening),
      ("committed-awaiting", awaiting $ acceptance False fakeGeneralTerms),
      ("committed-awaiting-community", awaiting $ acceptance True fakeCommunityTerms),
      ("committed-unread", committed $ SAwaiting TSUnread),
      ("committed-signed", committed SSigned),
      ("committed-lapsed", committed SLapsed),
      ("closed-cancelled", PVClosed ICCancelled),
      ("failed", PVFailed FRRegistryRefused Nothing),
      ("failed-held", PVFailed FRUnread (Just t0))
    ]
    $ \(name, phase) -> storeFixture ("registration-" <> name) 200 (Just $ J.toJSON $ viewWith Nothing phase) Nothing

testViewStates :: IO ()
testViewStates = withServiceStore $ \st -> withFakeEthNode $ \node -> do
  g <- C.newRandom
  ct <- newContracts st TLDSimplex minPriceCentsPerYear =<< fakeChainClient g node
  Right () <- placePaid st "r1" ownerA o (addUTCTime 3600 t0)
  let written change = do
        Written _ <- withTransaction st $ \db -> getRegistration db rid >>= \r -> updateRegistration db (change $ fromJust r) t0
        withTransaction st $ \db -> fromJust <$> getRegistration db rid
      viewOf r = J.toJSON <$> registrationView st (testNamesConfig node) ct t0 r
  failed <-
    written $ \r ->
      r
        { nrPhase = OFailed t0 FRSignatureRefused,
          nrReveal = Just reveal,
          nrHistory = TxHistory {thCommitTx = Just $ TxHash $ hashFixture 8, thRegisterTx = Just $ TxHash $ hashFixture 9}
        }
  viewOf failed `shouldReturn` view [("version", J.Number 2), ("phase", J.object ["type" .= ("failed" :: Text), "reason" .= ("signatureRefused" :: Text)]), ("registerTx", txText 9), ("balance", J.Null), ("label", J.Null)]
  paidFailed <- withTransaction st $ \db -> setSettledAt db rid t0 >> fromJust <$> getRegistration db rid
  viewOf paidFailed `shouldReturn` view [("version", J.Number 2), ("phase", J.object ["type" .= ("failed" :: Text), "reason" .= ("signatureRefused" :: Text), "heldUntil" .= addMonths 1 t0]), ("registerTx", txText 9), ("balance", J.Null)]
  requeued <- written $ \r -> r {nrPhase = OQueued, nrHistory = (nrHistory r) {thRegisterTx = Nothing}}
  viewOf requeued `shouldReturn` view [("version", J.Number 3), ("phase", J.object ["type" .= ("queued" :: Text)]), ("registerTx", J.Null), ("balance", J.Null)]
  taken <- written $ \r -> r {nrPhase = OTaken t0}
  withTransaction st $ \db -> creditBalance db rid 20000 t0
  viewOf taken `shouldReturn` view [("version", J.Number 4), ("phase", J.object ["type" .= ("taken" :: Text)]), ("registerTx", J.Null), ("balance", J.object ["amount" .= (20000 :: Int), "refunded" .= (0 :: Int)])]
  where
    o = order "alicebakery" 1
    rid = RegistrationId "r1"
    txText n = J.String $ hex $ digestFixture n
    view changed =
      J.Object $
        KM.fromList changed
          <> KM.fromList
            [ ("id", "r1"),
              ("labelHash", J.String $ hex $ (\(LabelHash h) -> h) $ ofLabelHash o),
              ("label", "alicebakery"),
              ("owner", J.String ownerAText),
              ("commitment", J.String $ hex $ unHex32 $ ofCommitment o),
              ("sealed", "sealed-alicebakery-1"),
              ("years", J.Number 2),
              ("duration", J.Number 69292800),
              ("price", J.Number 20000),
              ("payment", J.object ["type" .= ("invoice" :: Text), "method" .= ("btc" :: Text), "invoiceId" .= ("inv-r1" :: Text)]),
              ("disputeDays", J.Number 14),
              ("latePayment", J.Null),
              ("commitTx", txText 8),
              ("community", J.Null),
              ("terms", J.toJSON $ agreed plainTerms),
              ("declaration", J.Number 1)
            ]

testViewTerms :: IO ()
testViewTerms = withServiceStore $ \st -> withFakeEthNode $ \node -> do
  Right () <- placePaid st "r1" ownerA (order "alicebakery" 1) {ofAgreedTerms = agreed communityTerms} (addUTCTime 3600 t0)
  r <- withTransaction st $ \db -> fromJust <$> getRegistration db (RegistrationId "r1")
  vwTerms (toRegistrationView (testNamesConfig node) r Nothing Nothing PVUnpaid) `shouldBe` agreed communityTerms

testViewReads :: IO ()
testViewReads = withServiceStore $ \st -> withFakeEthNode $ \node -> do
  g <- C.newRandom
  ct <- newContracts st TLDSimplex minPriceCentsPerYear =<< fakeChainClient g node
  answerCall node fakeSponsor noncesCall $ Returns $ uint256 (4 :: Int)
  Right () <- placePaid st "paid" ownerA (order "alicebakery" 1) (addUTCTime 3600 t0)
  let inPhase phase = do
        r <- withTransaction st $ \db -> fromJust <$> getRegistration db (RegistrationId "paid")
        Written _ <- withTransaction st $ \db -> updateRegistration db r {nrPhase = phase, nrReveal = Nothing} t0
        withTransaction st $ \db -> fromJust <$> getRegistration db (RegistrationId "paid")
  committed <- inPhase $ OCommitted commitFixture
  answerCall node fakeNamePolicy noncesCall $ Returns $ uint256 (2 :: Int)
  let awaiting = PVCommitted (cmRevealAfter commitFixture) (cmRevealBefore commitFixture) . SAwaiting
  phaseView st ct t0 committed `shouldReturn` awaiting (TSRead 4 AcceptanceAsked {community = False, policy = fakeNamePolicy, termsHash = Hex32 fakeGeneralTerms, nonce = 2})
  -- the policy lists the name: the page signs the community terms' acceptance with the policy's nonce
  listCommunityName node $ labelHash "alicebakery"
  readToSignOf ct committed `shouldReturn` TSRead 4 AcceptanceAsked {community = True, policy = fakeNamePolicy, termsHash = Hex32 fakeCommunityTerms, nonce = 2}
  -- before the policy has terms of the name's kind there are none to sign, so the page waits
  setCommunityTerms node ""
  readToSignOf ct committed `shouldReturn` TSUnread
  setCommunityTerms node fakeCommunityTermsText
  taken <- inPhase $ OTaken t0
  setFault node "eth_call" HttpFailure
  phaseView st ct t0 committed {nrReveal = Just reveal} `shouldReturn` PVCommitted (cmRevealAfter commitFixture) (cmRevealBefore commitFixture) SSigned
  phaseView st ct (addUTCTime 1 $ roundedToUTCTime $ cmRevealBefore commitFixture) committed `shouldReturn` PVCommitted (cmRevealAfter commitFixture) (cmRevealBefore commitFixture) SLapsed
  phaseView st ct t0 taken `shouldReturn` PVTaken
  phaseView st ct t0 committed `shouldReturn` awaiting TSUnread

readToSignOf :: Contracts -> NameRegistrationOrder -> IO ToSign
readToSignOf ct NameRegistrationOrder {nrOwner, nrLabelHash} = readToSign ct "the view" nrOwner nrLabelHash

testViewReadsBounded :: IO ()
testViewReadsBounded = withServiceStore $ \st -> withFakeEthNode $ \node -> do
  g <- C.newRandom
  ct <- (\c -> c {ctDeadline = viewDeadline}) <$> (newContracts st TLDSimplex minPriceCentsPerYear =<< fakeChainClient g node)
  answerCall node fakeSponsor noncesCall $ Returns $ uint256 (4 :: Int)
  answerCall node fakeNamePolicy noncesCall $ Returns $ uint256 (2 :: Int)
  Right () <- placePaid st "paid" ownerA (order "alicebakery" 1) (addUTCTime 3600 t0)
  paid <- withTransaction st $ \db -> fromJust <$> getRegistration db (RegistrationId "paid")
  Written _ <- withTransaction st $ \db -> updateRegistration db paid {nrPhase = OCommitted commitFixture} t0
  committed <- withTransaction st $ \db -> fromJust <$> getRegistration db (RegistrationId "paid")
  atomically $ writeTVar (ctViewSlots ct) 0
  readToSignOf ct committed `shouldReturn` TSUnread
  atomically $ writeTVar (ctViewSlots ct) 1
  (\case TSRead n _ -> Just n; TSUnread -> Nothing) <$> readToSignOf ct committed `shouldReturn` Just 4
  setFault node "eth_call" Hang
  started <- getCurrentTime
  readToSignOf ct committed `shouldReturn` TSUnread
  elapsed <- (`diffUTCTime` started) <$> getCurrentTime
  elapsed `shouldSatisfy` (< 2)
  readTVarIO (ctViewSlots ct) `shouldReturn` 1
  where
    viewDeadline = 300000

testViewBalance :: IO ()
testViewBalance = withServiceStore $ \st -> withFakeEthNode $ \node -> do
  g <- C.newRandom
  ct <- newContracts st TLDSimplex minPriceCentsPerYear =<< fakeChainClient g node
  let viewOf :: Text -> UTCTime -> IO J.Object
      viewOf rid now = do
        r <- withTransaction st $ \db -> fromJust <$> getRegistration db (RegistrationId rid)
        objectOf . J.toJSON <$> registrationView st (testNamesConfig node) ct now r
      balanceOf :: J.Object -> (Maybe J.Value, Maybe J.Value)
      balanceOf v = (fieldOf v "balance", fieldOf v "payment")
      balance :: Int -> Int -> J.Value
      balance amount refunded = J.object ["amount" .= amount, "refunded" .= refunded]
      invoicePaid = J.object ["type" .= ("invoice" :: Text), "method" .= ("btc" :: Text), "invoiceId" .= ("inv-source" :: Text)]
  Right () <- placePaid st "source" ownerA (order "alicebakery" 1) (addUTCTime 3600 t0)
  balanceOf <$> viewOf "source" t0 `shouldReturn` (Just J.Null, Just invoicePaid)
  withTransaction st $ \db -> creditBalance db (RegistrationId "source") 15000 t0
  balanceOf <$> viewOf "source" t0 `shouldReturn` (Just $ balance 15000 0, Just invoicePaid)
  version <- nrVersion <$> withTransaction st (\db -> fromJust <$> getRegistration db (RegistrationId "source"))
  withTransaction st (\db -> refundBalance db (RegistrationId "source") 15000 t0) `shouldReturn` True
  v <- viewOf "source" t0
  balanceOf v `shouldBe` (Just $ balance 0 15000, Just invoicePaid)
  fieldOf v "version" `shouldBe` Just (J.toJSON version)

newSessionOf :: Ctx -> IO ByteString
newSessionOf ctx =
  post ctx "/api/session" "" >>= \case
    (200, Just v) | Just (J.String s) <- KM.lookup "session" v -> either error pure $ strDecode $ encodeUtf8 s
    other -> error $ "no session: " <> show other

bindingOf :: Ctx -> Secp256k1PrivateKey -> Address -> [NameCommandTag] -> NominalDiffTime -> IO (C.PrivateKeyEd25519, RequestKeyBinding)
bindingOf Ctx {cRandom, cClock} nameKey owner keyScope ahead = do
  (key, pk) <- atomically $ C.generateKeyPair cRandom
  now <- readIORef cClock
  let expires = RoundedSystemTime $ round $ utcTimeToPOSIXSeconds $ addUTCTime ahead now
  signature <- either error id <$> signRecoverable cRandom nameKey (personalDigest $ "SimpleX names binding" <> smpEncode (owner, key, EncList keyScope, roundedSeconds expires))
  pure (pk, RequestKeyBinding {owner, key, keyScope, expires, signature})

namesRequest :: RequestKeyBinding -> [Pair] -> J.Value
namesRequest binding command = J.object ["binding" .= decodeLatin1 (strEncode binding), "command" .= J.object command]

namesAs :: Ctx -> Secp256k1PrivateKey -> Address -> IO ([Pair] -> IO (Int, Maybe J.Object))
namesAs ctx nameKey owner = do
  session <- newSessionOf ctx
  (pk, binding) <- bindingOf ctx nameKey owner [] 3600
  pure $ sendNames ctx session pk . namesRequest binding

sendNames :: Ctx -> ByteString -> C.PrivateKeyEd25519 -> J.Value -> IO (Int, Maybe J.Object)
sendNames ctx session pk = sendNamesSigned ctx session (strEncode . C.sign' pk . requestMessage session "/api/names")

sendNamesSigned :: Ctx -> ByteString -> (ByteString -> ByteString) -> J.Value -> IO (Int, Maybe J.Object)
sendNamesSigned ctx@Ctx {cClient} session sign v = do
  client <- clientHeader ctx
  answerOf <$> webRequestBody cClient "POST" "/api/names" [(hContentType, "application/json"), client, ("SimpleX-Session", strEncode session), ("SimpleX-Signature", sign body)] (LB.fromStrict body)
  where
    body = LB.toStrict $ J.encode v

orderCommand :: Ctx -> Order -> IO [Pair]
orderCommand Ctx {cRandom} o@Order {oMethod, oPrice} = do
  rv <- revealOf cRandom o
  pure ["type" .= ("order" :: Text), "order" .= fieldsJSON (fieldsOf o), "method" .= oMethod, "price" .= oPrice, "reveal" .= rv, "declaration" .= (1 :: Int)]

addressOf :: Text -> Address
addressOf = either (error . show) id . parseChecksumAddress

testNewFormOwner :: IO ()
testNewFormOwner = withOrders $ \ctx -> do
  session <- newSessionOf ctx
  (pk, binding) <- bindingOf ctx keyA ownerA [] 3600
  (status, v) <- sendNames ctx session pk . namesRequest binding =<< orderCommand ctx aliceOrder
  status `shouldBe` 200
  let invId = textOf "invoiceId" v
  RegistrationId rid <- nrId <$> invoiceRegistration ctx (InvoiceId invId)
  textOf "invoiceId" . snd <$> sendNames ctx session pk (namesRequest binding ["type" .= ("readInvoice" :: Text), "invoiceId" .= invId]) `shouldReturn` invId
  textOf "status" . snd <$> sendNames ctx session pk (namesRequest binding ["type" .= ("readInvoice" :: Text), "invoiceId" .= invId, "wait" .= ("paid" :: Text)]) `shouldReturn` "open"
  sendNames ctx session pk (namesRequest binding ["type" .= ("readInvoice" :: Text), "invoiceId" .= invId, "wait" .= ("unpaid" :: Text)]) `shouldReturn` refusedWith 400 "bad_request"
  fst <$> sendNames ctx session pk (namesRequest binding ["type" .= ("readRegistration" :: Text), "registrationId" .= rid]) `shouldReturn` 200
  seedBadgePrice (cStore ctx) "price1"
  createInvoiceRows (cStore ctx) sampleInvoice `shouldReturn` Right ()
  let InvoiceId badgeInvoice = niInvoiceId sampleInvoice
  forM_ [["type" .= ("readInvoice" :: Text), "invoiceId" .= badgeInvoice], ["type" .= ("cancel" :: Text), "invoiceId" .= badgeInvoice]] $ \command ->
    sendNames ctx session pk (namesRequest binding command) `shouldReturn` refusedWith 404 "not_found"
  rv <- revealOf (cRandom ctx) aliceOrder
  (pkB, bindingB) <- bindingOf ctx keyB (addressOf ownerBText) [] 3600
  let byB = sendNames ctx session pkB . namesRequest bindingB
  forM_
    [ ["type" .= ("readInvoice" :: Text), "invoiceId" .= invId],
      ["type" .= ("readRegistration" :: Text), "registrationId" .= rid],
      ["type" .= ("retry" :: Text), "registrationId" .= rid],
      ["type" .= ("reveal" :: Text), "registrationId" .= rid, "reveal" .= rv],
      ["type" .= ("selectName" :: Text), "registrationId" .= rid, "order" .= fieldsJSON (fieldsOf aliceOrder), "reveal" .= rv, "declaration" .= (1 :: Int)],
      ["type" .= ("cancel" :: Text), "invoiceId" .= invId],
      ["type" .= ("readInvoice" :: Text), "invoiceId" .= ("unknown" :: Text)],
      ["type" .= ("readRegistration" :: Text), "registrationId" .= ("unknown" :: Text)],
      ["type" .= ("selectName" :: Text), "registrationId" .= ("unknown" :: Text), "order" .= fieldsJSON (fieldsOf aliceOrder), "reveal" .= rv, "declaration" .= (1 :: Int)]
    ]
    $ \command -> byB command `shouldReturn` refusedWith 404 "not_found"
  textOf "status" . snd <$> sendNames ctx session pk (namesRequest binding ["type" .= ("readInvoice" :: Text), "invoiceId" .= invId]) `shouldReturn` "open"
  textOf "status" . snd <$> sendNames ctx session pk (namesRequest binding ["type" .= ("cancel" :: Text), "invoiceId" .= invId]) `shouldReturn` "expired"

testNewFormSessions :: IO ()
testNewFormSessions = withOrders $ \ctx@Ctx {cClient, cWeb} -> do
  (pk, binding) <- bindingOf ctx keyA ownerA [] 3600
  let find = namesRequest binding ["type" .= ("find" :: Text)]
  answerOf <$> webRequestBody cClient "POST" "/api/names" [(hContentType, "application/json")] (J.encode find) `shouldReturn` refusedWith 401 "session_expired"
  unknown <- atomically $ C.randomBytes 32 (cRandom ctx)
  sendNames ctx unknown pk find `shouldReturn` refusedWith 401 "session_expired"
  session <- newSessionOf ctx
  fst <$> sendNames ctx session pk find `shouldReturn` 200
  let HttpEnv {heSessions} = weHttp cWeb
  atomically $ modifyTVar' heSessions $ M.adjust (addUTCTime (-3599)) session
  fst <$> sendNames ctx session pk find `shouldReturn` 200
  atomically $ modifyTVar' heSessions $ M.adjust (addUTCTime (-3601)) session
  sendNames ctx session pk find `shouldReturn` refusedWith 401 "session_expired"
  sendNames ctx session pk find `shouldReturn` refusedWith 401 "session_expired"

testNewFormSignatures :: IO ()
testNewFormSignatures = withOrders $ \ctx -> do
  session <- newSessionOf ctx
  let find binding = namesRequest binding ["type" .= ("find" :: Text)]
  forM_ [(keyA, ownerA, -1), (keyA, ownerA, 86401), (keyB, ownerA, 3600)] $ \(nameKey, owner, ahead) -> do
    (pk, binding) <- bindingOf ctx nameKey owner [] ahead
    sendNames ctx session pk (find binding) `shouldReturn` refusedWith 400 "bad_request"
  (pk, binding) <- bindingOf ctx keyA ownerA [] 3600
  (otherKey, _) <- bindingOf ctx keyA ownerA [] 3600
  sendNames ctx session otherKey (find binding) `shouldReturn` refusedWith 400 "bad_request"
  let otherBody = LB.toStrict $ J.encode $ namesRequest binding ["type" .= ("find" :: Text), "extra" .= True]
  sendNamesSigned ctx session (\_ -> strEncode $ C.sign' pk $ requestMessage session "/api/names" otherBody) (find binding) `shouldReturn` refusedWith 400 "bad_request"
  otherSession <- atomically $ C.randomBytes 32 (cRandom ctx)
  forM_ [(otherSession, "/api/names"), (session, "/api/other")] $ \(signedSession, path) ->
    sendNamesSigned ctx session (strEncode . C.sign' pk . requestMessage signedSession path) (find binding) `shouldReturn` refusedWith 400 "bad_request"
  let malformed = J.object ["binding" .= ("AAAA" :: Text), "command" .= J.object ["type" .= ("find" :: Text)]]
  sendNames ctx session pk malformed `shouldReturn` refusedWith 400 "bad_request"
  fst <$> sendNames ctx session pk (find binding) `shouldReturn` 200

testNewFormCodeOrder :: IO ()
testNewFormCodeOrder = withOrders $ \ctx -> do
  (code, PrepaidCode {pcId}) <- issueCode ctx 8 2 id
  rv <- revealOf (cRandom ctx) aliceOrder
  byA <- namesAs ctx keyA ownerA
  (status, v) <- byA ["type" .= ("codeOrder" :: Text), "order" .= fieldsJSON (fieldsOf aliceOrder), "code" .= code, "reveal" .= rv, "declaration" .= (1 :: Int)]
  status `shouldBe` 200
  r <- registrationById ctx $ RegistrationId $ textOf "registrationId" v
  (nrPhase r, nrOwner r, nrPayment r) `shouldBe` (OQueued, ownerA, OPCode pcId)

testDeclarationRequired :: IO ()
testDeclarationRequired = withOrders $ \ctx@Ctx {cNode = node, cRandom, cStore} -> do
  let LabelHash bakersHash = labelHash "alicebakers"
      bakersOrder = aliceOrder {oLabel = "alicebakers", oSecret = secretOf 3}
  answerCall node (registrarOf node) (selector "nameExpires(uint256)" <> bakersHash) $ Returns $ uint256 (0 :: Int)
  answerCall node fakeNamePolicy (selector "reservedNames(bytes32)" <> bakersHash) $ Returns $ uint256 (0 :: Int)
  (code, issued) <- issueCode ctx 8 2 id
  invoiceBody <- signedBody cRandom aliceOrder
  codeBody <- signedCodeBody ctx code bakersOrder
  ordered <- filter ((/= "declaration") . fst) <$> orderCommand ctx aliceOrder
  rv <- revealOf cRandom bakersOrder
  byA <- namesAs ctx keyA ownerA
  let codeOrdered = ["type" .= ("codeOrder" :: Text), "order" .= fieldsJSON (fieldsOf bakersOrder), "code" .= code, "reveal" .= rv]
  calls <- stubCalls (cStub ctx)
  let outside v = (KM.insert "declaration" (J.Number $ fromIntegral v), ["declaration" .= v])
  forM_ [(KM.delete "declaration", []), outside (0 :: Integer), outside (2147483648 :: Integer)] $ \(oldForm, newForm) -> do
    postOrder ctx (oldForm invoiceBody) `shouldReturn` refusedWith 400 "bad_request"
    postRegister ctx (oldForm codeBody) `shouldReturn` refusedWith 400 "bad_request"
    byA (ordered <> newForm) `shouldReturn` refusedWith 400 "bad_request"
    byA (codeOrdered <> newForm) `shouldReturn` refusedWith 400 "bad_request"
  stubCalls (cStub ctx) `shouldReturn` calls
  pcReservedBy <$> readCode ctx issued `shouldReturn` Nothing
  registrationsOf ctx ownerA `shouldReturn` []
  void $ placed ctx aliceOrder
  fst <$> byA (codeOrdered <> ["declaration" .= (2 :: Int)]) `shouldReturn` 200
  withConnection cStore (\db -> DB.query_ db "SELECT label, declaration_version FROM sx_badge_service_name_registrations ORDER BY label" :: IO [(Text, Maybe Int)])
    `shouldReturn` [("alicebakers", Just 2), ("alicebakery", Just 1)]

testNewFormScope :: IO ()
testNewFormScope = withOrders $ \ctx -> do
  session <- newSessionOf ctx
  let find binding = namesRequest binding ["type" .= ("find" :: Text)]
  (pkFind, findOnly) <- bindingOf ctx keyA ownerA [NCTFind] 3600
  fst <$> sendNames ctx session pkFind (find findOnly) `shouldReturn` 200
  sendNames ctx session pkFind (namesRequest findOnly ["type" .= ("readRegistration" :: Text), "registrationId" .= ("unknown" :: Text)]) `shouldReturn` refusedWith 400 "bad_request"
  (pkUnknown, unknownOnly) <- bindingOf ctx keyA ownerA [NCTUnknown "later"] 3600
  sendNames ctx session pkUnknown (find unknownOnly) `shouldReturn` refusedWith 400 "bad_request"
  (pkAll, allowed) <- bindingOf ctx keyA ownerA [] 3600
  sendNames ctx session pkAll (namesRequest allowed ["type" .= ("readRegistration" :: Text), "registrationId" .= ("unknown" :: Text)]) `shouldReturn` refusedWith 404 "not_found"

testNewFormRouteLimit :: IO ()
testNewFormRouteLimit = withOrders $ \ctx@Ctx {cClient} -> do
  client <- clientHeader ctx
  let send = answerOf <$> webRequestBody cClient "POST" "/api/names" [(hContentType, "application/json"), client] "{"
  replicateM_ 240 $ send `shouldReturn` refusedWith 401 "session_expired"
  limitedAnswer <- send
  fmap (KM.delete "retryAfter") <$> limitedAnswer `shouldBe` refusedWith 429 "rate_limited"
