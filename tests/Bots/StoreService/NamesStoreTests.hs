{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Bots.StoreService.NamesStoreTests (namesStoreTests, at, btc, codeReg, commitFixture, hashFixture, insertInvoiceRow, insertOrRollBack, insertProviderInvoice, atNonce, issue, newEdit, newReg, order, ownerA, ownerB, paidOrder, placeCode, placePaid, price, reg, reveal, setChannel, signature, t0, usable, write) where

import Bots.StoreService.FakeEthNode (address, plainTerms)
import Bots.StoreService.WebTests (agreed, columnsOf, digestFixture, invoiceStatus, lengthOf, runMigrations, sampleInvoice, seedBadgePrice, withServiceStore)
import Control.Arrow ((&&&))
import Control.Monad (forM, forM_, void)
import qualified Data.ByteString as B
import Data.List (sort)
import Data.Maybe (fromJust, mapMaybe)
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Word (Word64, Word8)
import Simplex.Chat.Badges.Types (BadgeCodePaymentStatus (..))
import Simplex.Chat.PaymentService.Types (CardProvider (..), CryptoCurrency (..), InvoiceId (..), InvoiceStatus (..), ServicePaymentMethod (..))
import Simplex.Messaging.Agent.Store.Common (DBStore, withTransaction)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Messaging.Agent.Store.Shared (Migration (..), MigrationsToRun (..), toDownMigration)
import Simplex.Messaging.Crypto.Secp256k1 (RecoverableSignature)
import Simplex.Messaging.Encoding.String (TextEncoding (..))
import Simplex.Messaging.Eth.Address (Address)
import Simplex.Messaging.Names.Record (USDCents)
import Simplex.Messaging.SimplexName (labelHash)
import Simplex.Messaging.SystemTime (RoundedSystemTime (..))
import StoreService.Names.Chain (Hex32 (..), TxHash (..))
import StoreService.Names.Phases (RegistrationId (..))
import StoreService.Names.Registration (LinkKind (..), TermsAcceptance (TermsAcceptance), minDisputeDays, unDisputeDays)
import StoreService.Names.Revert (RevertName (..))
import StoreService.Names.Signatures (AgreedTerms (..), OrderFields (..), communityTermsPrefix, parseSignature)
import StoreService.Names.Store
import StoreService.Providers (Uncreditable (..))
import StoreService.Store (RevokeResult (..))
import StoreService.Store.Invoices (InvoiceProduct (..), InvoiceRow (..), NewInvoice (..), StoreDecodeError (..), createInvoiceRows, getInvoice, getInvoiceByProviderRef)
import Test.Hspec

#if defined(dbPostgres)
import Database.PostgreSQL.Simple (Only (..), (:.) (..))
import StoreService.Store.Postgres.Migrations (storeServiceSchemaMigrations)
#else
import Database.SQLite.Simple (Only (..), (:.) (..))
import StoreService.Store.SQLite.Migrations (storeServiceSchemaMigrations)
#endif

namesStoreTests :: Spec
namesStoreTests = describe "StoreService names: store" $ do
  describe "migration" $ do
    it "rolls back and re-applies only the names migrations, with rows in them, leaving the badge tables and paid invoices as they were and moving the badge invoices' provider refs into invoices and back" testNamesDownUp
    it "names each invoice's product, badge for a badge invoice and name for a name invoice, keeps each provider ref in invoices only, and reads a name row marked badge as no product" testInvoiceProduct
    it "refuses a stored reveal whose acceptance columns are unset or set only in part" testPartialAcceptance
    it "refuses a stored commitment, secret or accepted terms hash that is not 32 bytes" testShortHashes
    it "refuses a stored length outside the name lengths" testStoredLength
    it "refuses a stored phase whose columns fit none of its cases" testStoredPhase
    it "reads back every stored tag it writes, and no other" testStoredTags
  describe "order hash" $ do
    it "is equal for the same order fields, and differs when any one field differs" testOrderHashFields
    it "keeps field boundaries, so moving a byte between two fields changes it" testOrderHashBoundaries
  describe "registrations" $ do
    it "creates a paid order unpaid and live at version 1, linked to its invoice, with its reveal and the version of the sanctions restrictions confirmed, and reads a row without one as none" testCreatePaid
    it "creates a code order queued with its code reserved" testCreateCode
    it "stores the dispute days of the order's payment: card 120, crypto and prepaid codes 14" testOrderDays
    it "refuses a second live order for one owner and label hash, or for one commitment" testLiveUnique
    it "refuses a code order whose code cannot be reserved, leaving no registration once its writes are rolled back" testCodeNotReservable
    it "finds an exact resend by its order hash, live or not" testOrderHashLookup
    it "tells an overdue live order apart, whatever the poller marked, unless paid" testLiveOrdersOverdue
    it "closes an overdue order so a new one from the same wallet fits in the same transaction" testCloseOverdue
    it "closes nothing from a stale version" testCloseOverdueStale
    it "bumps the version on every write and changes nothing for a stale one" testVersionBumps
    it "writes and reads back every changeable field, and clears the reveal" testRoundTrip
    it "keeps live in step with the phase, a taken order live again by the selection of a name" testLiveFollowsPhase
    it "is live while an order can still progress to a registration for its name" testOrderLive
    it "refuses to queue a closed order, also when a newer live order holds its name" testLatePayment
    it "queues a settled order in a savepoint, and answers Nothing when another order holds its name, so the same transaction writes it taken" testQueueSettledHeld
    it "refuses a write that would meet another live order, writing nothing" testWriteMeetsLiveOrder
    it "writes a name selected, with its fields, reveal and version of the sanctions restrictions, clearing the transactions, reveal times and failed attempts, its month counted from the selection" testSelectRegistration
    it "finds registrations made in the same second, and an exact resend's newest order, newest first, and orders the rest by their id" testSameSecondOrder
    it "names the order holding a label from queued to registering and failed, one at a time, and none for an unpaid, taken or registered one" testLabelRegistering
    it "lists the registrations a worker moves on" testActive
    it "lists unpaid orders whose invoice expired before the cutoff without a payment, and deletes one with its invoice, once" testUnpaidCleanup
    it "lists the live queued and failed code orders reserved by the cutoff, and no committing, month-ended, taken or later one" testMonthCandidates
  describe "prepaid codes" $ do
    it "issues one code per hash" testIssueCode
    it "stores a code's origin as issued_in_group, counting a group code written before as the group's" testIssuerStored
    it "reserves only an unused code, releases and spends it only for its holder" testReserveReleaseSpend
    it "refuses an unpaid, revoked or expired code, and reserves the code a registration holds again past its expiry, never once revoked" testReserveRefused
    it "lets a registration hold one code" testOneCodePerRegistration
    it "revokes an unspent code, reserved or not, never a spent one" testRevoke
  describe "transactions" $ do
    it "keeps a signed transaction pending until its outcome, and lists them by owner" testTransactions
    it "moves a transaction only from the status its caller read" testTransactionFromStatus
  describe "record edits" $ do
    it "holds one pending or mined edit per owner and nonce, freed by a revert" testEditNonceUnique
    it "settles a pending edit once, with its mined hash" testSettleEdit
    it "stores an edit's two changes and reads them back in nonce order, found by either nonce" testTwoChangeEdit
    it "deletes an unsent edit with its changes" testDeleteUnsentChanges
    it "gives the times of a name's relayed edits in the window, pending, mined and reverted" testRelayedEditTimes

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 10 21) 0

at :: Int -> UTCTime
at minutes = addUTCTime (fromIntegral $ minutes * 60) t0

ownerA :: Address
ownerA = address "0x014f9c09CcEeDEF1B713110d04D3a07d5B5D9b73"

ownerB :: Address
ownerB = address "0x8A791620dd6260079BF849Dc5567aDC3F2FdC318"

-- r all 0x11, s all 0x22 (a low s), v 27
signature :: RecoverableSignature
signature = either (error . show) id $ parseSignature $ "0x" <> T.replicate 32 "11" <> T.replicate 32 "22" <> "1b"

twoYears :: Int
twoYears = 2

order :: Text -> Word8 -> OrderFields
order label n =
  OrderFields
    { ofLabelHash = labelHash label,
      ofLength = lengthOf (T.length label),
      ofDuration = 69292800,
      ofCommitment = hashFixture n,
      ofSealed = "sealed-" <> label <> "-" <> T.pack (show n),
      ofAgreedTerms = agreed plainTerms
    }

newReg :: Text -> Address -> OrderFields -> NewRegistration
newReg rid nrgOwner nrgOrder = NewRegistration {nrgId = RegistrationId rid, nrgOwner, nrgOrder, nrgReveal = reveal, nrgYears = twoYears, nrgOrderHash = orderHash nrgOwner nrgOrder (OTInvoice btc price), nrgListsAt = Nothing, nrgDeclaration = DeclarationVersion 1}

btc :: ServicePaymentMethod
btc = SPMCrypto CCBtc

price :: USDCents
price = 20000

paidOrder :: Text -> PaidOrder
paidOrder invId = PaidOrder {poMethod = btc, poPrice = price, poInvoiceId = InvoiceId invId}

insertInvoiceRow :: DB.Connection -> Text -> UTCTime -> Text -> IO ()
insertInvoiceRow db = insertProviderInvoice db "crypto"

insertProviderInvoice :: DB.Connection -> Text -> Text -> UTCTime -> Text -> IO ()
insertProviderInvoice db provider invId expiresAt status =
  DB.execute
    db
    "INSERT INTO sx_badge_service_invoices (invoice_id, provider, provider_ref, product, price, amount, currency, payment_address, payment_crypto_currency, payment_crypto_amount, expires_at, status, created_at, updated_at) VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?)"
    ((invId, provider, "ref-" <> invId, "name" :: Text, price, price, "usd" :: Text, "bc1qexampleaddress" :: Text, "btc" :: Text, "0.00312" :: Text) :. (expiresAt, status, t0, t0))

-- | A paid order whose invoice, named after the registration, expires at the given time.
placePaid :: DBStore -> Text -> Address -> OrderFields -> UTCTime -> IO (Either () ())
placePaid st rid owner o expiresAt = withTransaction st $ \db -> insertOrRollBack db $ do
  insertInvoiceRow db ("inv-" <> rid) expiresAt "open"
  (\inserted -> if inserted then Right () else Left ()) <$> createPaidRegistration db (newReg rid owner o) (paidOrder $ "inv-" <> rid) t0

insertOrRollBack :: DB.Connection -> IO (Either e a) -> IO (Either e a)
insertOrRollBack db insert = do
  DB.execute_ db "SAVEPOINT order_insert"
  inserted <- insert
  either (const $ DB.execute_ db "ROLLBACK TO SAVEPOINT order_insert") (const $ pure ()) inserted
  inserted <$ DB.execute_ db "RELEASE SAVEPOINT order_insert"

issue :: DBStore -> Word8 -> NewPrepaidCode -> IO PrepaidCode
issue st n c = withTransaction st $ \db -> do
  Right codeId <- insertPrepaidCode db c {npcCodeHash = hashFixture n} t0
  getPrepaidCodeById db codeId

usable :: NewPrepaidCode
usable = NewPrepaidCode {npcCodeHash = hashFixture 0, npcMinLength = 8, npcYears = twoYears, npcPaymentStatus = CPSPaid, npcExpiresAt = Nothing, npcIssuer = FromConsole}

placeCode :: DBStore -> Text -> Address -> OrderFields -> PrepaidCode -> IO (Either CodeInsertRefused ())
placeCode st rid owner o code = withTransaction st $ \db -> insertOrRollBack db $ createCodeRegistration db (codeReg rid owner o code) code t0

codeReg :: Text -> Address -> OrderFields -> PrepaidCode -> NewRegistration
codeReg rid owner o PrepaidCode {pcCodeHash} = (newReg rid owner o) {nrgOrderHash = orderHash owner o (OTCode pcCodeHash)}

reg :: DBStore -> Text -> IO NameRegistrationOrder
reg st rid = withTransaction st $ \db -> fromJust <$> getRegistration db (RegistrationId rid)

write :: DBStore -> NameRegistrationOrder -> IO VersionWrite
write st r = withTransaction st $ \db -> updateRegistration db r (at 1)

namesTables :: [Text]
namesTables = map ("sx_badge_service_name_" <>) ["prepaid_codes", "registrations", "invoices", "record_edits", "record_changes", "transactions", "balances", "late_credits", "terms", "sale", "checks"]

-- | Added to the badge tables' payments by the names migrations.
balancePaymentColumns :: [Text]
balancePaymentColumns = ["confirmed_amount", "received_units", "confirmed_units", "invoice_rate", "invoiced_units"]

invoiceProductColumns :: [Text]
invoiceProductColumns = ["product", "provider_ref"]

invoiceScreeningColumns :: [Text]
invoiceScreeningColumns = ["screening_since", "screened_at", "sanctions_read_at", "held_for"]

badgeTables :: [Text]
badgeTables = map ("sx_badge_service_" <>) ["invoices", "payments", "badge_prices", "badge_offers", "badge_purchases", "badge_ledger", "badge_issuances", "badge_codes", "badge_code_invoices", "group"]

testNamesDownUp :: IO ()
testNamesDownUp = withServiceStore $ \st -> do
  let names = dropWhile ((/= "20261013_names") . name) storeServiceSchemaMigrations
      badgeColumns = mapM (fmap sort . columnsOf st) badgeTables
  map name names `shouldBe` ["20261013_names", "20261202_names_sale", "20261206_sanctions", "20261207_payer_screening", "20261208_declaration", "20261209_name_checks"]
  seedBadgePrice st "price1"
  createInvoiceRows st sampleInvoice `shouldReturn` Right ()
  let NewInvoice {niInvoiceId = InvoiceId badgeInvoice, niProviderRef = badgeRef} = sampleInvoice
  code <- issue st 1 usable
  placeCode st "r1" ownerA (order "alicebakery" 1) code `shouldReturn` Right ()
  placePaid st "r2" ownerB (order "bobsbakery" 2) (at 60) `shouldReturn` Right ()
  placePaid st "r3" ownerB (order "carolsbakery" 3) (at 60) `shouldReturn` Right ()
  withTransaction st $ \db -> insertPayment db "inv-r3"
  withTransaction st $ \db -> setTermsText db (hashFixture 1) "terms"
  badgeBefore <- badgeColumns
  runMigrations st $ MTRDown (mapMaybe toDownMigration names)
  mapM (columnsOf st) namesTables `shouldReturn` map (const []) namesTables
  mapM (invoiceCount st) ["inv-r2", "inv-r3"] `shouldReturn` [0, 1]
  badgeColumns `shouldReturn` zipWith (\t -> filter (`notElem` if t == "sx_badge_service_invoices" then invoiceProductColumns <> invoiceScreeningColumns else balancePaymentColumns)) badgeTables badgeBefore
  withTransaction st (\db -> DB.query db "SELECT provider_ref FROM sx_badge_service_badge_code_invoices WHERE invoice_id = ?" (Only badgeInvoice)) `shouldReturn` [Only badgeRef]
  runMigrations st $ MTRUp names
  mapM (fmap null . columnsOf st) namesTables `shouldReturn` map (const False) namesTables
  badgeColumns `shouldReturn` badgeBefore
  (fmap irInvoiceId <$> getInvoiceByProviderRef st badgeRef) `shouldReturn` Just (InvoiceId badgeInvoice)

testInvoiceProduct :: IO ()
testInvoiceProduct = withServiceStore $ \st -> do
  seedBadgePrice st "price1"
  createInvoiceRows st sampleInvoice `shouldReturn` Right ()
  placePaid st "r1" ownerA (order "alicebakery" 1) (at 60) `shouldReturn` Right ()
  let NewInvoice {niInvoiceId = InvoiceId badgeInvoice, niProviderRef = badgeRef} = sampleInvoice
      productOf invId = withTransaction st $ \db -> DB.query db "SELECT product FROM sx_badge_service_invoices WHERE invoice_id = ?" (Only invId)
  mapM productOf [badgeInvoice, "inv-r1"] `shouldReturn` [[Only ("badge" :: Text)], [Only "name"]]
  fmap irInvoiceId <$> getInvoiceByProviderRef st badgeRef `shouldReturn` Just (InvoiceId badgeInvoice)
  fmap irInvoiceId <$> getInvoiceByProviderRef st "ref-inv-r1" `shouldReturn` Just (InvoiceId "inv-r1")
  columnsOf st "sx_badge_service_name_invoices" >>= (`shouldNotSatisfy` elem "provider_ref")
  fmap irProduct <$> getInvoice st (InvoiceId "inv-r1") `shouldReturn` Just (IPName (RegistrationId "r1"))
  withTransaction st $ \db -> DB.execute db "UPDATE sx_badge_service_invoices SET product = 'badge' WHERE invoice_id = ?" (Only ("inv-r1" :: Text))
  getInvoice st (InvoiceId "inv-r1") `shouldThrow` (\(StoreDecodeError e) -> e == "invoice product: inv-r1")

testPartialAcceptance :: IO ()
testPartialAcceptance = withServiceStore $ \st -> do
  placePaid st "r1" ownerA (order "alicebakery" 1) (at 60) `shouldReturn` Right ()
  r <- reg st "r1"
  write st r {nrReveal = Just reveal} `shouldReturn` Written 2
  withTransaction st $ \db -> DB.execute_ db "UPDATE sx_badge_service_name_registrations SET accept_nonce = NULL WHERE registration_id = 'r1'"
  reg st "r1" `shouldThrow` anyException
  withTransaction st $ \db -> DB.execute_ db "UPDATE sx_badge_service_name_registrations SET accept_terms = NULL, accept_signature = NULL WHERE registration_id = 'r1'"
  reg st "r1" `shouldThrow` anyException

testShortHashes :: IO ()
testShortHashes = forM_ ["commitment", "secret", "accept_terms"] $ \column -> withServiceStore $ \st -> do
  placePaid st "r1" ownerA (order "alicebakery" 1) (at 60) `shouldReturn` Right ()
  r <- reg st "r1"
  write st r {nrReveal = Just reveal} `shouldReturn` Written 2
  withTransaction st $ \db -> DB.execute db (fromString $ "UPDATE sx_badge_service_name_registrations SET " <> column <> " = ? WHERE registration_id = 'r1'") (Only $ DB.Binary $ B.take 31 $ digestFixture 1)
  reg st "r1" `shouldThrow` anyException

testStoredLength :: IO ()
testStoredLength = forM_ [5, 64 :: Int] $ \len -> withServiceStore $ \st -> do
  placePaid st "r1" ownerA (order "alicebakery" 1) (at 60) `shouldReturn` Right ()
  withTransaction st $ \db -> DB.execute db "UPDATE sx_badge_service_name_registrations SET length = ? WHERE registration_id = 'r1'" (Only len)
  reg st "r1" `shouldThrow` anyException

testStoredTags :: IO ()
testStoredTags = do
  roundTrip [minBound .. maxBound :: NamePhase]
  roundTrip [minBound .. maxBound :: InvoiceClose]
  roundTrip [minBound .. maxBound :: FailReason]
  roundTrip [minBound .. maxBound :: LatePending]
  roundTrip [minBound .. maxBound :: LateWait]
  roundTrip [LSUncreditable UCHighSpeed, LSUncreditable UCUncounted, LSUncreditable UCNoConfirmationShown, LSRateFloor, LSUnconfirmed]
  roundTrip [minBound .. maxBound :: RegistrationTx]
  roundTrip [minBound .. maxBound :: TxStatus]
  roundTrip [LKContact, LKChannel]
  where
    roundTrip :: (Eq a, Show a, TextEncoding a) => [a] -> Expectation
    roundTrip vs = do
      map (textDecode . textEncode) vs `shouldBe` map Just vs
      (textDecode "unknown" `asTypeOf` Just (head vs)) `shouldBe` Nothing

testStoredPhase :: IO ()
testStoredPhase = forM_ unfit $ \columns -> withServiceStore $ \st -> do
  placePaid st "r1" ownerA (order "alicebakery" 1) (at 60) `shouldReturn` Right ()
  withTransaction st $ \db -> DB.execute_ db (fromString $ "UPDATE sx_badge_service_name_registrations SET " <> columns <> " WHERE registration_id = 'r1'")
  reg st "r1" `shouldThrow` anyException
  where
    unfit =
      [ "closed_by = 'expired'",
        "phase = 'closed'",
        "phase = 'queued', reveal_after = 1",
        "phase = 'committing'",
        "phase = 'committed', reveal_after = 1",
        "phase = 'committed', reveal_after = 1, reveal_before = 2, commit_block = 100",
        "phase = 'registered', expires_at = 1",
        "phase = 'taken'",
        "taken_at = created_at",
        "phase = 'failed', fail_reason = 'registry_refused'",
        "phase = 'failed', failed_at = created_at, fail_reason = 'registry_refused', closed_by = 'expired'",
        "dispute_until = 1",
        "phase = 'ended', expires_at = 1",
        "phase = 'ended', dispute_until = 2",
        "dispute_days = 13",
        "dispute_days = 121"
      ]

testOrderHashFields :: IO ()
testOrderHashFields = do
  let o = order "alicebakery" 1
      paid = OTInvoice btc price
      base = orderHash ownerA o paid
      variants =
        [ ("labelHash" :: Text, orderHash ownerA o {ofLabelHash = labelHash "alicebakers"} paid),
          ("length", orderHash ownerA o {ofLength = lengthOf 12} paid),
          ("duration", orderHash ownerA o {ofDuration = 69292801} paid),
          ("owner", orderHash ownerB o paid),
          ("commitment", orderHash ownerA o {ofCommitment = hashFixture 2} paid),
          ("sealed", orderHash ownerA o {ofSealed = ofSealed o <> "x"} paid),
          ("terms", orderHash ownerA o {ofAgreedTerms = (ofAgreedTerms o) {communityName = True}} paid),
          ("method", orderHash ownerA o (OTInvoice (SPMCard CPStripe) price)),
          ("price", orderHash ownerA o (OTInvoice btc (price + 1))),
          ("code instead of invoice", orderHash ownerA o (OTCode $ hashFixture 3)),
          ("another code", orderHash ownerA o (OTCode $ hashFixture 4))
        ]
  orderHash ownerA (order "alicebakery" 1) paid `shouldBe` base
  forM_ variants $ \(field, h) -> (field, h == base) `shouldBe` (field, False)
  orderHash ownerA o (OTCode $ hashFixture 3) `shouldNotBe` orderHash ownerA o (OTCode $ hashFixture 4)

testOrderHashBoundaries :: IO ()
testOrderHashBoundaries = do
  let o = order "alicebakery" 1
  orderHash ownerA o {ofSealed = "ab"} (OTCode $ Hex32 "c") `shouldNotBe` orderHash ownerA o {ofSealed = "a"} (OTCode $ Hex32 "bc")
  orderHash ownerA o {ofSealed = "a" <> communityTermsPrefix, ofAgreedTerms = agreed plainTerms} (OTCode $ Hex32 "d") `shouldNotBe` orderHash ownerA o {ofSealed = "a", ofAgreedTerms = agreed (communityTermsPrefix <> plainTerms)} (OTCode $ Hex32 "d")

testCreatePaid :: IO ()
testCreatePaid = withServiceStore $ \st -> do
  let o = order "alicebakery" 1
  placePaid st "r1" ownerA o (at 60) `shouldReturn` Right ()
  r <- reg st "r1"
  r
    `shouldBe` NameRegistrationOrder
      { nrId = RegistrationId "r1",
        nrVersion = 1,
        nrLabelHash = ofLabelHash o,
        nrLength = lengthOf 11,
        nrDuration = 69292800,
        nrOwner = ownerA,
        nrCommitment = ofCommitment o,
        nrSealed = ofSealed o,
        nrAgreedTerms = agreed plainTerms,
        nrPhase = OUnpaid (InvoiceId "inv-r1"),
        nrYears = twoYears,
        nrPrice = price,
        nrPayment = OPInvoice btc (InvoiceId "inv-r1"),
        nrDisputeDays = minDisputeDays,
        nrReveal = Just reveal,
        nrHistory = noHistory,
        nrOrderHash = orderHash ownerA o (OTInvoice btc price),
        nrCreatedAt = t0,
        nrUpdatedAt = t0,
        nrReadAt = t0,
        nrSettledAt = Nothing,
        nrSelectedAt = Nothing,
        nrLastAttempt = Nothing,
        nrDeclaration = Just $ DeclarationVersion 1
      }
  withTransaction st $ \db -> DB.execute_ db "UPDATE sx_badge_service_name_registrations SET declaration_version = NULL WHERE registration_id = 'r1'"
  nrDeclaration <$> reg st "r1" `shouldReturn` Nothing

testCreateCode :: IO ()
testCreateCode = withServiceStore $ \st -> do
  let o = order "alicebakery" 1
  code@PrepaidCode {pcId, pcCodeHash} <- issue st 1 usable
  placeCode st "r1" ownerA o code `shouldReturn` Right ()
  r <- reg st "r1"
  (nrPhase r, nrPrice r, nrPayment r, nrVersion r) `shouldBe` (OQueued, 0, OPCode pcId, 1)
  nrOrderHash r `shouldBe` orderHash ownerA o (OTCode pcCodeHash)
  held <- withTransaction st $ \db -> getPrepaidCode db pcCodeHash
  (pcReservedBy =<< held, pcReservedAt =<< held) `shouldBe` (Just (RegistrationId "r1"), Just t0)

testOrderDays :: IO ()
testOrderDays = withServiceStore $ \st -> do
  forM_ (zip3 ["card", "btc", "xmr"] [SPMCard CPStripe, btc, SPMCrypto CCXmr] [1 ..]) $ \(rid, method, n) -> withTransaction st $ \db -> do
    insertInvoiceRow db ("inv-" <> rid) (at 60) "open"
    createPaidRegistration db (newReg rid ownerA (order (rid <> "bakery") n)) (paidOrder $ "inv-" <> rid) {poMethod = method} t0 `shouldReturn` True
  code <- issue st 4 usable
  placeCode st "code" ownerA (order "codebakery" 4) code `shouldReturn` Right ()
  mapM (fmap (unDisputeDays . nrDisputeDays) . reg st) ["card", "btc", "xmr", "code"] `shouldReturn` [120, 14, 14, 14]

testLiveUnique :: IO ()
testLiveUnique = withServiceStore $ \st -> do
  let o = order "alicebakery" 1
  placePaid st "r1" ownerA o (at 60) `shouldReturn` Right ()
  placePaid st "r2" ownerA o {ofCommitment = hashFixture 2} (at 60) `shouldReturn` Left ()
  placePaid st "r3" ownerB o (at 60) `shouldReturn` Left ()
  code <- issue st 9 usable
  placeCode st "r4" ownerA (order "alicebakery" 3) code `shouldReturn` Left CIRLiveOrder
  placePaid st "r5" ownerB (order "alicebakery" 5) (at 60) `shouldReturn` Right ()
  existing <- withTransaction st $ \db -> mapM (getRegistration db . RegistrationId) ["r2", "r3", "r4"]
  existing `shouldBe` [Nothing, Nothing, Nothing]
  free <- withTransaction st $ \db -> getPrepaidCodeById db (pcId code)
  pcReservedBy free `shouldBe` Nothing

testCodeNotReservable :: IO ()
testCodeNotReservable = withServiceStore $ \st -> do
  code <- issue st 1 usable
  placeCode st "r1" ownerA (order "alicebakery" 1) code `shouldReturn` Right ()
  placeCode st "r2" ownerB (order "bobsbakery" 2) code `shouldReturn` Left CIRCodeNotReservable
  withTransaction st (\db -> getRegistration db (RegistrationId "r2")) `shouldReturn` Nothing
  held <- withTransaction st $ \db -> getPrepaidCodeById db (pcId code)
  pcReservedBy held `shouldBe` Just (RegistrationId "r1")

testOrderHashLookup :: IO ()
testOrderHashLookup = withServiceStore $ \st -> do
  let o = order "alicebakery" 1
  placePaid st "r1" ownerA o (at 1) `shouldReturn` Right ()
  r <- reg st "r1"
  closed <- withTransaction st $ \db -> closeOverdue db r (at 2)
  closed `shouldBe` Just 2
  found <- withTransaction st $ \db -> getRegistrationByOrderHash db (orderHash ownerA o (OTInvoice btc price))
  (nrId <$> found, nrPhase <$> found) `shouldBe` (Just (RegistrationId "r1"), Just (OClosed ICExpired))
  withTransaction st (\db -> getRegistrationByOrderHash db (orderHash ownerA o (OTInvoice btc (price + 1)))) `shouldReturn` Nothing

testLiveOrdersOverdue :: IO ()
testLiveOrdersOverdue = withServiceStore $ \st -> do
  let o = order "alicebakery" 1
      live now = withTransaction st $ \db -> map (\LiveOrder {loRegistration, loOverdue} -> (nrId loRegistration, loOverdue)) <$> getLiveOrders db (ofCommitment o) ownerA (ofLabelHash o) now
      setStatus status = withTransaction st $ \db -> DB.execute db "UPDATE sx_badge_service_invoices SET status = ? WHERE invoice_id = ?" (status :: Text, "inv-r1" :: Text)
  placePaid st "r1" ownerA o (at 60) `shouldReturn` Right ()
  placePaid st "r2" ownerB (order "alicebakery" 2) (at 60) `shouldReturn` Right ()
  live (at 30) `shouldReturn` [(RegistrationId "r1", False)]
  live (at 61) `shouldReturn` [(RegistrationId "r1", True)]
  withTransaction st (\db -> map (nrId . loRegistration) <$> getLiveOrders db (ofCommitment o) ownerB (labelHash "zzzzzzzz") (at 30))
    `shouldReturn` [RegistrationId "r1"]
  setStatus "expired"
  live (at 61) `shouldReturn` [(RegistrationId "r1", True)]
  setStatus "paid"
  live (at 61) `shouldReturn` [(RegistrationId "r1", False)]

testCloseOverdue :: IO ()
testCloseOverdue = withServiceStore $ \st -> do
  let o = order "alicebakery" 1
      o' = o {ofCommitment = hashFixture 2, ofSealed = "new"}
  placePaid st "r1" ownerA o (at 60) `shouldReturn` Right ()
  placed <- withTransaction st $ \db -> do
    [LiveOrder {loRegistration, loOverdue = True}] <- getLiveOrders db (ofCommitment o') ownerA (ofLabelHash o') (at 61)
    void $ closeOverdue db loRegistration (at 61)
    insertInvoiceRow db "inv-r2" (at 120) "open"
    createPaidRegistration db (newReg "r2" ownerA o') (paidOrder "inv-r2") (at 61)
  placed `shouldBe` True
  old <- reg st "r1"
  (nrPhase old, nrVersion old) `shouldBe` (OClosed ICExpired, 2)
  invoiceStatus st (InvoiceId "inv-r1") `shouldReturn` ISExpired
  invoiceStatus st (InvoiceId "inv-r2") `shouldReturn` ISOpen

testCloseOverdueStale :: IO ()
testCloseOverdueStale = withServiceStore $ \st -> do
  placePaid st "r1" ownerA (order "alicebakery" 1) (at 60) `shouldReturn` Right ()
  r <- reg st "r1"
  write st r {nrPhase = OQueued} `shouldReturn` Written 2
  withTransaction st (\db -> closeOverdue db r (at 61)) `shouldReturn` Nothing
  invoiceStatus st (InvoiceId "inv-r1") `shouldReturn` ISOpen
  (orderLive &&& nrPhase) <$> reg st "r1" `shouldReturn` (True, OQueued)

reveal :: NameReveal
reveal =
  NameReveal
    { rvLabel = "alicebakery",
      rvSecret = hashFixture 7,
      rvContactLink = Just "https://smp8.simplex.im/a#abc",
      rvChannelLink = Nothing,
      rvNonce = 3,
      rvDeadline = RoundedSystemTime 1792915140,
      rvSignature = signature,
      rvAcceptance = TermsAcceptance (hashFixture 11) 0 signature
    }

commitFixture :: Commit
commitFixture = Commit {cmTx = Just $ TxRef (TxHash $ hashFixture 8) 100, cmRevealAfter = RoundedSystemTime 1792828800, cmRevealBefore = RoundedSystemTime 1792915140}

hashFixture :: Word8 -> Hex32
hashFixture = Hex32 . digestFixture

testVersionBumps :: IO ()
testVersionBumps = withServiceStore $ \st -> do
  code <- issue st 1 usable
  placeCode st "r1" ownerA (order "alicebakery" 1) code `shouldReturn` Right ()
  r1 <- reg st "r1"
  write st r1 {nrPhase = OCommitting $ TxHash $ hashFixture 8} `shouldReturn` Written 2
  r2 <- reg st "r1"
  write st r2 {nrPhase = OCommitted commitFixture} `shouldReturn` Written 3
  r3 <- reg st "r1"
  write st r3 {nrReveal = Just reveal} `shouldReturn` Written 4
  write st r3 {nrReveal = Nothing} `shouldReturn` VersionChanged
  write st r1 {nrPhase = OFailed (at 5) FRRegistryRefused} `shouldReturn` VersionChanged
  r4 <- reg st "r1"
  (nrVersion r4, nrPhase r4, nrReveal r4) `shouldBe` (4, OCommitted commitFixture, Just reveal)

testRoundTrip :: IO ()
testRoundTrip = withServiceStore $ \st -> do
  code <- issue st 1 usable
  placeCode st "r1" ownerA (order "alicebakery" 1) code `shouldReturn` Right ()
  r <- reg st "r1"
  let changed =
        r
          { nrPhase = OFailed (at 2) FRSignatureRefused,
            nrReveal = Just reveal {rvChannelLink = Just "simplex:/c#xyz", rvAcceptance = TermsAcceptance (hashFixture 10) 4 signature},
            nrHistory = TxHistory {thCommitTx = Just $ TxHash $ hashFixture 8, thRegisterTx = Just $ TxHash $ hashFixture 9},
            nrAgreedTerms = agreed (communityTermsPrefix <> plainTerms)
          }
      registered = changed {nrPhase = ORegistered (RoundedSystemTime 1861833600) (Just $ RoundedSystemTime 1803116100) (at 3)}
      ended = changed {nrPhase = OEnded}
  write st changed `shouldReturn` Written 2
  reg st "r1" `shouldReturn` changed {nrVersion = 2, nrUpdatedAt = at 1}
  write st registered {nrVersion = 2} `shouldReturn` Written 3
  reg st "r1" `shouldReturn` registered {nrVersion = 3, nrUpdatedAt = at 1}
  write st ended {nrVersion = 3} `shouldReturn` Written 4
  reg st "r1" `shouldReturn` ended {nrVersion = 4, nrUpdatedAt = at 1}
  write st registered {nrVersion = 4, nrReveal = Nothing} `shouldReturn` Written 5
  nrReveal <$> reg st "r1" `shouldReturn` Nothing

testLiveFollowsPhase :: IO ()
testLiveFollowsPhase = withServiceStore $ \st -> do
  placePaid st "r1" ownerA (order "alicebakery" 1) (at 60) `shouldReturn` Right ()
  code <- issue st 1 usable
  placeCode st "r2" ownerB (order "bobsbakery" 2) code `shouldReturn` Right ()
  let step rid phase expected = do
        r <- reg st rid
        write st r {nrPhase = phase} `shouldReturn` Written (nrVersion r + 1)
        (nrPhase &&& orderLive) <$> reg st rid `shouldReturn` (phase, expected)
      failedPhase = OFailed (at 1) FRRegistryRefused
  step "r1" OQueued True
  step "r1" failedPhase True
  step "r1" (OTaken $ at 1) False
  r1 <- reg st "r1"
  withTransaction st (\db -> selectRegistration db r1 (order "alicebakers" 4) reveal (DeclarationVersion 1) (at 2)) `shouldReturn` Written (nrVersion r1 + 1)
  orderLive <$> reg st "r1" `shouldReturn` True
  step "r2" (ORegistering commitFixture $ TxHash $ hashFixture 9) True
  step "r2" (OTaken $ at 1) False
  placePaid st "r3" ownerA (order "carolsbakery" 3) (at 60) `shouldReturn` Right ()
  r3 <- reg st "r3"
  write st r3 {nrPhase = OClosed ICExpired} `shouldReturn` Written 2
  orderLive <$> reg st "r3" `shouldReturn` False

testOrderLive :: IO ()
testOrderLive = withServiceStore $ \st -> do
  placePaid st "r1" ownerA (order "alicebakery" 1) (at 60) `shouldReturn` Right ()
  paid <- reg st "r1"
  let code = paid {nrPayment = OPCode 1}
      liveIn r phase = (namePhase phase, orderLive r {nrPhase = phase})
      registered = ORegistered (RoundedSystemTime 1861833600) Nothing (at 3)
      failed = OFailed (at 2) FRRegistryRefused
      taken = OTaken (at 2)
      ended = OEnded
  map (liveIn paid) [OWaiting, OUnpaid (InvoiceId "inv-r1"), OClosed ICExpired, OQueued, OCommitting (TxHash $ hashFixture 8), OCommitted commitFixture, ORegistering commitFixture (TxHash $ hashFixture 9), registered, taken, failed, ended]
    `shouldBe` [(PWaiting, True), (PUnpaid, True), (PClosed, False), (PQueued, True), (PCommitting, True), (PCommitted, True), (PRegistering, True), (PRegistered, False), (PTaken, False), (PFailed, True), (PEnded, False)]
  map (liveIn code) [taken, failed, registered, ended] `shouldBe` [(PTaken, False), (PFailed, True), (PRegistered, False), (PEnded, False)]

testQueueSettledHeld :: IO ()
testQueueSettledHeld = withServiceStore $ \st -> do
  placePaid st "r1" ownerA (order "alicebakery" 1) (at 60) `shouldReturn` Right ()
  r1 <- reg st "r1"
  write st r1 {nrPhase = OQueued} `shouldReturn` Written 2
  placePaid st "r2" ownerB (order "alicebakery" 2) (at 60) `shouldReturn` Right ()
  r2 <- reg st "r2"
  withTransaction st (\db -> (,) <$> queueSettled db r2 OQueued (at 1) <*> updateRegistration db r2 {nrPhase = OTaken (at 1)} (at 1))
    `shouldReturn` (Nothing, Written 2)
  nrPhase <$> reg st "r2" `shouldReturn` OTaken (at 1)
  placePaid st "r3" ownerB (order "bobsbakery" 3) (at 60) `shouldReturn` Right ()
  r3 <- reg st "r3"
  withTransaction st (\db -> queueSettled db r3 OQueued (at 1)) `shouldReturn` Just (Written 2)
  nrPhase <$> reg st "r3" `shouldReturn` OQueued

testLatePayment :: IO ()
testLatePayment = withServiceStore $ \st -> do
  let o = order "alicebakery" 1
      o' = o {ofCommitment = hashFixture 2, ofSealed = "new"}
  placePaid st "r1" ownerA o (at 60) `shouldReturn` Right ()
  closed <- reg st "r1"
  withTransaction st (\db -> closeOverdue db closed (at 61)) `shouldReturn` Just 2
  r1 <- reg st "r1"
  write st r1 {nrPhase = OQueued} `shouldReturn` NotLive
  reg st "r1" `shouldReturn` r1
  placePaid st "r2" ownerA o' (at 120) `shouldReturn` Right ()
  write st r1 {nrPhase = OQueued} `shouldReturn` NotLive
  reg st "r1" `shouldReturn` r1
  nrPhase <$> reg st "r2" `shouldReturn` OUnpaid (InvoiceId "inv-r2")
  write st r1 {nrVersion = 1, nrPhase = OQueued} `shouldReturn` VersionChanged

testWriteMeetsLiveOrder :: IO ()
testWriteMeetsLiveOrder = withServiceStore $ \st -> do
  let held = order "bobsbakery" 2
  placePaid st "r1" ownerA (order "alicebakery" 1) (at 60) `shouldReturn` Right ()
  placePaid st "r2" ownerA held (at 60) `shouldReturn` Right ()
  placePaid st "r3" ownerB (order "carolsbakery" 3) (at 60) `shouldReturn` Right ()
  r1 <- reg st "r1"
  write st r1 {nrPhase = OFailed (at 1) FRRegistryRefused} `shouldReturn` Written 2
  failed <- reg st "r1"
  let select o = withTransaction st $ \db -> selectRegistration db failed o reveal (DeclarationVersion 1) (at 6)
  select held {ofCommitment = hashFixture 4} `shouldReturn` LiveOrderExists
  r3 <- reg st "r3"
  select (order "carolsbakery" 5) {ofCommitment = nrCommitment r3} `shouldReturn` LiveOrderExists
  reg st "r1" `shouldReturn` failed
  select (order "davesbakery" 6) `shouldReturn` Written 3

testSelectRegistration :: IO ()
testSelectRegistration = withServiceStore $ \st -> do
  let o = order "alicebakery" 1
      o' = (order "alicebakers" 2) {ofAgreedTerms = agreed (communityTermsPrefix <> plainTerms)}
  placePaid st "r1" ownerA o (at 60) `shouldReturn` Right ()
  r <- reg st "r1"
  let failed =
        r
          { nrPhase = OFailed (at 5) FRRegistryRefused,
            nrReveal = Just reveal,
            nrHistory = TxHistory {thCommitTx = Just $ TxHash $ hashFixture 8, thRegisterTx = Just $ TxHash $ hashFixture 9}
          }
  write st failed `shouldReturn` Written 2
  let selected = reveal {rvLabel = "alicebakers", rvSecret = hashFixture 12}
      attempt = NameAttempt {naTx = RTRegister, naStage = ASSent, naReason = "mined with status 0", naAt = at 5}
      failedSend = withTransaction st $ \db -> recordAttempt db (RegistrationId "r1") True attempt
  failedSend `shouldReturn` 1
  failedSend `shouldReturn` 2
  withTransaction st (\db -> selectRegistration db failed {nrVersion = 2} o' selected (DeclarationVersion 2) (at 6)) `shouldReturn` Written 3
  nrLastAttempt <$> reg st "r1" `shouldReturn` Nothing
  failedSend `shouldReturn` 1
  nrLastAttempt <$> reg st "r1" `shouldReturn` Just attempt
  r' <- reg st "r1"
  r'
    `shouldBe` r
      { nrVersion = 3,
        nrLabelHash = ofLabelHash o',
        nrCommitment = ofCommitment o',
        nrSealed = ofSealed o',
        nrAgreedTerms = ofAgreedTerms o',
        nrPhase = OQueued,
        nrReveal = Just selected,
        nrUpdatedAt = at 6,
        nrSelectedAt = Just (at 6),
        nrLastAttempt = Just attempt,
        nrDeclaration = Just $ DeclarationVersion 2
      }
  withTransaction st (\db -> selectRegistration db failed {nrVersion = 2} o reveal (DeclarationVersion 1) (at 7)) `shouldReturn` VersionChanged

testSameSecondOrder :: IO ()
testSameSecondOrder = withServiceStore $ \st -> do
  let o = order "alicebakery" 1
      ids = ["r2", "r3", "r1"]
  forM_ (zip ids [10 ..]) $ \(rid, n) -> do
    placePaid st rid ownerA (order ("alicebakery" <> rid) n) (at 60) `shouldReturn` Right ()
    r <- reg st rid
    write st r {nrPhase = OQueued} `shouldReturn` Written 2
  map nrId <$> withTransaction st (`findRegistrations` ownerA) `shouldReturn` map RegistrationId ["r1", "r3", "r2"]
  withTransaction st activeRegistrations `shouldReturn` map RegistrationId ["r1", "r2", "r3"]
  forM_ ["r5", "r4"] $ \rid -> do
    placePaid st rid ownerB o (at 60) `shouldReturn` Right ()
    r <- reg st rid
    withTransaction st (\db -> closeOverdue db r (at 61)) `shouldReturn` Just 2
  found <- withTransaction st $ \db -> getRegistrationByOrderHash db (orderHash ownerB o (OTInvoice btc price))
  nrId <$> found `shouldBe` Just (RegistrationId "r4")

testLabelRegistering :: IO ()
testLabelRegistering = withServiceStore $ \st -> do
  let o = order "alicebakery" 1
      holder = withTransaction st $ \db -> labelHolder db (ofLabelHash o)
  placePaid st "r2" ownerB (order "alicebakery" 2) (at 60) `shouldReturn` Right ()
  holder `shouldReturn` Nothing
  code <- issue st 1 usable
  placeCode st "r1" ownerA o code `shouldReturn` Right ()
  holder `shouldReturn` Just (RegistrationId "r1")
  forM_ [OCommitting (TxHash $ hashFixture 8), OCommitted commitFixture, ORegistering commitFixture $ TxHash $ hashFixture 9, OFailed (at 3) FRRegistryRefused] $ \phase -> do
    r <- reg st "r1"
    void $ write st r {nrPhase = phase}
    holder `shouldReturn` Just (RegistrationId "r1")
    r2 <- reg st "r2"
    write st r2 {nrPhase = OQueued} `shouldThrow` anyException
  forM_ [OTaken (at 4), ORegistered (RoundedSystemTime 1861833600) Nothing (at 4), OEnded] $ \phase -> do
    r <- reg st "r1"
    write st r {nrPhase = phase} `shouldNotReturn` VersionChanged
    holder `shouldReturn` Nothing

testActive :: IO ()
testActive = withServiceStore $ \st -> do
  let phases = [OUnpaid (InvoiceId "inv-r1"), OQueued, OCommitting (TxHash $ hashFixture 8), OCommitted commitFixture, ORegistering commitFixture (TxHash $ hashFixture 9), ORegistered (RoundedSystemTime 1861833600) Nothing (at 3), OTaken (at 2), OFailed (at 2) FRRegistryRefused, OClosed ICExpired, OEnded]
  forM_ (zip [1 ..] phases) $ \(i, phase) -> do
    let rid = "r" <> T.pack (show i)
    placePaid st rid ownerA (order ("alicebakery" <> T.pack (show i)) i) (at 60) `shouldReturn` Right ()
    r <- reg st rid
    void $ write st r {nrPhase = phase}
  active <- withTransaction st activeRegistrations
  phasesOf <- mapM (fmap (namePhase . nrPhase) . reg st . (\(RegistrationId rid) -> rid)) active
  sort (map fromEnum phasesOf) `shouldBe` map fromEnum [PQueued, PCommitting, PCommitted, PRegistering]

testUnpaidCleanup :: IO ()
testUnpaidCleanup = withServiceStore $ \st -> do
  placePaid st "old" ownerA (order "alicebakery" 1) (at 60) `shouldReturn` Right ()
  placePaid st "funded" ownerA (order "bobsbakery" 2) (at 60) `shouldReturn` Right ()
  placePaid st "queued" ownerA (order "carolsbakery" 3) (at 60) `shouldReturn` Right ()
  placePaid st "open" ownerA (order "davesbakery" 4) (at 120) `shouldReturn` Right ()
  withTransaction st $ \db -> insertPayment db "inv-funded"
  r <- reg st "queued"
  void $ write st r {nrPhase = OQueued}
  candidates <- withTransaction st $ \db -> unpaidCleanupCandidates db (at 61)
  map (\(RegistrationId rid, InvoiceId invId, ref) -> (rid, invId, ref)) candidates `shouldBe` [("old", "inv-old", "ref-inv-old")]
  withTransaction st (\db -> mapM (deleteUnpaidRegistration db . RegistrationId) ["old", "funded", "queued", "old"]) `shouldReturn` [Right (), Left CKPaid, Left CKPaid, Left CKGone]
  withTransaction st (\db -> getRegistration db (RegistrationId "old")) `shouldReturn` Nothing
  invoiceCount st "inv-old" `shouldReturn` 0
  invoiceCount st "inv-funded" `shouldReturn` 1
  nrPhase <$> reg st "funded" `shouldReturn` OUnpaid (InvoiceId "inv-funded")

insertPayment :: DB.Connection -> Text -> IO ()
insertPayment db invId =
  DB.execute
    db
    "INSERT INTO sx_badge_service_payments (payment_id, invoice_id, provider, status, created_at, updated_at) VALUES (?,?,?,?,?,?)"
    (invId, invId, "crypto" :: Text, "pending" :: Text, t0, t0)

invoiceCount :: DBStore -> Text -> IO Int
invoiceCount st invId = withTransaction st $ \db ->
  DB.query db "SELECT COUNT(*) FROM sx_badge_service_invoices WHERE invoice_id = ?" (Only invId) >>= \case
    [Only n] -> pure n
    rows -> fail $ "count: " <> show (length rows) <> " rows"

testMonthCandidates :: IO ()
testMonthCandidates = withServiceStore $ \st -> do
  codes <- mapM (\n -> issue st n usable) [1 .. 6]
  forM_ (zip3 ["queued", "failed", "committing", "ended", "taken", "recent"] [1 ..] codes) $ \(rid, n, code) ->
    placeCode st rid ownerA (order ("alicebakery" <> rid) n) code `shouldReturn` Right ()
  let phaseAs rid phase = reg st rid >>= \r -> void (write st r {nrPhase = phase})
  phaseAs "failed" $ OFailed (at 1) FRRegistryRefused
  phaseAs "committing" $ OCommitting $ TxHash $ hashFixture 8
  phaseAs "ended" $ OFailed (at 2) FRMonthEnded
  phaseAs "taken" $ OTaken (at 3)
  withTransaction st $ \db -> DB.execute db "UPDATE sx_badge_service_name_registrations SET selected_at = ? WHERE registration_id = ?" (at 100, "recent" :: Text)
  withTransaction st (\db -> monthCandidates db (at 10)) `shouldReturn` [(RegistrationId "failed", t0), (RegistrationId "queued", t0)]

testIssueCode :: IO ()
testIssueCode = withServiceStore $ \st -> do
  code <- issue st 1 usable {npcMinLength = 6, npcYears = 5, npcPaymentStatus = CPSFree, npcExpiresAt = Just (at 100)}
  (pcMinLength code, pcYears code, pcPaymentStatus code, pcExpiresAt code, pcCreatedAt code) `shouldBe` (6, 5, CPSFree, Just (at 100), t0)
  withTransaction st (\db -> insertPrepaidCode db usable {npcCodeHash = hashFixture 1} t0) `shouldReturn` Left CodeHashTaken
  withTransaction st (\db -> getPrepaidCode db (hashFixture 1)) `shouldReturn` Just code

testIssuerStored :: IO ()
testIssuerStored = withServiceStore $ \st -> do
  withTransaction st $ \db ->
    DB.execute
      db
      "INSERT INTO sx_badge_service_name_prepaid_codes (code_hash, min_length, years, code_payment_status, created_at, issued_in_group) VALUES (?,?,?,?,?,1)"
      (DB.Binary (digestFixture 1), 8 :: Int, twoYears, CPSPaid, t0)
  void $ issue st 2 usable {npcIssuer = FromGroup}
  void $ issue st 3 usable
  withTransaction st (\db -> DB.query_ db "SELECT issued_in_group FROM sx_badge_service_name_prepaid_codes ORDER BY name_prepaid_code_id") `shouldReturn` [Only (1 :: Int), Only 1, Only 0]
  withTransaction st (`groupNameCodesIssuedSince` t0) `shouldReturn` 2

testReserveReleaseSpend :: IO ()
testReserveReleaseSpend = withServiceStore $ \st -> do
  PrepaidCode {pcId} <- issue st 1 usable
  placePaid st "r1" ownerA (order "alicebakery" 1) (at 60) `shouldReturn` Right ()
  placePaid st "r2" ownerB (order "bobsbakery" 2) (at 60) `shouldReturn` Right ()
  let r1 = RegistrationId "r1"
      r2 = RegistrationId "r2"
      run :: (DB.Connection -> IO a) -> IO a
      run = withTransaction st
  run (\db -> releasePrepaidCode db pcId r1) `shouldReturn` False
  run (\db -> reservePrepaidCode db pcId r1 (at 1)) `shouldReturn` True
  run (\db -> reservePrepaidCode db pcId r2 (at 1)) `shouldReturn` False
  run (\db -> releasePrepaidCode db pcId r2) `shouldReturn` False
  run (\db -> spendLandedPrepaidCode db pcId r2 (at 2)) `shouldReturn` False
  run (\db -> releasePrepaidCode db pcId r1) `shouldReturn` True
  run (\db -> reservePrepaidCode db pcId r2 (at 2)) `shouldReturn` True
  run (\db -> spendLandedPrepaidCode db pcId r2 (at 3)) `shouldReturn` True
  run (\db -> releasePrepaidCode db pcId r2) `shouldReturn` False
  run (\db -> reservePrepaidCode db pcId r1 (at 4)) `shouldReturn` False
  run (\db -> spendLandedPrepaidCode db pcId r2 (at 4)) `shouldReturn` False
  spent <- run $ \db -> getPrepaidCodeById db pcId
  (pcReservedBy spent, pcSpentAt spent) `shouldBe` (Just r2, Just (at 3))

testReserveRefused :: IO ()
testReserveRefused = withServiceStore $ \st -> do
  placePaid st "r1" ownerA (order "alicebakery" 1) (at 60) `shouldReturn` Right ()
  unpaid <- issue st 1 usable {npcPaymentStatus = CPSUnpaid}
  expired <- issue st 2 usable {npcExpiresAt = Just (at 10)}
  revoked <- issue st 3 usable
  free <- issue st 4 usable {npcPaymentStatus = CPSFree, npcExpiresAt = Just (at 30)}
  fst <$> withTransaction st (\db -> revokePrepaidCode db (pcCodeHash revoked) t0) `shouldReturn` Revoked (pcId revoked)
  let reserve code = withTransaction st $ \db -> reservePrepaidCode db (pcId code) (RegistrationId "r1") (at 20)
  mapM reserve [unpaid, expired, revoked] `shouldReturn` [False, False, False]
  reserve free `shouldReturn` True
  placePaid st "r2" ownerB (order "bobsbakery" 2) (at 60) `shouldReturn` Right ()
  held <- issue st 5 usable {npcExpiresAt = Just (at 30)}
  let reserveHeld n = withTransaction st $ \db -> reservePrepaidCode db (pcId held) (RegistrationId "r2") (at n)
  mapM reserveHeld [20, 40] `shouldReturn` [True, True]
  fst <$> withTransaction st (\db -> revokePrepaidCode db (pcCodeHash held) (at 41)) `shouldReturn` Revoked (pcId held)
  reserveHeld 42 `shouldReturn` False

testOneCodePerRegistration :: IO ()
testOneCodePerRegistration = withServiceStore $ \st -> do
  first <- issue st 1 usable
  second <- issue st 2 usable
  placeCode st "r1" ownerA (order "alicebakery" 1) first `shouldReturn` Right ()
  withTransaction st (\db -> reservePrepaidCode db (pcId second) (RegistrationId "r1") t0) `shouldThrow` anyException
  free <- withTransaction st $ \db -> getPrepaidCodeById db (pcId second)
  pcReservedBy free `shouldBe` Nothing

testRevoke :: IO ()
testRevoke = withServiceStore $ \st -> do
  reserved <- issue st 1 usable
  spent <- issue st 2 usable
  unused <- issue st 3 usable
  placeCode st "r1" ownerA (order "alicebakery" 1) reserved `shouldReturn` Right ()
  placeCode st "r2" ownerA (order "bobsbakery" 2) spent `shouldReturn` Right ()
  withTransaction st (\db -> spendLandedPrepaidCode db (pcId spent) (RegistrationId "r2") t0) `shouldReturn` True
  let revoke code = fst <$> withTransaction st (\db -> revokePrepaidCode db (pcCodeHash code) (at 1))
  revoke reserved `shouldReturn` Revoked (pcId reserved)
  revoke unused `shouldReturn` Revoked (pcId unused)
  revoke unused `shouldReturn` AlreadyRevoked (pcId unused)
  revoke spent `shouldReturn` AlreadyRedeemed
  withTransaction st (\db -> revokePrepaidCode db (hashFixture 9) t0) `shouldReturn` (NoSuchCode, Nothing)
  held <- withTransaction st $ \db -> getPrepaidCodeById db (pcId reserved)
  (pcReservedBy held, pcRevokedAt held) `shouldBe` (Just (RegistrationId "r1"), Just (at 1))
  withTransaction st (`getPrepaidCodeById` 999) `shouldThrow` (\(BrokenInvariant _) -> True)

-- | An edit of one change at nonce 4.
newEdit :: Address -> Word8 -> RecordChange -> NewRecordEdit
newEdit owner n change =
  NewRecordEdit
    { nreLabelHash = labelHash "alicebakery",
      nreOwner = owner,
      nreChanges = signedAt 4 change :| [],
      nreBodyHash = hashFixture n
    }

-- | The edit with its one change at this nonce.
atNonce :: Word64 -> NewRecordEdit -> NewRecordEdit
atNonce nonce edit@NewRecordEdit {nreChanges = change :| _} = edit {nreChanges = change {scNonce = nonce} :| []}

signedAt :: Word64 -> RecordChange -> SignedChange
signedAt scNonce scChange = SignedChange {scChange, scNonce, scDeadline = RoundedSystemTime 1792832400, scSignature = signature}

setChannel, setContact :: RecordChange
setChannel = RCSetText LKChannel "https://smp9.simplex.im/c#abc"
setContact = RCSetText LKContact "https://smp8.simplex.im/a#abc"

testTransactions :: IO ()
testTransactions = withServiceStore $ \st -> do
  code <- issue st 1 usable
  placeCode st "r1" ownerA (order "alicebakery" 1) code `shouldReturn` Right ()
  Just editId <- withTransaction st $ \db -> insertRecordEdit db (newEdit ownerA 20 setChannel) t0
  let r1 = RegistrationId "r1"
      tx :: Word8 -> NewTransaction
      tx n = NewTransaction {ntxRaw = digestFixture (n + 100), ntxHash = TxHash $ hashFixture n, ntxNonce = fromIntegral n}
  [commitId, _, registerId] <- withTransaction st $ \db ->
    sequence [insertTransaction db (TxRegistration RTCommit r1) (tx 2) (at 1), insertTransaction db (TxEdit editId) (tx 1) (at 2), insertTransaction db (TxRegistration RTRegister r1) (tx 3) (at 3)]
  unsettled <- withTransaction st pendingTransactions
  map (\NameTransaction {ntFor, ntNonce, ntState} -> (ntFor, ntNonce, ntState)) unsettled
    `shouldBe` [(TxEdit editId, 1, TxPending), (TxRegistration RTCommit r1, 2, TxPending), (TxRegistration RTRegister r1, 3, TxPending)]
  map ntRaw unsettled `shouldBe` map (\n -> digestFixture (n + 100)) [1, 2, 3]
  let outcome n from settlement = withTransaction st $ \db -> recordTransactionOutcome db (TxHash $ hashFixture n) from settlement
  outcome 2 TSPending (TSMinedAt 77) `shouldReturn` True
  outcome 1 TSPending (TSRevertedAt 78) `shouldReturn` True
  outcome 50 TSPending (TSMinedAt 79) `shouldReturn` False
  outcome 3 TSMined TSDroppedTx `shouldReturn` False
  map ntFor <$> withTransaction st pendingTransactions `shouldReturn` [TxRegistration RTRegister r1]
  ofRegistration <- withTransaction st $ \db -> registrationTransactions db r1
  map (\NameTransaction {ntId, ntFor, ntState, ntSentAt} -> (ntId, ntFor, ntState, ntSentAt)) ofRegistration
    `shouldBe` [(commitId, TxRegistration RTCommit r1, TxSettled (TSMinedAt 77), at 1), (registerId, TxRegistration RTRegister r1, TxPending, at 3)]
  map ntState <$> withTransaction st (\db -> editTransactions db editId) `shouldReturn` [TxSettled (TSRevertedAt 78)]
  _ <- withTransaction st $ \db -> insertTransaction db (TxRegistration RTAccept r1) (tx 4) (at 4)
  map ntFor <$> withTransaction st pendingTransactions `shouldReturn` [TxRegistration RTRegister r1, TxRegistration RTAccept r1]

testTransactionFromStatus :: IO ()
testTransactionFromStatus = withServiceStore $ \st -> do
  code <- issue st 1 usable
  placeCode st "r1" ownerA (order "alicebakery" 1) code `shouldReturn` Right ()
  let outcome from settlement = withTransaction st $ \db -> recordTransactionOutcome db (TxHash $ hashFixture 2) from settlement
      current = withTransaction st $ \db -> map ntState <$> registrationTransactions db (RegistrationId "r1")
  void $ withTransaction st $ \db -> insertTransaction db (TxRegistration RTCommit $ RegistrationId "r1") NewTransaction {ntxRaw = "raw", ntxHash = TxHash $ hashFixture 2, ntxNonce = 0} t0
  outcome TSPending (TSMinedAt 77) `shouldReturn` True
  outcome TSPending TSDroppedTx `shouldReturn` False
  current `shouldReturn` [TxSettled (TSMinedAt 77)]
  outcome TSMined TSDroppedTx `shouldReturn` True
  current `shouldReturn` [TxSettled TSDroppedTx]

testEditNonceUnique :: IO ()
testEditNonceUnique = withServiceStore $ \st -> do
  let run action = withTransaction st action
  Just first <- run $ \db -> insertRecordEdit db (newEdit ownerA 1 setChannel) t0
  run (\db -> insertRecordEdit db (newEdit ownerA 2 setContact) t0) `shouldReturn` Nothing
  Just other <- run $ \db -> insertRecordEdit db (newEdit ownerB 3 setChannel) t0
  other `shouldNotBe` first
  run (\db -> settleRecordEdit db first (EOReverted $ Just RNSignatureExpired)) `shouldReturn` True
  Just second <- run $ \db -> insertRecordEdit db (newEdit ownerA 2 setContact) (at 1)
  fmap reState <$> run (\db -> getRecordEditByBody db (hashFixture 1)) `shouldReturn` Just (ESSettled (EOReverted $ Just RNSignatureExpired))
  run (\db -> settleRecordEdit db second (EOApplied Nothing)) `shouldReturn` True
  run (\db -> insertRecordEdit db (newEdit ownerA 5 setChannel) (at 2)) `shouldReturn` Nothing

testSettleEdit :: IO ()
testSettleEdit = withServiceStore $ \st -> do
  Just editId <- withTransaction st $ \db -> insertRecordEdit db (newEdit ownerA 1 setChannel) t0
  withTransaction st (\db -> settleRecordEdit db editId (EOApplied $ Just $ TxHash $ hashFixture 9)) `shouldReturn` True
  withTransaction st (\db -> settleRecordEdit db editId (EOReverted Nothing)) `shouldReturn` False
  edit <- withTransaction st $ \db -> getRecordEdit db editId
  edit
    `shouldBe` Just
      RecordEdit
        { reId = editId,
          reLabelHash = labelHash "alicebakery",
          reOwner = ownerA,
          reChanges = signedAt 4 setChannel :| [],
          reBodyHash = hashFixture 1,
          reState = ESSettled (EOApplied $ Just $ TxHash $ hashFixture 9),
          reCreatedAt = t0
        }

testTwoChangeEdit :: IO ()
testTwoChangeEdit = withServiceStore $ \st -> do
  let run action = withTransaction st action
      changes = signedAt 4 setContact :| [(signedAt 5 setChannel) {scDeadline = RoundedSystemTime 1792832460}]
  Just editId <- run $ \db -> insertRecordEdit db (newEdit ownerA 1 setContact) {nreChanges = changes} t0
  fmap reChanges <$> run (\db -> getRecordEdit db editId) `shouldReturn` Just changes
  fmap reChanges <$> run (\db -> getRecordEditByBody db (hashFixture 1)) `shouldReturn` Just changes
  -- the first nonce is the edit's: another edit starting there waits for it to settle
  run (\db -> insertRecordEdit db (newEdit ownerA 2 setChannel) t0) `shouldReturn` Nothing
  changeRows st `shouldReturn` 2

testDeleteUnsentChanges :: IO ()
testDeleteUnsentChanges = withServiceStore $ \st -> do
  let changes = signedAt 4 setContact :| [signedAt 5 setChannel]
  Just editId <- withTransaction st $ \db -> insertRecordEdit db (newEdit ownerA 1 setContact) {nreChanges = changes} t0
  withTransaction st $ \db -> deleteUnsentEdit db editId
  withTransaction st (\db -> getRecordEdit db editId) `shouldReturn` Nothing
  changeRows st `shouldReturn` 0

changeRows :: DBStore -> IO Int
changeRows st = withTransaction st $ \db -> do
  [Only n] <- DB.query_ db "SELECT count(*) FROM sx_badge_service_name_record_changes"
  pure n

testRelayedEditTimes :: IO ()
testRelayedEditTimes = withServiceStore $ \st -> do
  [_, Just minedId, Just revertedId, _] <- forM (zip [1 ..] [0, 10, 20, 30]) $ \(n, m) ->
    withTransaction st $ \db -> insertRecordEdit db (atNonce (fromIntegral n) $ newEdit ownerA n setChannel) (at m)
  withTransaction st $ \db -> do
    settleRecordEdit db minedId (EOApplied Nothing) `shouldReturn` True
    settleRecordEdit db revertedId (EOReverted Nothing) `shouldReturn` True
  withTransaction st (\db -> void $ insertRecordEdit db (atNonce 9 $ newEdit ownerA 9 setChannel) {nreLabelHash = labelHash "bobsbakery"} (at 15))
  withTransaction st (\db -> relayedEditTimes db (labelHash "alicebakery") (at 5)) `shouldReturn` [at 10, at 20, at 30]
