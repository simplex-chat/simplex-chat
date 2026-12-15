{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module StoreService.Store.Postgres.Migrations (storeServiceSchemaMigrations, schemaMigrations, servicePrefix, withPrefix) where

import Data.List (sortOn)
import Data.Text (Text)
import Simplex.Chat.Store.Postgres.Migrations.M20260915_user_badges (badgeSchema, badgeSchemaDown, withPrefix)
import Simplex.Messaging.Agent.Store.Shared (Migration (..))
import Text.RawString.QQ (r)

storeServiceSchemaMigrations :: [Migration]
storeServiceSchemaMigrations = sortOn name $ map migration schemaMigrations
  where
    migration (name, up, down) = Migration {name, up, down}

schemaMigrations :: [(String, Text, Maybe Text)]
schemaMigrations =
  [ ("20260915_badge_service_schema", m20260915_badge_service_schema, Just down_m20260915_badge_service_schema),
    ("20260918_badge_group_ops", m20260918_badge_group_ops, Just down_m20260918_badge_group_ops),
    ("20260925_badge_store_receipts", m20260925_badge_store_receipts, Just down_m20260925_badge_store_receipts),
    ("20261012_badge_subscriptions", m20261012_badge_subscriptions, Just down_m20261012_badge_subscriptions),
    ("20261013_names", m20261013_names, Just down_m20261013_names),
    ("20261202_names_sale", m20261202_names_sale, Just down_m20261202_names_sale),
    ("20261206_sanctions", m20261206_sanctions, Just down_m20261206_sanctions),
    ("20261207_payer_screening", m20261207_payer_screening, Just down_m20261207_payer_screening),
    ("20261216_payer_checks", m20261216_payer_checks, Just down_m20261216_payer_checks)
  ]

-- | The client tables share this database, so the service tables are the same names behind a prefix.
servicePrefix :: Text
servicePrefix = "sx_badge_service_"

m20260915_badge_service_schema :: Text
m20260915_badge_service_schema =
  badgeSchema servicePrefix
    <> withPrefix
      servicePrefix
      -- The payment columns are added to @payments, which badgeSchema owns. crypto_paid,
      -- crypto_due and paid_in_full record the provider's own figures: it applies a payment
      -- tolerance and adds a network fee after a partial payment, so what is owed and whether
      -- an invoice is settled are its verdicts, not amounts recomputable from what we store.
      [r|
ALTER TABLE @payments ADD COLUMN crypto_paid TEXT;

ALTER TABLE @payments ADD COLUMN crypto_due TEXT;

ALTER TABLE @payments ADD COLUMN paid_in_full SMALLINT NOT NULL DEFAULT 0;

CREATE TABLE @badge_codes(
  badge_code_id BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  code_hash BYTEA NOT NULL,
  badge_type TEXT NOT NULL,
  months SMALLINT NOT NULL,
  code_payment_status TEXT NOT NULL,
  redeemed_at TIMESTAMPTZ,
  expires_at TIMESTAMPTZ,
  revoked_at TIMESTAMPTZ,
  created_at TIMESTAMPTZ NOT NULL,
  UNIQUE(code_hash)
);

ALTER TABLE @badge_purchases ADD COLUMN badge_code_id BIGINT REFERENCES @badge_codes;

CREATE UNIQUE INDEX @idx_badge_purchases_code ON @badge_purchases(badge_code_id);

CREATE TABLE @badge_code_invoices(
  invoice_id TEXT NOT NULL PRIMARY KEY REFERENCES @invoices ON DELETE CASCADE,
  badge_code_id BIGINT NOT NULL REFERENCES @badge_codes,
  price_id TEXT NOT NULL REFERENCES @badge_prices,
  offer_id TEXT REFERENCES @badge_offers,
  provider_ref TEXT NOT NULL,
  created_at TIMESTAMPTZ NOT NULL
);

CREATE INDEX @idx_badge_code_invoices_offer ON @badge_code_invoices(offer_id);

CREATE INDEX @idx_badge_code_invoices_price ON @badge_code_invoices(price_id);

-- provider_ref is the provider's own id for the invoice; unique so a webhook or poller read
-- resolves a payment to exactly one invoice.
CREATE UNIQUE INDEX @idx_badge_code_invoices_provider_ref ON @badge_code_invoices(provider_ref);
|]
    -- Two filters run on every poller pass and neither may read the whole table, or the pass
    -- lengthens for as long as the service keeps selling: the expiry sweep, on (status, expires_at),
    -- and the read lane, which takes a window of created_at. Status leads the first because it is
    -- matched by equality there; the second matches it with <>, which no index can seek, so it seeks
    -- the window and filters what little that leaves.
    <> withPrefix
      servicePrefix
      [r|
CREATE INDEX @idx_invoices_status_expires_at ON @invoices(status, expires_at);

CREATE INDEX @idx_invoices_created ON @invoices(created_at);
|]

down_m20260915_badge_service_schema :: Text
down_m20260915_badge_service_schema =
  withPrefix
    servicePrefix
    [r|
DROP INDEX @idx_invoices_created;
DROP INDEX @idx_invoices_status_expires_at;

DROP INDEX @idx_badge_code_invoices_provider_ref;
DROP INDEX @idx_badge_code_invoices_offer;
DROP INDEX @idx_badge_code_invoices_price;
DROP TABLE @badge_code_invoices;

DROP INDEX @idx_badge_purchases_code;
|]
    <> badgeSchemaDown servicePrefix
    <> withPrefix
      servicePrefix
      [r|
DROP TABLE @badge_codes;
|]

m20260918_badge_group_ops :: Text
m20260918_badge_group_ops =
  withPrefix
    servicePrefix
    [r|
CREATE TABLE @group(
  group_id BIGINT NOT NULL PRIMARY KEY,
  group_link TEXT NOT NULL,
  owner_bootstrapped SMALLINT NOT NULL DEFAULT 0,
  created_at TIMESTAMPTZ NOT NULL
);

ALTER TABLE @badge_codes ADD COLUMN redeem_limit INTEGER NOT NULL DEFAULT 1;

ALTER TABLE @badge_codes ADD COLUMN redeem_count INTEGER NOT NULL DEFAULT 0;

ALTER TABLE @badge_codes ADD COLUMN group_item_id BIGINT;

ALTER TABLE @badge_codes ADD COLUMN group_item_sent_at TIMESTAMPTZ;

-- Redemptions made before this migration must count against the new limit, or every code
-- redeemed already would read as unspent and could be redeemed once more.
UPDATE @badge_codes SET redeem_count = 1 WHERE redeemed_at IS NOT NULL;

DROP INDEX @idx_badge_purchases_code;

CREATE INDEX @idx_badge_purchases_code ON @badge_purchases(badge_code_id);
|]

-- The index stays non-unique, since a multi-use code may already have several purchases.
down_m20260918_badge_group_ops :: Text
down_m20260918_badge_group_ops =
  withPrefix
    servicePrefix
    [r|
ALTER TABLE @badge_codes DROP COLUMN group_item_sent_at;
ALTER TABLE @badge_codes DROP COLUMN group_item_id;
ALTER TABLE @badge_codes DROP COLUMN redeem_count;
ALTER TABLE @badge_codes DROP COLUMN redeem_limit;
DROP TABLE @group;
|]

m20260925_badge_store_receipts :: Text
m20260925_badge_store_receipts =
  withPrefix
    servicePrefix
    -- The unique provider_ref is what makes one store transaction fund one purchase: presented twice
    -- at once, or under two keys, only one insert of its payment succeeds.
    [r|
DROP INDEX @idx_payments_provider_ref;

CREATE UNIQUE INDEX @idx_payments_provider_ref ON @payments(provider, provider_ref);

ALTER TABLE @badge_purchases ADD COLUMN payment_id TEXT REFERENCES @payments;

CREATE UNIQUE INDEX @idx_badge_purchases_payment ON @badge_purchases(payment_id);

ALTER TABLE @badge_ledger ADD COLUMN payment_id TEXT REFERENCES @payments;

CREATE INDEX @idx_badge_ledger_payment ON @badge_ledger(payment_id);
|]

down_m20260925_badge_store_receipts :: Text
down_m20260925_badge_store_receipts =
  withPrefix
    servicePrefix
    [r|
DROP INDEX @idx_badge_ledger_payment;

ALTER TABLE @badge_ledger DROP COLUMN payment_id;

DROP INDEX @idx_badge_purchases_payment;

ALTER TABLE @badge_purchases DROP COLUMN payment_id;

DROP INDEX @idx_payments_provider_ref;

CREATE INDEX @idx_payments_provider_ref ON @payments(provider, provider_ref);
|]

m20261012_badge_subscriptions :: Text
m20261012_badge_subscriptions =
  withPrefix
    servicePrefix
    -- provider_token is a Play purchase token, a bearer secret: it is kept only for a subscription, which Play is asked about again.
    [r|
CREATE TABLE @subscription_charges(
  charge_id TEXT NOT NULL PRIMARY KEY,
  payment_id TEXT NOT NULL REFERENCES @payments ON DELETE CASCADE,
  provider_charge_ref TEXT NOT NULL,
  plan_id TEXT NOT NULL,
  period_start TIMESTAMPTZ NOT NULL,
  period_end TIMESTAMPTZ NOT NULL,
  amount BIGINT,
  currency TEXT,
  created_at TIMESTAMPTZ NOT NULL,
  UNIQUE(payment_id, provider_charge_ref)
);

ALTER TABLE @badge_ledger ADD COLUMN charge_id TEXT REFERENCES @subscription_charges;

CREATE UNIQUE INDEX @idx_badge_ledger_charge ON @badge_ledger(charge_id, badge_purchase_id);

ALTER TABLE @badge_ledger ADD COLUMN from_purchase_id BIGINT REFERENCES @badge_purchases;

ALTER TABLE @badge_ledger ADD COLUMN to_purchase_id BIGINT REFERENCES @badge_purchases;

CREATE INDEX @idx_badge_ledger_from_purchase ON @badge_ledger(from_purchase_id);

CREATE INDEX @idx_badge_ledger_to_purchase ON @badge_ledger(to_purchase_id);

ALTER TABLE @payments ADD COLUMN subscription_state TEXT;

ALTER TABLE @payments ADD COLUMN subscription_checked_at TIMESTAMPTZ;

ALTER TABLE @payments ADD COLUMN provider_token TEXT;

ALTER TABLE @payments ADD COLUMN rebound_at TIMESTAMPTZ;

ALTER TABLE @payments DROP COLUMN subscription_renews_at;

ALTER TABLE @payments DROP COLUMN grace_until;

ALTER TABLE @payments DROP COLUMN cancelled;
|]

down_m20261012_badge_subscriptions :: Text
down_m20261012_badge_subscriptions =
  withPrefix
    servicePrefix
    [r|
ALTER TABLE @payments ADD COLUMN subscription_renews_at TIMESTAMPTZ;

ALTER TABLE @payments ADD COLUMN grace_until TIMESTAMPTZ;

ALTER TABLE @payments ADD COLUMN cancelled SMALLINT NOT NULL DEFAULT 0;

ALTER TABLE @payments DROP COLUMN rebound_at;

ALTER TABLE @payments DROP COLUMN provider_token;

ALTER TABLE @payments DROP COLUMN subscription_checked_at;

ALTER TABLE @payments DROP COLUMN subscription_state;

DROP INDEX @idx_badge_ledger_to_purchase;

DROP INDEX @idx_badge_ledger_from_purchase;

ALTER TABLE @badge_ledger DROP COLUMN to_purchase_id;

ALTER TABLE @badge_ledger DROP COLUMN from_purchase_id;

DROP INDEX @idx_badge_ledger_charge;

ALTER TABLE @badge_ledger DROP COLUMN charge_id;

DROP TABLE @subscription_charges;
|]

-- A registration is live as Names.Store's orderLive decides.
-- reserved_by is added after the registrations table, which references the codes table.
-- A balance's amount = credited - refunded, less the prices of the names selected for its taken order and the cents taken back at reversals.
-- Crypto is counted in integer units (satoshi, piconero), so every sum is exact; rates are decimal text, never summed.
-- invoiced_units is the crypto a payment's invoice asks, network fee included, which late and overpaid crypto is a price share of.
m20261013_names :: Text
m20261013_names =
  withPrefix
    servicePrefix
    [r|
CREATE TABLE @name_prepaid_codes(
  name_prepaid_code_id BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  code_hash BYTEA NOT NULL,
  min_length INTEGER NOT NULL,
  years INTEGER NOT NULL,
  code_payment_status TEXT NOT NULL,
  reserved_at TIMESTAMPTZ,
  spent_at TIMESTAMPTZ,
  revoked_at TIMESTAMPTZ,
  expires_at TIMESTAMPTZ,
  created_at TIMESTAMPTZ NOT NULL,
  issued_in_group SMALLINT NOT NULL DEFAULT 0,
  UNIQUE(code_hash)
);

CREATE TABLE @name_registrations(
  name_registration_id BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  registration_id TEXT NOT NULL,
  version BIGINT NOT NULL,
  label_hash BYTEA NOT NULL,
  length INTEGER NOT NULL,
  duration BIGINT NOT NULL,
  owner BYTEA NOT NULL,
  commitment BYTEA NOT NULL,
  sealed TEXT NOT NULL,
  agreed_terms TEXT NOT NULL,
  phase TEXT NOT NULL,
  years INTEGER NOT NULL,
  price INTEGER NOT NULL,
  method TEXT,
  name_prepaid_code_id BIGINT REFERENCES @name_prepaid_codes(name_prepaid_code_id),
  dispute_days INTEGER NOT NULL,
  label TEXT,
  secret BYTEA,
  contact_link TEXT,
  channel_link TEXT,
  intent_nonce BIGINT,
  intent_deadline BIGINT,
  intent_signature BYTEA,
  accept_terms BYTEA,
  accept_nonce BIGINT,
  accept_signature BYTEA,
  commit_tx BYTEA,
  commit_block BIGINT,
  register_tx BYTEA,
  reveal_after BIGINT,
  reveal_before BIGINT,
  expires_at BIGINT,
  dispute_until BIGINT,
  registered_at TIMESTAMPTZ,
  taken_at TIMESTAMPTZ,
  failed_at TIMESTAMPTZ,
  fail_reason TEXT,
  closed_by TEXT,
  live SMALLINT NOT NULL,
  order_hash BYTEA NOT NULL,
  settled_at TIMESTAMPTZ,
  selected_at TIMESTAMPTZ,
  unregistered_alerted_at TIMESTAMPTZ,
  failed_dry_runs INTEGER NOT NULL DEFAULT 0,
  failed_sends INTEGER NOT NULL DEFAULT 0,
  last_attempt_tx TEXT,
  last_attempt_stage TEXT,
  last_attempt_reason TEXT,
  last_attempt_at TIMESTAMPTZ,
  read_at TIMESTAMPTZ NOT NULL,
  created_at TIMESTAMPTZ NOT NULL,
  updated_at TIMESTAMPTZ NOT NULL,
  UNIQUE(registration_id)
);

ALTER TABLE @name_prepaid_codes ADD COLUMN reserved_by TEXT REFERENCES @name_registrations(registration_id);

CREATE UNIQUE INDEX @idx_name_prepaid_codes_reserved_by ON @name_prepaid_codes(reserved_by);

CREATE UNIQUE INDEX @idx_name_registrations_live_commitment ON @name_registrations(commitment) WHERE live = 1;

CREATE UNIQUE INDEX @idx_name_registrations_live_owner_label ON @name_registrations(owner, label_hash) WHERE live = 1;

CREATE UNIQUE INDEX @idx_name_registrations_held_label ON @name_registrations(label_hash) WHERE live = 1 AND phase <> 'unpaid';

CREATE INDEX @idx_name_registrations_label_phase ON @name_registrations(label_hash, phase);

CREATE INDEX @idx_name_registrations_owner ON @name_registrations(owner, created_at);

CREATE INDEX @idx_name_registrations_phase ON @name_registrations(phase, created_at);

CREATE INDEX @idx_name_registrations_order_hash ON @name_registrations(order_hash);

CREATE INDEX @idx_name_registrations_prepaid_code ON @name_registrations(name_prepaid_code_id);

CREATE TABLE @name_balances(
  registration_id TEXT NOT NULL PRIMARY KEY REFERENCES @name_registrations(registration_id),
  amount INTEGER NOT NULL CHECK (amount >= 0),
  credited INTEGER NOT NULL DEFAULT 0 CHECK (credited >= 0),
  refunded INTEGER NOT NULL DEFAULT 0 CHECK (refunded >= 0),
  refunded_at TIMESTAMPTZ,
  created_at TIMESTAMPTZ NOT NULL,
  updated_at TIMESTAMPTZ NOT NULL
);

-- late_support says why a closed order's late money will not be credited by itself:
-- high_speed, units, rate_floor, unconfirmed or no_confirmation. It is never cleared.
CREATE TABLE @name_invoices(
  invoice_id TEXT NOT NULL PRIMARY KEY REFERENCES @invoices(invoice_id) ON DELETE CASCADE,
  registration_id TEXT NOT NULL REFERENCES @name_registrations(registration_id) ON DELETE CASCADE,
  late_alerted_at TIMESTAMPTZ,
  late_alerted_units BIGINT,
  late_support TEXT,
  reversal_count INTEGER NOT NULL DEFAULT 0,
  last_reversal_event TEXT,
  last_reversal_cents INTEGER,
  reversed_cents INTEGER NOT NULL DEFAULT 0,
  created_at TIMESTAMPTZ NOT NULL
);

CREATE UNIQUE INDEX @idx_name_invoices_registration ON @name_invoices(registration_id);

ALTER TABLE @payments ADD COLUMN confirmed_amount INTEGER NOT NULL DEFAULT 0;

ALTER TABLE @payments ADD COLUMN received_units BIGINT;

ALTER TABLE @payments ADD COLUMN confirmed_units BIGINT;

ALTER TABLE @payments ADD COLUMN invoiced_units BIGINT;

ALTER TABLE @payments ADD COLUMN invoice_rate TEXT;

-- The poller's credit pass reads the overpaid payments on every pass.
CREATE INDEX @idx_payments_overpaid ON @payments(invoice_id) WHERE received_units > invoiced_units;

CREATE TABLE @name_late_credits(
  name_late_credit_id BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  invoice_id TEXT NOT NULL REFERENCES @invoices(invoice_id),
  credit_no INTEGER NOT NULL,
  registration_id TEXT NOT NULL REFERENCES @name_registrations(registration_id),
  units BIGINT,
  invoice_rate TEXT,
  current_rate TEXT,
  rate_used TEXT,
  cents INTEGER NOT NULL CHECK (cents >= 0),
  created_at TIMESTAMPTZ NOT NULL,
  UNIQUE(invoice_id, credit_no)
);

CREATE INDEX @idx_name_late_credits_registration ON @name_late_credits(registration_id);

CREATE TABLE @name_record_edits(
  name_record_edit_id BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  label_hash BYTEA NOT NULL,
  owner BYTEA NOT NULL,
  nonce BIGINT NOT NULL,
  body_hash BYTEA NOT NULL,
  state TEXT NOT NULL,
  revert TEXT,
  mined_tx BYTEA,
  created_at TIMESTAMPTZ NOT NULL
);

-- A reverted edit keeps its row for its repeats while a new body reuses the nonce.
CREATE UNIQUE INDEX @idx_name_record_edits_owner_nonce ON @name_record_edits(owner, nonce) WHERE state IN ('pending', 'mined');

CREATE INDEX @idx_name_record_edits_body_hash ON @name_record_edits(body_hash);

CREATE INDEX @idx_name_record_edits_label_created ON @name_record_edits(label_hash, created_at);

-- An edit is one request of the page, relayed as one transaction; its signed changes are its rows here, one per nonce.
CREATE TABLE @name_record_changes(
  name_record_edit_id BIGINT NOT NULL REFERENCES @name_record_edits(name_record_edit_id) ON DELETE CASCADE,
  nonce BIGINT NOT NULL,
  record_key TEXT NOT NULL,
  record_value TEXT NOT NULL,
  deadline BIGINT NOT NULL,
  signature BYTEA NOT NULL,
  PRIMARY KEY (name_record_edit_id, nonce)
);

CREATE TABLE @name_transactions(
  name_transaction_id BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  registration_id TEXT REFERENCES @name_registrations(registration_id),
  name_record_edit_id BIGINT REFERENCES @name_record_edits(name_record_edit_id),
  kind TEXT NOT NULL,
  raw BYTEA NOT NULL,
  tx_hash BYTEA NOT NULL,
  registrar_nonce BIGINT NOT NULL,
  sent_at TIMESTAMPTZ NOT NULL,
  mined_block BIGINT,
  status TEXT NOT NULL,
  CHECK ((registration_id IS NULL) <> (name_record_edit_id IS NULL)),
  UNIQUE(tx_hash)
);

CREATE INDEX @idx_name_transactions_registration ON @name_transactions(registration_id);

CREATE INDEX @idx_name_transactions_edit ON @name_transactions(name_record_edit_id);

CREATE INDEX @idx_name_transactions_status ON @name_transactions(status, registrar_nonce);

CREATE TABLE @name_terms(
  terms_hash BYTEA NOT NULL PRIMARY KEY,
  terms_text BYTEA NOT NULL
);

ALTER TABLE @invoices ADD COLUMN product TEXT NOT NULL DEFAULT 'badge';

ALTER TABLE @invoices ADD COLUMN provider_ref TEXT NOT NULL DEFAULT '';

UPDATE @invoices i SET provider_ref = ci.provider_ref FROM @badge_code_invoices ci WHERE ci.invoice_id = i.invoice_id;

ALTER TABLE @invoices ALTER COLUMN provider_ref DROP DEFAULT;

CREATE UNIQUE INDEX @idx_invoices_provider_ref ON @invoices(provider_ref);
|]

-- A table another table's foreign key references cannot be dropped, so reserved_by goes first.
-- The name orders' invoices go with them, except those with a payment, which stay for the accounts.
down_m20261013_names :: Text
down_m20261013_names =
  withPrefix
    servicePrefix
    [r|
DROP INDEX @idx_invoices_provider_ref;
ALTER TABLE @invoices DROP COLUMN provider_ref;
ALTER TABLE @invoices DROP COLUMN product;

DROP TABLE @name_terms;

DROP INDEX @idx_name_transactions_status;
DROP INDEX @idx_name_transactions_edit;
DROP INDEX @idx_name_transactions_registration;
DROP TABLE @name_transactions;

DROP TABLE @name_record_changes;

DROP INDEX @idx_name_record_edits_label_created;
DROP INDEX @idx_name_record_edits_body_hash;
DROP INDEX @idx_name_record_edits_owner_nonce;
DROP TABLE @name_record_edits;

DROP INDEX @idx_name_late_credits_registration;
DROP TABLE @name_late_credits;

DROP INDEX @idx_payments_overpaid;
ALTER TABLE @payments DROP COLUMN invoice_rate;
ALTER TABLE @payments DROP COLUMN invoiced_units;
ALTER TABLE @payments DROP COLUMN confirmed_units;
ALTER TABLE @payments DROP COLUMN received_units;
ALTER TABLE @payments DROP COLUMN confirmed_amount;

DELETE FROM @invoices WHERE invoice_id IN (
  SELECT ni.invoice_id FROM @name_invoices ni
  WHERE NOT EXISTS (SELECT 1 FROM @payments p WHERE p.invoice_id = ni.invoice_id)
);
DROP INDEX @idx_name_invoices_registration;
DROP TABLE @name_invoices;

DROP TABLE @name_balances;

DROP INDEX @idx_name_registrations_prepaid_code;
DROP INDEX @idx_name_registrations_order_hash;
DROP INDEX @idx_name_registrations_phase;
DROP INDEX @idx_name_registrations_owner;
DROP INDEX @idx_name_registrations_label_phase;
DROP INDEX @idx_name_registrations_held_label;
DROP INDEX @idx_name_registrations_live_owner_label;
DROP INDEX @idx_name_registrations_live_commitment;
DROP INDEX @idx_name_prepaid_codes_reserved_by;
ALTER TABLE @name_prepaid_codes DROP COLUMN reserved_by;
DROP TABLE @name_registrations;

DROP TABLE @name_prepaid_codes;
|]

m20261202_names_sale :: Text
m20261202_names_sale =
  withPrefix
    servicePrefix
    [r|
CREATE TABLE @name_sale(
  sale_on SMALLINT NOT NULL
);

INSERT INTO @name_sale (sale_on) VALUES (1);

ALTER TABLE @name_registrations ADD COLUMN tester_opens_at TIMESTAMPTZ;

DROP INDEX @idx_name_registrations_held_label;

CREATE UNIQUE INDEX @idx_name_registrations_held_label ON @name_registrations(label_hash) WHERE live = 1 AND phase NOT IN ('unpaid', 'waiting');
|]

down_m20261202_names_sale :: Text
down_m20261202_names_sale =
  withPrefix
    servicePrefix
    [r|
DELETE FROM @name_registrations r
WHERE r.method IS NOT NULL AND NOT EXISTS (SELECT 1 FROM @name_invoices ni WHERE ni.registration_id = r.registration_id);

DROP INDEX @idx_name_registrations_held_label;

CREATE UNIQUE INDEX @idx_name_registrations_held_label ON @name_registrations(label_hash) WHERE live = 1 AND phase <> 'unpaid';

ALTER TABLE @name_registrations DROP COLUMN tester_opens_at;

DROP TABLE @name_sale;
|]

m20261206_sanctions :: Text
m20261206_sanctions =
  withPrefix
    servicePrefix
    [r|
ALTER TABLE @name_registrations ADD COLUMN sanctions_read_at TIMESTAMPTZ;
|]

down_m20261206_sanctions :: Text
down_m20261206_sanctions =
  withPrefix
    servicePrefix
    [r|
ALTER TABLE @name_registrations DROP COLUMN sanctions_read_at;
|]

m20261207_payer_screening :: Text
m20261207_payer_screening =
  withPrefix
    servicePrefix
    [r|
ALTER TABLE @invoices ADD COLUMN screening_since TIMESTAMPTZ;
ALTER TABLE @invoices ADD COLUMN screened_at TIMESTAMPTZ;
ALTER TABLE @invoices ADD COLUMN sanctions_read_at TIMESTAMPTZ;
ALTER TABLE @invoices ADD COLUMN held_for TEXT;
CREATE INDEX @idx_invoices_screening ON @invoices(screening_since) WHERE screening_since IS NOT NULL AND screened_at IS NULL;
|]

down_m20261207_payer_screening :: Text
down_m20261207_payer_screening =
  withPrefix
    servicePrefix
    [r|
DROP INDEX @idx_invoices_screening;
ALTER TABLE @invoices DROP COLUMN held_for;
ALTER TABLE @invoices DROP COLUMN sanctions_read_at;
ALTER TABLE @invoices DROP COLUMN screened_at;
ALTER TABLE @invoices DROP COLUMN screening_since;
|]

m20261216_payer_checks :: Text
m20261216_payer_checks =
  withPrefix
    servicePrefix
    [r|
CREATE TABLE @chain_log_cursors(
  source BYTEA NOT NULL PRIMARY KEY,
  last_block BIGINT NOT NULL
);

CREATE TABLE @eth_payments(
  tx_hash BYTEA NOT NULL,
  log_index BIGINT NOT NULL,
  controller BYTEA NOT NULL,
  kind TEXT NOT NULL,
  label TEXT NOT NULL,
  recorded BYTEA NOT NULL,
  sender BYTEA NOT NULL,
  cost TEXT NOT NULL,
  block_number BIGINT NOT NULL,
  paid_at TIMESTAMPTZ NOT NULL,
  PRIMARY KEY (tx_hash, log_index)
);

CREATE TABLE @screening_reports(
  subject TEXT NOT NULL,
  address TEXT NOT NULL,
  entries TEXT NOT NULL,
  reported_at TIMESTAMPTZ NOT NULL,
  PRIMARY KEY (subject, address)
);

ALTER TABLE @invoices ADD COLUMN payers_due_since TIMESTAMPTZ;
CREATE INDEX @idx_invoices_payers_due ON @invoices(payers_due_since) WHERE payers_due_since IS NOT NULL;
UPDATE @invoices SET payers_due_since = now()
WHERE payment_crypto_currency = 'btc' AND screening_since IS NULL AND status IN ('paid', 'expired')
  AND invoice_id IN (SELECT invoice_id FROM @payments);
|]

down_m20261216_payer_checks :: Text
down_m20261216_payer_checks =
  withPrefix
    servicePrefix
    [r|
DROP INDEX @idx_invoices_payers_due;
ALTER TABLE @invoices DROP COLUMN payers_due_since;
DROP TABLE @screening_reports;
DROP TABLE @eth_payments;
DROP TABLE @chain_log_cursors;
|]

{- TODO [badges] deferred with the draft in M20260915_user_badges, service only.

ALTER TABLE @payments ADD COLUMN receipt_hash BYTEA;

-- down
ALTER TABLE @payments DROP COLUMN receipt_hash;
-}
