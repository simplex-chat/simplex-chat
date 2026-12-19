{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module StoreService.Store.SQLite.Migrations (storeServiceSchemaMigrations, schemaMigrations, servicePrefix, withPrefix) where

import Data.List (sortOn)
import Data.Text (Text)
import Database.SQLite.Simple (Query (..))
import Database.SQLite.Simple.QQ (sql)
import Simplex.Chat.Store.SQLite.Migrations.M20260915_user_badges (badgeSchema, badgeSchemaDown, withPrefix)
import Simplex.Messaging.Agent.Store.Shared (Migration (..))

storeServiceSchemaMigrations :: [Migration]
storeServiceSchemaMigrations = sortOn name $ map migration schemaMigrations
  where
    migration (name, up, down) = Migration {name, up = fromQuery up, down = fromQuery <$> down}

schemaMigrations :: [(String, Query, Maybe Query)]
schemaMigrations =
  [ ("20260915_badge_service_schema", m20260915_badge_service_schema, Just down_m20260915_badge_service_schema),
    ("20260918_badge_group_ops", m20260918_badge_group_ops, Just down_m20260918_badge_group_ops),
    ("20260925_badge_store_receipts", m20260925_badge_store_receipts, Just down_m20260925_badge_store_receipts),
    ("20261012_badge_subscriptions", m20261012_badge_subscriptions, Just down_m20261012_badge_subscriptions),
    ("20261013_names", m20261013_names, Just down_m20261013_names),
    ("20261215_name_moves", m20261215_name_moves, Just down_m20261215_name_moves)
  ]

-- | The client tables share this database, so the service tables are the same names behind a prefix.
servicePrefix :: Text
servicePrefix = "sx_badge_service_"

m20260915_badge_service_schema :: Query
m20260915_badge_service_schema =
  badgeSchema servicePrefix
    <> withPrefix
      servicePrefix
      -- The payment columns are added to @payments, which badgeSchema owns. crypto_paid,
      -- crypto_due and paid_in_full record the provider's own figures: it applies a payment
      -- tolerance and adds a network fee after a partial payment, so what is owed and whether
      -- an invoice is settled are its verdicts, not amounts recomputable from what we store.
      [sql|
ALTER TABLE @payments ADD COLUMN crypto_paid TEXT;

ALTER TABLE @payments ADD COLUMN crypto_due TEXT;

ALTER TABLE @payments ADD COLUMN paid_in_full INTEGER NOT NULL DEFAULT 0;

CREATE TABLE @badge_codes(
  badge_code_id INTEGER PRIMARY KEY AUTOINCREMENT,
  code_hash BLOB NOT NULL,
  badge_type TEXT NOT NULL,
  months INTEGER NOT NULL,
  code_payment_status TEXT NOT NULL,
  redeemed_at TEXT,
  expires_at TEXT,
  revoked_at TEXT,
  created_at TEXT NOT NULL,
  UNIQUE(code_hash)
) STRICT;

ALTER TABLE @badge_purchases ADD COLUMN badge_code_id INTEGER REFERENCES @badge_codes;

CREATE UNIQUE INDEX @idx_badge_purchases_code ON @badge_purchases(badge_code_id);

CREATE TABLE @badge_code_invoices(
  invoice_id TEXT NOT NULL PRIMARY KEY REFERENCES @invoices ON DELETE CASCADE,
  badge_code_id INTEGER NOT NULL REFERENCES @badge_codes,
  price_id TEXT NOT NULL REFERENCES @badge_prices,
  offer_id TEXT REFERENCES @badge_offers,
  provider_ref TEXT NOT NULL,
  created_at TEXT NOT NULL
) STRICT;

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
      [sql|
CREATE INDEX @idx_invoices_status_expires_at ON @invoices(status, expires_at);

CREATE INDEX @idx_invoices_created ON @invoices(created_at);
|]

down_m20260915_badge_service_schema :: Query
down_m20260915_badge_service_schema =
  withPrefix
    servicePrefix
    [sql|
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
      [sql|
DROP TABLE @badge_codes;
|]

m20260918_badge_group_ops :: Query
m20260918_badge_group_ops =
  withPrefix
    servicePrefix
    [sql|
CREATE TABLE @group(
  group_id INTEGER NOT NULL PRIMARY KEY,
  group_link TEXT NOT NULL,
  owner_bootstrapped INTEGER NOT NULL DEFAULT 0,
  created_at TEXT NOT NULL
) STRICT;

ALTER TABLE @badge_codes ADD COLUMN redeem_limit INTEGER NOT NULL DEFAULT 1;

ALTER TABLE @badge_codes ADD COLUMN redeem_count INTEGER NOT NULL DEFAULT 0;

ALTER TABLE @badge_codes ADD COLUMN group_item_id INTEGER;

ALTER TABLE @badge_codes ADD COLUMN group_item_sent_at TEXT;

-- Redemptions made before this migration must count against the new limit, or every code
-- redeemed already would read as unspent and could be redeemed once more.
UPDATE @badge_codes SET redeem_count = 1 WHERE redeemed_at IS NOT NULL;

DROP INDEX @idx_badge_purchases_code;

CREATE INDEX @idx_badge_purchases_code ON @badge_purchases(badge_code_id);
|]

-- The index stays non-unique, since a multi-use code may already have several purchases.
down_m20260918_badge_group_ops :: Query
down_m20260918_badge_group_ops =
  withPrefix
    servicePrefix
    [sql|
ALTER TABLE @badge_codes DROP COLUMN group_item_sent_at;
ALTER TABLE @badge_codes DROP COLUMN group_item_id;
ALTER TABLE @badge_codes DROP COLUMN redeem_count;
ALTER TABLE @badge_codes DROP COLUMN redeem_limit;
DROP TABLE @group;
|]

m20260925_badge_store_receipts :: Query
m20260925_badge_store_receipts =
  withPrefix
    servicePrefix
    -- The unique provider_ref is what makes one store transaction fund one purchase: presented twice
    -- at once, or under two keys, only one insert of its payment succeeds.
    [sql|
DROP INDEX @idx_payments_provider_ref;

CREATE UNIQUE INDEX @idx_payments_provider_ref ON @payments(provider, provider_ref);

ALTER TABLE @badge_purchases ADD COLUMN payment_id TEXT REFERENCES @payments;

CREATE UNIQUE INDEX @idx_badge_purchases_payment ON @badge_purchases(payment_id);

ALTER TABLE @badge_ledger ADD COLUMN payment_id TEXT REFERENCES @payments;

CREATE INDEX @idx_badge_ledger_payment ON @badge_ledger(payment_id);
|]

down_m20260925_badge_store_receipts :: Query
down_m20260925_badge_store_receipts =
  withPrefix
    servicePrefix
    [sql|
DROP INDEX @idx_badge_ledger_payment;

ALTER TABLE @badge_ledger DROP COLUMN payment_id;

DROP INDEX @idx_badge_purchases_payment;

ALTER TABLE @badge_purchases DROP COLUMN payment_id;

DROP INDEX @idx_payments_provider_ref;

CREATE INDEX @idx_payments_provider_ref ON @payments(provider, provider_ref);
|]

m20261012_badge_subscriptions :: Query
m20261012_badge_subscriptions =
  withPrefix
    servicePrefix
    -- provider_token is a Play purchase token, a bearer secret: it is kept only for a subscription, which Play is asked about again.
    [sql|
CREATE TABLE @subscription_charges(
  charge_id TEXT NOT NULL PRIMARY KEY,
  payment_id TEXT NOT NULL REFERENCES @payments ON DELETE CASCADE,
  provider_charge_ref TEXT NOT NULL,
  plan_id TEXT NOT NULL,
  period_start TEXT NOT NULL,
  period_end TEXT NOT NULL,
  amount INTEGER,
  currency TEXT,
  created_at TEXT NOT NULL,
  UNIQUE(payment_id, provider_charge_ref)
) STRICT;

ALTER TABLE @badge_ledger ADD COLUMN charge_id TEXT REFERENCES @subscription_charges;

CREATE UNIQUE INDEX @idx_badge_ledger_charge ON @badge_ledger(charge_id, badge_purchase_id);

ALTER TABLE @badge_ledger ADD COLUMN from_purchase_id INTEGER REFERENCES @badge_purchases;

ALTER TABLE @badge_ledger ADD COLUMN to_purchase_id INTEGER REFERENCES @badge_purchases;

CREATE INDEX @idx_badge_ledger_from_purchase ON @badge_ledger(from_purchase_id);

CREATE INDEX @idx_badge_ledger_to_purchase ON @badge_ledger(to_purchase_id);

ALTER TABLE @payments ADD COLUMN subscription_state TEXT;

ALTER TABLE @payments ADD COLUMN subscription_checked_at TEXT;

ALTER TABLE @payments ADD COLUMN provider_token TEXT;

ALTER TABLE @payments ADD COLUMN rebound_at TEXT;

ALTER TABLE @payments DROP COLUMN subscription_renews_at;

ALTER TABLE @payments DROP COLUMN grace_until;

ALTER TABLE @payments DROP COLUMN cancelled;
|]

down_m20261012_badge_subscriptions :: Query
down_m20261012_badge_subscriptions =
  withPrefix
    servicePrefix
    [sql|
ALTER TABLE @payments ADD COLUMN subscription_renews_at TEXT;

ALTER TABLE @payments ADD COLUMN grace_until TEXT;

ALTER TABLE @payments ADD COLUMN cancelled INTEGER NOT NULL DEFAULT 0;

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
m20261013_names :: Query
m20261013_names =
  withPrefix
    servicePrefix
    [sql|
CREATE TABLE @name_prepaid_codes(
  name_prepaid_code_id INTEGER PRIMARY KEY AUTOINCREMENT,
  code_hash BLOB NOT NULL,
  min_length INTEGER NOT NULL,
  years INTEGER NOT NULL,
  code_payment_status TEXT NOT NULL,
  reserved_at TEXT,
  spent_at TEXT,
  revoked_at TEXT,
  expires_at TEXT,
  created_at TEXT NOT NULL,
  issued_in_group INTEGER NOT NULL DEFAULT 0,
  UNIQUE(code_hash)
) STRICT;

CREATE TABLE @name_registrations(
  name_registration_id INTEGER PRIMARY KEY,
  registration_id TEXT NOT NULL,
  version INTEGER NOT NULL,
  label_hash BLOB NOT NULL,
  length INTEGER NOT NULL,
  duration INTEGER NOT NULL,
  owner BLOB NOT NULL,
  commitment BLOB NOT NULL,
  sealed TEXT NOT NULL,
  agreed_terms TEXT NOT NULL,
  phase TEXT NOT NULL,
  years INTEGER NOT NULL,
  price INTEGER NOT NULL,
  method TEXT,
  name_prepaid_code_id INTEGER REFERENCES @name_prepaid_codes(name_prepaid_code_id),
  dispute_days INTEGER NOT NULL,
  label TEXT,
  secret BLOB,
  contact_link TEXT,
  channel_link TEXT,
  intent_nonce INTEGER,
  intent_deadline INTEGER,
  intent_signature BLOB,
  accept_terms BLOB,
  accept_nonce INTEGER,
  accept_signature BLOB,
  commit_tx BLOB,
  commit_block INTEGER,
  register_tx BLOB,
  reveal_after INTEGER,
  reveal_before INTEGER,
  expires_at INTEGER,
  dispute_until INTEGER,
  registered_at TEXT,
  taken_at TEXT,
  failed_at TEXT,
  fail_reason TEXT,
  closed_by TEXT,
  live INTEGER NOT NULL,
  order_hash BLOB NOT NULL,
  settled_at TEXT,
  selected_at TEXT,
  unregistered_alerted_at TEXT,
  failed_dry_runs INTEGER NOT NULL DEFAULT 0,
  failed_sends INTEGER NOT NULL DEFAULT 0,
  last_attempt_tx TEXT,
  last_attempt_stage TEXT,
  last_attempt_reason TEXT,
  last_attempt_at TEXT,
  read_at TEXT NOT NULL,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  UNIQUE(registration_id)
) STRICT;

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
  refunded_at TEXT,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL
) STRICT;

-- late_support says why a closed order's late money will not be credited by itself:
-- high_speed, units, rate_floor, unconfirmed or no_confirmation. It is never cleared.
CREATE TABLE @name_invoices(
  invoice_id TEXT NOT NULL PRIMARY KEY REFERENCES @invoices(invoice_id) ON DELETE CASCADE,
  registration_id TEXT NOT NULL REFERENCES @name_registrations(registration_id) ON DELETE CASCADE,
  late_alerted_at TEXT,
  late_alerted_units INTEGER,
  late_support TEXT,
  reversal_count INTEGER NOT NULL DEFAULT 0,
  last_reversal_event TEXT,
  last_reversal_cents INTEGER,
  reversed_cents INTEGER NOT NULL DEFAULT 0,
  created_at TEXT NOT NULL
) STRICT;

CREATE UNIQUE INDEX @idx_name_invoices_registration ON @name_invoices(registration_id);

ALTER TABLE @payments ADD COLUMN confirmed_amount INTEGER NOT NULL DEFAULT 0;

ALTER TABLE @payments ADD COLUMN received_units INTEGER;

ALTER TABLE @payments ADD COLUMN confirmed_units INTEGER;

ALTER TABLE @payments ADD COLUMN invoiced_units INTEGER;

ALTER TABLE @payments ADD COLUMN invoice_rate TEXT;

-- The poller's credit pass reads the overpaid payments on every pass.
CREATE INDEX @idx_payments_overpaid ON @payments(invoice_id) WHERE received_units > invoiced_units;

CREATE TABLE @name_late_credits(
  name_late_credit_id INTEGER PRIMARY KEY AUTOINCREMENT,
  invoice_id TEXT NOT NULL REFERENCES @invoices(invoice_id),
  credit_no INTEGER NOT NULL,
  registration_id TEXT NOT NULL REFERENCES @name_registrations(registration_id),
  units INTEGER,
  invoice_rate TEXT,
  current_rate TEXT,
  rate_used TEXT,
  cents INTEGER NOT NULL CHECK (cents >= 0),
  created_at TEXT NOT NULL,
  UNIQUE(invoice_id, credit_no)
) STRICT;

CREATE INDEX @idx_name_late_credits_registration ON @name_late_credits(registration_id);

CREATE TABLE @name_record_edits(
  name_record_edit_id INTEGER PRIMARY KEY AUTOINCREMENT,
  label_hash BLOB NOT NULL,
  owner BLOB NOT NULL,
  nonce INTEGER NOT NULL,
  body_hash BLOB NOT NULL,
  state TEXT NOT NULL,
  revert TEXT,
  mined_tx BLOB,
  created_at TEXT NOT NULL
) STRICT;

-- A reverted edit keeps its row for its repeats while a new body reuses the nonce.
CREATE UNIQUE INDEX @idx_name_record_edits_owner_nonce ON @name_record_edits(owner, nonce) WHERE state IN ('pending', 'mined');

CREATE INDEX @idx_name_record_edits_body_hash ON @name_record_edits(body_hash);

CREATE INDEX @idx_name_record_edits_label_created ON @name_record_edits(label_hash, created_at);

-- An edit is one request of the page, relayed as one transaction; its signed changes are its rows here, one per nonce.
CREATE TABLE @name_record_changes(
  name_record_edit_id INTEGER NOT NULL REFERENCES @name_record_edits(name_record_edit_id) ON DELETE CASCADE,
  nonce INTEGER NOT NULL,
  record_key TEXT NOT NULL,
  record_value TEXT NOT NULL,
  deadline INTEGER NOT NULL,
  signature BLOB NOT NULL,
  PRIMARY KEY (name_record_edit_id, nonce)
) STRICT;

CREATE TABLE @name_transactions(
  name_transaction_id INTEGER PRIMARY KEY AUTOINCREMENT,
  registration_id TEXT REFERENCES @name_registrations(registration_id),
  name_record_edit_id INTEGER REFERENCES @name_record_edits(name_record_edit_id),
  kind TEXT NOT NULL,
  raw BLOB NOT NULL,
  tx_hash BLOB NOT NULL,
  registrar_nonce INTEGER NOT NULL,
  sent_at TEXT NOT NULL,
  mined_block INTEGER,
  status TEXT NOT NULL,
  CHECK ((registration_id IS NULL) <> (name_record_edit_id IS NULL)),
  UNIQUE(tx_hash)
) STRICT;

CREATE INDEX @idx_name_transactions_registration ON @name_transactions(registration_id);

CREATE INDEX @idx_name_transactions_edit ON @name_transactions(name_record_edit_id);

CREATE INDEX @idx_name_transactions_status ON @name_transactions(status, registrar_nonce);

CREATE TABLE @name_terms(
  terms_hash BLOB NOT NULL PRIMARY KEY,
  terms_text BLOB NOT NULL
) STRICT;

ALTER TABLE @invoices ADD COLUMN product TEXT NOT NULL DEFAULT 'badge';

ALTER TABLE @invoices ADD COLUMN provider_ref TEXT NOT NULL DEFAULT '';

UPDATE @invoices SET provider_ref = (SELECT ci.provider_ref FROM @badge_code_invoices ci WHERE ci.invoice_id = @invoices.invoice_id)
WHERE invoice_id IN (SELECT invoice_id FROM @badge_code_invoices);

CREATE UNIQUE INDEX @idx_invoices_provider_ref ON @invoices(provider_ref);
|]

-- SQLite refuses to drop a column in a foreign key, and dropping a table deletes its rows first,
-- so the codes' references to registrations are cleared before the registrations go.
-- The name orders' invoices go with them, except those with a payment, which stay for the accounts.
down_m20261013_names :: Query
down_m20261013_names =
  withPrefix
    servicePrefix
    [sql|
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
UPDATE @name_prepaid_codes SET reserved_by = NULL;
DROP TABLE @name_registrations;

DROP TABLE @name_prepaid_codes;
|]

-- A move's three intents are relayed in order, each a transaction of the move, so the transactions table
-- gains a third owner; SQLite changes no CHECK in place, so the table is copied into a new one.
m20261215_name_moves :: Query
m20261215_name_moves =
  withPrefix
    servicePrefix
    [sql|
CREATE TABLE @name_moves(
  name_move_id INTEGER PRIMARY KEY AUTOINCREMENT,
  label_hash BLOB NOT NULL,
  from_address BLOB NOT NULL,
  to_address BLOB NOT NULL,
  move TEXT NOT NULL,
  body_hash BLOB NOT NULL,
  step TEXT NOT NULL,
  state TEXT NOT NULL,
  revert TEXT,
  mined_tx BLOB,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  UNIQUE(body_hash)
) STRICT;

CREATE INDEX @idx_name_moves_state ON @name_moves(state);

CREATE TABLE @name_transactions_new(
  name_transaction_id INTEGER PRIMARY KEY AUTOINCREMENT,
  registration_id TEXT REFERENCES @name_registrations(registration_id),
  name_record_edit_id INTEGER REFERENCES @name_record_edits(name_record_edit_id),
  name_move_id INTEGER REFERENCES @name_moves(name_move_id),
  kind TEXT NOT NULL,
  raw BLOB NOT NULL,
  tx_hash BLOB NOT NULL,
  registrar_nonce INTEGER NOT NULL,
  sent_at TEXT NOT NULL,
  mined_block INTEGER,
  status TEXT NOT NULL,
  CHECK ((registration_id IS NOT NULL) + (name_record_edit_id IS NOT NULL) + (name_move_id IS NOT NULL) = 1),
  UNIQUE(tx_hash)
) STRICT;

INSERT INTO @name_transactions_new
  (name_transaction_id, registration_id, name_record_edit_id, kind, raw, tx_hash, registrar_nonce, sent_at, mined_block, status)
SELECT name_transaction_id, registration_id, name_record_edit_id, kind, raw, tx_hash, registrar_nonce, sent_at, mined_block, status
FROM @name_transactions;

DROP INDEX @idx_name_transactions_status;
DROP INDEX @idx_name_transactions_edit;
DROP INDEX @idx_name_transactions_registration;
DROP TABLE @name_transactions;
ALTER TABLE @name_transactions_new RENAME TO @name_transactions;

CREATE INDEX @idx_name_transactions_registration ON @name_transactions(registration_id);

CREATE INDEX @idx_name_transactions_edit ON @name_transactions(name_record_edit_id);

CREATE INDEX @idx_name_transactions_move ON @name_transactions(name_move_id);

CREATE INDEX @idx_name_transactions_status ON @name_transactions(status, registrar_nonce);
|]

down_m20261215_name_moves :: Query
down_m20261215_name_moves =
  withPrefix
    servicePrefix
    [sql|
CREATE TABLE @name_transactions_old(
  name_transaction_id INTEGER PRIMARY KEY AUTOINCREMENT,
  registration_id TEXT REFERENCES @name_registrations(registration_id),
  name_record_edit_id INTEGER REFERENCES @name_record_edits(name_record_edit_id),
  kind TEXT NOT NULL,
  raw BLOB NOT NULL,
  tx_hash BLOB NOT NULL,
  registrar_nonce INTEGER NOT NULL,
  sent_at TEXT NOT NULL,
  mined_block INTEGER,
  status TEXT NOT NULL,
  CHECK ((registration_id IS NULL) <> (name_record_edit_id IS NULL)),
  UNIQUE(tx_hash)
) STRICT;

INSERT INTO @name_transactions_old
  (name_transaction_id, registration_id, name_record_edit_id, kind, raw, tx_hash, registrar_nonce, sent_at, mined_block, status)
SELECT name_transaction_id, registration_id, name_record_edit_id, kind, raw, tx_hash, registrar_nonce, sent_at, mined_block, status
FROM @name_transactions
WHERE name_move_id IS NULL;

DROP INDEX @idx_name_transactions_status;
DROP INDEX @idx_name_transactions_move;
DROP INDEX @idx_name_transactions_edit;
DROP INDEX @idx_name_transactions_registration;
DROP TABLE @name_transactions;
ALTER TABLE @name_transactions_old RENAME TO @name_transactions;

CREATE INDEX @idx_name_transactions_registration ON @name_transactions(registration_id);

CREATE INDEX @idx_name_transactions_edit ON @name_transactions(name_record_edit_id);

CREATE INDEX @idx_name_transactions_status ON @name_transactions(status, registrar_nonce);

DROP INDEX @idx_name_moves_state;
DROP TABLE @name_moves;
|]

{- TODO [badges] deferred with the draft in M20260915_user_badges, service only.

ALTER TABLE @payments ADD COLUMN receipt_hash BLOB;

-- down
ALTER TABLE @payments DROP COLUMN receipt_hash;
-}
