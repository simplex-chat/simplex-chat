{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.SQLite.Migrations.M20261208_name_orders where

import Database.SQLite.Simple (Query)
import Database.SQLite.Simple.QQ (sql)

m20261208_name_orders :: Query
m20261208_name_orders =
  [sql|
CREATE TABLE name_orders (
  name_order_id INTEGER PRIMARY KEY AUTOINCREMENT,
  user_id INTEGER REFERENCES users(user_id) ON DELETE SET NULL,
  wallet_account_id INTEGER NOT NULL REFERENCES wallet_accounts(wallet_account_id) ON DELETE CASCADE,
  address BLOB NOT NULL,
  simplex_domain TEXT NOT NULL,
  opens TEXT NOT NULL,
  contact_link TEXT,
  code TEXT,
  price INTEGER,
  years INTEGER NOT NULL,
  term_ends TEXT NOT NULL,
  terms TEXT NOT NULL,
  asked_terms TEXT,
  sent_order TEXT,
  stage TEXT NOT NULL,
  link_expires_at TEXT,
  registration_id TEXT,
  refusal TEXT,
  last_view TEXT,
  shown INTEGER NOT NULL DEFAULT 0,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL
) STRICT;

CREATE UNIQUE INDEX idx_name_orders_wallet_account_id ON name_orders(wallet_account_id);
CREATE UNIQUE INDEX idx_name_orders_registration_id ON name_orders(registration_id);
CREATE INDEX idx_name_orders_user_id ON name_orders(user_id);

ALTER TABLE wallet_seeds ADD COLUMN words_shown_at TEXT;
|]

down_m20261208_name_orders :: Query
down_m20261208_name_orders =
  [sql|
ALTER TABLE wallet_seeds DROP COLUMN words_shown_at;

DROP INDEX idx_name_orders_user_id;
DROP INDEX idx_name_orders_registration_id;
DROP INDEX idx_name_orders_wallet_account_id;

DROP TABLE name_orders;
|]
