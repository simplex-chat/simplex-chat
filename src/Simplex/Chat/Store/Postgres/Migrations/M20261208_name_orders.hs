{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.Postgres.Migrations.M20261208_name_orders where

import Data.Text (Text)
import Text.RawString.QQ (r)

m20261208_name_orders :: Text
m20261208_name_orders =
  [r|
CREATE TABLE name_orders (
  name_order_id BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  user_id BIGINT REFERENCES users(user_id) ON DELETE SET NULL,
  wallet_account_id BIGINT NOT NULL REFERENCES wallet_accounts(wallet_account_id) ON DELETE CASCADE,
  address BYTEA NOT NULL,
  simplex_domain TEXT NOT NULL,
  opens TEXT NOT NULL,
  contact_link TEXT,
  code TEXT,
  price BIGINT,
  years BIGINT NOT NULL,
  term_ends TIMESTAMPTZ NOT NULL,
  terms TEXT NOT NULL,
  asked_terms TEXT,
  sent_order TEXT,
  stage TEXT NOT NULL,
  link_expires_at TIMESTAMPTZ,
  registration_id TEXT,
  refusal TEXT,
  last_view TEXT,
  shown SMALLINT NOT NULL DEFAULT 0,
  created_at TIMESTAMPTZ NOT NULL,
  updated_at TIMESTAMPTZ NOT NULL
);

CREATE UNIQUE INDEX idx_name_orders_wallet_account_id ON name_orders(wallet_account_id);
CREATE UNIQUE INDEX idx_name_orders_registration_id ON name_orders(registration_id);
CREATE INDEX idx_name_orders_user_id ON name_orders(user_id);

ALTER TABLE wallet_seeds ADD COLUMN words_shown_at TIMESTAMPTZ;
|]

down_m20261208_name_orders :: Text
down_m20261208_name_orders =
  [r|
ALTER TABLE wallet_seeds DROP COLUMN words_shown_at;

DROP INDEX idx_name_orders_user_id;
DROP INDEX idx_name_orders_registration_id;
DROP INDEX idx_name_orders_wallet_account_id;

DROP TABLE name_orders;
|]
