{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.Postgres.Migrations.M20261225_relay_reports where

import Data.Text (Text)
import Text.RawString.QQ (r)

m20261225_relay_reports :: Text
m20261225_relay_reports =
  [r|
ALTER TABLE users ADD COLUMN relay_operators_group_id BIGINT REFERENCES groups ON DELETE SET NULL;
ALTER TABLE users ADD COLUMN relay_operators_group_owner_set_up SMALLINT NOT NULL DEFAULT 0;

CREATE INDEX idx_users_relay_operators_group_id ON users(relay_operators_group_id);

ALTER TABLE groups ADD COLUMN relay_report_send_order BIGINT;
ALTER TABLE groups ADD COLUMN relay_delivery_suspended SMALLINT NOT NULL DEFAULT 0;
ALTER TABLE groups ADD COLUMN public_group_reported_at TIMESTAMPTZ;

ALTER TABLE group_members ADD COLUMN report_accepted_at TIMESTAMPTZ;

ALTER TABLE group_relays ADD COLUMN delivery_suspended SMALLINT NOT NULL DEFAULT 0;

CREATE TABLE public_group_reports(
  group_id BIGINT PRIMARY KEY REFERENCES groups ON DELETE CASCADE,
  shared_msg_id BYTEA NOT NULL,
  reason TEXT NOT NULL,
  report_text TEXT NOT NULL,
  created_at TIMESTAMPTZ NOT NULL,
  updated_at TIMESTAMPTZ NOT NULL
);

CREATE TABLE public_group_report_relays(
  group_id BIGINT NOT NULL REFERENCES public_group_reports ON DELETE CASCADE,
  group_member_id BIGINT NOT NULL REFERENCES group_members ON DELETE CASCADE,
  report_status TEXT NOT NULL,
  via_proxy SMALLINT,
  created_at TIMESTAMPTZ NOT NULL,
  updated_at TIMESTAMPTZ NOT NULL,
  PRIMARY KEY(group_id, group_member_id)
);

CREATE INDEX idx_public_group_report_relays_group_member_id ON public_group_report_relays(group_member_id);
|]

down_m20261225_relay_reports :: Text
down_m20261225_relay_reports =
  [r|
DROP INDEX idx_public_group_report_relays_group_member_id;
DROP TABLE public_group_report_relays;
DROP TABLE public_group_reports;

ALTER TABLE group_relays DROP COLUMN delivery_suspended;

ALTER TABLE group_members DROP COLUMN report_accepted_at;

ALTER TABLE groups DROP COLUMN public_group_reported_at;
ALTER TABLE groups DROP COLUMN relay_delivery_suspended;
ALTER TABLE groups DROP COLUMN relay_report_send_order;

DROP INDEX idx_users_relay_operators_group_id;
ALTER TABLE users DROP COLUMN relay_operators_group_owner_set_up;
ALTER TABLE users DROP COLUMN relay_operators_group_id;
|]
