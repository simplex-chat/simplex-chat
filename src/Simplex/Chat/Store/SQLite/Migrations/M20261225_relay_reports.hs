{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.SQLite.Migrations.M20261225_relay_reports where

import Database.SQLite.Simple (Query)
import Database.SQLite.Simple.QQ (sql)

m20261225_relay_reports :: Query
m20261225_relay_reports =
  [sql|
ALTER TABLE users ADD COLUMN relay_operators_group_id INTEGER REFERENCES groups ON DELETE SET NULL;
ALTER TABLE users ADD COLUMN relay_operators_group_owner_set_up INTEGER NOT NULL DEFAULT 0;

CREATE INDEX idx_users_relay_operators_group_id ON users(relay_operators_group_id);

ALTER TABLE groups ADD COLUMN relay_report_send_order INTEGER;
ALTER TABLE groups ADD COLUMN relay_delivery_suspended INTEGER NOT NULL DEFAULT 0;
ALTER TABLE groups ADD COLUMN public_group_reported_at TEXT;

ALTER TABLE group_members ADD COLUMN report_received_at TEXT;

ALTER TABLE group_relays ADD COLUMN delivery_suspended INTEGER NOT NULL DEFAULT 0;

CREATE TABLE public_group_reports(
  group_id INTEGER PRIMARY KEY REFERENCES groups ON DELETE CASCADE,
  shared_msg_id BLOB NOT NULL,
  reason TEXT NOT NULL,
  report_text TEXT NOT NULL,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL
) STRICT;

CREATE TABLE public_group_report_relays(
  group_id INTEGER NOT NULL REFERENCES public_group_reports ON DELETE CASCADE,
  group_member_id INTEGER NOT NULL REFERENCES group_members ON DELETE CASCADE,
  report_status TEXT NOT NULL,
  via_proxy INTEGER,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  PRIMARY KEY(group_id, group_member_id)
) STRICT;

CREATE INDEX idx_public_group_report_relays_group_member_id ON public_group_report_relays(group_member_id);
|]

down_m20261225_relay_reports :: Query
down_m20261225_relay_reports =
  [sql|
DROP INDEX idx_public_group_report_relays_group_member_id;
DROP TABLE public_group_report_relays;
DROP TABLE public_group_reports;

ALTER TABLE group_relays DROP COLUMN delivery_suspended;

ALTER TABLE group_members DROP COLUMN report_received_at;

ALTER TABLE groups DROP COLUMN public_group_reported_at;
ALTER TABLE groups DROP COLUMN relay_delivery_suspended;
ALTER TABLE groups DROP COLUMN relay_report_send_order;

DROP INDEX idx_users_relay_operators_group_id;
ALTER TABLE users DROP COLUMN relay_operators_group_owner_set_up;
ALTER TABLE users DROP COLUMN relay_operators_group_id;
|]
