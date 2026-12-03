{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.SQLite.Migrations.M20261203_submembers where

import Database.SQLite.Simple (Query)
import Database.SQLite.Simple.QQ (sql)

m20261203_submembers :: Query
m20261203_submembers =
  [sql|
ALTER TABLE group_members ADD COLUMN member_via_group_member_id INTEGER REFERENCES group_members(group_member_id) ON DELETE SET NULL;

CREATE INDEX idx_group_members_member_via_group_member_id ON group_members(member_via_group_member_id);
|]

down_m20261203_submembers :: Query
down_m20261203_submembers =
  [sql|
UPDATE group_members SET member_status = 'removed'
WHERE member_via_group_member_id IN (SELECT group_member_id FROM group_members WHERE member_category = 'user');

UPDATE group_members SET member_status = 'announced'
WHERE member_via_group_member_id IS NOT NULL AND member_status = 'connected';

UPDATE chat_items SET group_member_id = NULL
WHERE item_sent = 1 AND group_member_id IS NOT NULL;

DROP INDEX idx_group_members_member_via_group_member_id;

ALTER TABLE group_members DROP COLUMN member_via_group_member_id;
|]
