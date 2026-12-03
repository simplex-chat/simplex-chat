{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.Postgres.Migrations.M20261203_submembers where

import Data.Text (Text)
import Text.RawString.QQ (r)

m20261203_submembers :: Text
m20261203_submembers =
  [r|
ALTER TABLE group_members ADD COLUMN member_via_group_member_id BIGINT REFERENCES group_members(group_member_id) ON DELETE SET NULL;

CREATE INDEX idx_group_members_member_via_group_member_id ON group_members(member_via_group_member_id);
|]

down_m20261203_submembers :: Text
down_m20261203_submembers =
  [r|
UPDATE group_members SET member_status = 'removed'
WHERE member_via_group_member_id IN (SELECT group_member_id FROM group_members WHERE member_category = 'user');

UPDATE group_members SET member_status = 'announced'
WHERE member_via_group_member_id IS NOT NULL AND member_status = 'connected';

UPDATE chat_items SET group_member_id = NULL
WHERE item_sent = 1 AND group_member_id IS NOT NULL;

DROP INDEX idx_group_members_member_via_group_member_id;

ALTER TABLE group_members DROP COLUMN member_via_group_member_id;
|]
