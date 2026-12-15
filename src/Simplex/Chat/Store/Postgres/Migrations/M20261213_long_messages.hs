{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.Postgres.Migrations.M20261213_long_messages where

import Data.Text (Text)
import Text.RawString.QQ (r)

m20261213_long_messages :: Text
m20261213_long_messages =
  [r|
ALTER TABLE chat_items ADD COLUMN parts_expected TEXT;

CREATE INDEX idx_chat_items_contacts_parts_expected ON chat_items(user_id, contact_id) WHERE parts_expected IS NOT NULL;

CREATE INDEX idx_chat_items_groups_parts_expected ON chat_items(user_id, group_id, group_member_id, forwarded_by_group_member_id) WHERE parts_expected IS NOT NULL;
|]

down_m20261213_long_messages :: Text
down_m20261213_long_messages =
  [r|
DROP INDEX idx_chat_items_groups_parts_expected;

DROP INDEX idx_chat_items_contacts_parts_expected;

ALTER TABLE chat_items DROP COLUMN parts_expected;
|]
