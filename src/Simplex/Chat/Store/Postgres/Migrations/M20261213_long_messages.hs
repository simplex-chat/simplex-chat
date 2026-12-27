{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.Postgres.Migrations.M20261213_long_messages where

import Data.Text (Text)
import Text.RawString.QQ (r)

m20261213_long_messages :: Text
m20261213_long_messages =
  [r|
ALTER TABLE chat_items ADD COLUMN parts_expected TEXT;
ALTER TABLE chat_item_messages ADD COLUMN msg_part TEXT;
|]

down_m20261213_long_messages :: Text
down_m20261213_long_messages =
  [r|
UPDATE group_snd_item_statuses SET group_snd_item_status = replace(group_snd_item_status, ' partial', ' complete')
WHERE group_snd_item_status LIKE '% partial';
ALTER TABLE chat_item_messages DROP COLUMN msg_part;
ALTER TABLE chat_items DROP COLUMN parts_expected;
|]
