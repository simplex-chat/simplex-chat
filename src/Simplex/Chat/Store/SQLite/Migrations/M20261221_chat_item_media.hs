{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.SQLite.Migrations.M20261221_chat_item_media where

import Database.SQLite.Simple (Query)
import Database.SQLite.Simple.QQ (sql)

m20261221_chat_item_media :: Query
m20261221_chat_item_media =
  [sql|
ALTER TABLE chat_items ADD COLUMN media_width INTEGER;
ALTER TABLE chat_items ADD COLUMN media_height INTEGER;
ALTER TABLE chat_items ADD COLUMN media_from_file INTEGER;
|]

down_m20261221_chat_item_media :: Query
down_m20261221_chat_item_media =
  [sql|
ALTER TABLE chat_items DROP COLUMN media_from_file;
ALTER TABLE chat_items DROP COLUMN media_height;
ALTER TABLE chat_items DROP COLUMN media_width;
|]
