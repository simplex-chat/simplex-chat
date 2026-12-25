{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.SQLite.Migrations.M20261213_long_messages where

import Database.SQLite.Simple (Query)
import Database.SQLite.Simple.QQ (sql)

m20261213_long_messages :: Query
m20261213_long_messages =
  [sql|
ALTER TABLE chat_items ADD COLUMN parts_expected TEXT;
ALTER TABLE chat_item_messages ADD COLUMN msg_cont INTEGER;
|]

down_m20261213_long_messages :: Query
down_m20261213_long_messages =
  [sql|
ALTER TABLE chat_item_messages DROP COLUMN msg_cont;
ALTER TABLE chat_items DROP COLUMN parts_expected;
|]
