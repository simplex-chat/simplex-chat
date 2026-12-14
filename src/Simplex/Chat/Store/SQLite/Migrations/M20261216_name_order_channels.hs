{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.SQLite.Migrations.M20261216_name_order_channels where

import Database.SQLite.Simple (Query)
import Database.SQLite.Simple.QQ (sql)

m20261216_name_order_channels :: Query
m20261216_name_order_channels =
  [sql|
ALTER TABLE name_orders ADD COLUMN group_id INTEGER REFERENCES groups(group_id) ON DELETE SET NULL;
ALTER TABLE name_orders ADD COLUMN channel_link TEXT;
CREATE INDEX idx_name_orders_group_id ON name_orders(group_id);
|]

down_m20261216_name_order_channels :: Query
down_m20261216_name_order_channels =
  [sql|
DROP INDEX idx_name_orders_group_id;
ALTER TABLE name_orders DROP COLUMN channel_link;
ALTER TABLE name_orders DROP COLUMN group_id;
|]
