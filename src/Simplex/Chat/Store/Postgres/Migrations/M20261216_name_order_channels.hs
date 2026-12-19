{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.Postgres.Migrations.M20261216_name_order_channels where

import Data.Text (Text)
import Text.RawString.QQ (r)

m20261216_name_order_channels :: Text
m20261216_name_order_channels =
  [r|
ALTER TABLE name_orders ADD COLUMN group_id BIGINT REFERENCES groups(group_id) ON DELETE SET NULL;
ALTER TABLE name_orders ADD COLUMN channel_link TEXT;
CREATE INDEX idx_name_orders_group_id ON name_orders(group_id);
|]

down_m20261216_name_order_channels :: Text
down_m20261216_name_order_channels =
  [r|
DROP INDEX idx_name_orders_group_id;
ALTER TABLE name_orders DROP COLUMN channel_link;
ALTER TABLE name_orders DROP COLUMN group_id;
|]
