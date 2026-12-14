{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.SQLite.Migrations.M20261215_name_moves where

import Database.SQLite.Simple (Query)
import Database.SQLite.Simple.QQ (sql)

m20261215_name_moves :: Query
m20261215_name_moves =
  [sql|
ALTER TABLE name_orders ADD COLUMN move TEXT;
ALTER TABLE name_orders ADD COLUMN move_progress TEXT;
ALTER TABLE name_orders ADD COLUMN code_shown TEXT;
|]

down_m20261215_name_moves :: Query
down_m20261215_name_moves =
  [sql|
ALTER TABLE name_orders DROP COLUMN code_shown;
ALTER TABLE name_orders DROP COLUMN move_progress;
ALTER TABLE name_orders DROP COLUMN move;
|]
