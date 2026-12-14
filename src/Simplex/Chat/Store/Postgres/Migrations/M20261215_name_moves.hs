{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.Postgres.Migrations.M20261215_name_moves where

import Data.Text (Text)
import Text.RawString.QQ (r)

m20261215_name_moves :: Text
m20261215_name_moves =
  [r|
ALTER TABLE name_orders ADD COLUMN move TEXT;
ALTER TABLE name_orders ADD COLUMN move_progress TEXT;
ALTER TABLE name_orders ADD COLUMN code_shown TEXT;
|]

down_m20261215_name_moves :: Text
down_m20261215_name_moves =
  [r|
ALTER TABLE name_orders DROP COLUMN code_shown;
ALTER TABLE name_orders DROP COLUMN move_progress;
ALTER TABLE name_orders DROP COLUMN move;
|]
