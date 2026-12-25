{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.Postgres.Migrations.M20261213_long_messages where

import Data.Text (Text)
import Text.RawString.QQ (r)

m20261213_long_messages :: Text
m20261213_long_messages =
  [r|
ALTER TABLE chat_items ADD COLUMN parts_expected TEXT;
ALTER TABLE chat_item_messages ADD COLUMN msg_cont SMALLINT;
|]

down_m20261213_long_messages :: Text
down_m20261213_long_messages =
  [r|
ALTER TABLE chat_item_messages DROP COLUMN msg_cont;
ALTER TABLE chat_items DROP COLUMN parts_expected;
|]
