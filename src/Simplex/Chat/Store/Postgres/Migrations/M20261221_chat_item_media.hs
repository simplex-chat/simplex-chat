{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.Postgres.Migrations.M20261221_chat_item_media where

import Data.Text (Text)
import Text.RawString.QQ (r)

m20261221_chat_item_media :: Text
m20261221_chat_item_media =
  [r|
ALTER TABLE chat_items ADD COLUMN media_width BIGINT;
ALTER TABLE chat_items ADD COLUMN media_height BIGINT;
ALTER TABLE chat_items ADD COLUMN media_from_file SMALLINT;
|]

down_m20261221_chat_item_media :: Text
down_m20261221_chat_item_media =
  [r|
ALTER TABLE chat_items DROP COLUMN media_from_file;
ALTER TABLE chat_items DROP COLUMN media_height;
ALTER TABLE chat_items DROP COLUMN media_width;
|]
