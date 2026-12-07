{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.Postgres.Migrations.M20261205_chat_item_pins where

import Data.Text (Text)
import Text.RawString.QQ (r)

m20261205_chat_item_pins :: Text
m20261205_chat_item_pins =
  [r|
CREATE TABLE chat_item_pins(
  chat_item_pin_id BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  contact_id BIGINT REFERENCES contacts ON DELETE CASCADE,
  group_id BIGINT REFERENCES groups ON DELETE CASCADE,
  note_folder_id BIGINT REFERENCES note_folders ON DELETE CASCADE,
  chat_item_id BIGINT REFERENCES chat_items ON DELETE CASCADE,
  item_member_id BYTEA,
  shared_msg_id BYTEA,
  pinned SMALLINT NOT NULL,
  pin_ts TIMESTAMPTZ NOT NULL,
  pin_group_member_id BIGINT REFERENCES group_members ON DELETE SET NULL,
  pin_as_group SMALLINT NOT NULL DEFAULT 0,
  pin_msg_body BYTEA,
  pin_chat_binding TEXT,
  pin_signatures BYTEA,
  created_at TIMESTAMPTZ NOT NULL,
  updated_at TIMESTAMPTZ NOT NULL
);

CREATE UNIQUE INDEX idx_chat_item_pins_chat_item_id ON chat_item_pins(chat_item_id) WHERE chat_item_id IS NOT NULL;
CREATE INDEX idx_chat_item_pins_contact_id ON chat_item_pins(contact_id);
CREATE INDEX idx_chat_item_pins_group_id ON chat_item_pins(group_id, item_member_id, shared_msg_id);
CREATE INDEX idx_chat_item_pins_note_folder_id ON chat_item_pins(note_folder_id);
CREATE INDEX idx_chat_item_pins_pin_group_member_id ON chat_item_pins(pin_group_member_id);
|]

down_m20261205_chat_item_pins :: Text
down_m20261205_chat_item_pins =
  [r|
DROP INDEX idx_chat_item_pins_pin_group_member_id;
DROP INDEX idx_chat_item_pins_note_folder_id;
DROP INDEX idx_chat_item_pins_group_id;
DROP INDEX idx_chat_item_pins_contact_id;
DROP INDEX idx_chat_item_pins_chat_item_id;
DROP TABLE chat_item_pins;
|]
