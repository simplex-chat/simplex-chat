{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.SQLite.Migrations.M20261205_chat_item_pins where

import Database.SQLite.Simple (Query)
import Database.SQLite.Simple.QQ (sql)

m20261205_chat_item_pins :: Query
m20261205_chat_item_pins =
  [sql|
CREATE TABLE chat_item_pins(
  chat_item_pin_id INTEGER PRIMARY KEY,
  contact_id INTEGER REFERENCES contacts ON DELETE CASCADE,
  group_id INTEGER REFERENCES groups ON DELETE CASCADE,
  note_folder_id INTEGER REFERENCES note_folders ON DELETE CASCADE,
  chat_item_id INTEGER REFERENCES chat_items ON DELETE CASCADE,
  item_member_id BLOB,
  shared_msg_id BLOB,
  pinned INTEGER NOT NULL,
  pin_ts TEXT NOT NULL,
  pin_group_member_id INTEGER REFERENCES group_members ON DELETE SET NULL,
  pin_as_group INTEGER NOT NULL DEFAULT 0,
  pin_msg_body BLOB,
  pin_chat_binding TEXT,
  pin_signatures BLOB,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL
) STRICT;

CREATE UNIQUE INDEX idx_chat_item_pins_chat_item_id ON chat_item_pins(chat_item_id) WHERE chat_item_id IS NOT NULL;
CREATE INDEX idx_chat_item_pins_contact_id ON chat_item_pins(contact_id);
CREATE INDEX idx_chat_item_pins_group_id ON chat_item_pins(group_id, item_member_id, shared_msg_id);
CREATE INDEX idx_chat_item_pins_note_folder_id ON chat_item_pins(note_folder_id);
CREATE INDEX idx_chat_item_pins_pin_group_member_id ON chat_item_pins(pin_group_member_id);
|]

down_m20261205_chat_item_pins :: Query
down_m20261205_chat_item_pins =
  [sql|
DROP INDEX idx_chat_item_pins_pin_group_member_id;
DROP INDEX idx_chat_item_pins_note_folder_id;
DROP INDEX idx_chat_item_pins_group_id;
DROP INDEX idx_chat_item_pins_contact_id;
DROP INDEX idx_chat_item_pins_chat_item_id;
DROP TABLE chat_item_pins;
|]
