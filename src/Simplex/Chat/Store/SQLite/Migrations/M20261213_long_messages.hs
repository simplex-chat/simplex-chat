{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.SQLite.Migrations.M20261213_long_messages where

import Database.SQLite.Simple (Query)
import Database.SQLite.Simple.QQ (sql)

m20261213_long_messages :: Query
m20261213_long_messages =
  [sql|
CREATE TABLE kept_msg_heads(
  message_id INTEGER PRIMARY KEY REFERENCES messages ON DELETE CASCADE,
  connection_id INTEGER REFERENCES connections ON DELETE CASCADE,
  group_id INTEGER REFERENCES groups ON DELETE CASCADE,
  author_group_member_id INTEGER REFERENCES group_members ON DELETE CASCADE,
  msg_signed TEXT,
  created_at TEXT NOT NULL
) STRICT;

CREATE INDEX idx_kept_msg_heads_connection_id ON kept_msg_heads(connection_id);
CREATE INDEX idx_kept_msg_heads_group_id ON kept_msg_heads(group_id, author_group_member_id);
CREATE INDEX idx_kept_msg_heads_author_group_member_id ON kept_msg_heads(author_group_member_id);

CREATE TABLE kept_msg_continuations(
  message_id INTEGER NOT NULL REFERENCES kept_msg_heads ON DELETE CASCADE,
  cont_part INTEGER NOT NULL,
  cont_message_id INTEGER NOT NULL REFERENCES messages ON DELETE CASCADE,
  cont_text TEXT NOT NULL,
  PRIMARY KEY (message_id, cont_part)
) STRICT;

CREATE INDEX idx_kept_msg_continuations_cont_message_id ON kept_msg_continuations(cont_message_id);

CREATE TABLE chat_item_continuations(
  chat_item_id INTEGER NOT NULL REFERENCES chat_items ON DELETE CASCADE,
  cont_part INTEGER NOT NULL,
  msg_body BLOB NOT NULL,
  msg_chat_binding TEXT NOT NULL,
  msg_signatures BLOB NOT NULL,
  PRIMARY KEY (chat_item_id, cont_part)
) STRICT;
|]

down_m20261213_long_messages :: Query
down_m20261213_long_messages =
  [sql|
DROP TABLE chat_item_continuations;

DROP INDEX idx_kept_msg_continuations_cont_message_id;
DROP TABLE kept_msg_continuations;

DROP INDEX idx_kept_msg_heads_author_group_member_id;
DROP INDEX idx_kept_msg_heads_group_id;
DROP INDEX idx_kept_msg_heads_connection_id;
DROP TABLE kept_msg_heads;
|]
