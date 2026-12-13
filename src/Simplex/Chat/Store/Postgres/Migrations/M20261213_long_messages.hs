{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.Postgres.Migrations.M20261213_long_messages where

import Data.Text (Text)
import Text.RawString.QQ (r)

m20261213_long_messages :: Text
m20261213_long_messages =
  [r|
CREATE TABLE kept_msg_heads(
  message_id BIGINT PRIMARY KEY REFERENCES messages ON DELETE CASCADE,
  connection_id BIGINT REFERENCES connections ON DELETE CASCADE,
  group_id BIGINT REFERENCES groups ON DELETE CASCADE,
  author_group_member_id BIGINT REFERENCES group_members ON DELETE CASCADE,
  msg_signed TEXT,
  created_at TIMESTAMPTZ NOT NULL
);

CREATE INDEX idx_kept_msg_heads_connection_id ON kept_msg_heads(connection_id);
CREATE INDEX idx_kept_msg_heads_group_id ON kept_msg_heads(group_id, author_group_member_id);
CREATE INDEX idx_kept_msg_heads_author_group_member_id ON kept_msg_heads(author_group_member_id);

CREATE TABLE kept_msg_continuations(
  message_id BIGINT NOT NULL REFERENCES kept_msg_heads ON DELETE CASCADE,
  cont_part BIGINT NOT NULL,
  cont_message_id BIGINT NOT NULL REFERENCES messages ON DELETE CASCADE,
  cont_text TEXT NOT NULL,
  PRIMARY KEY (message_id, cont_part)
);

CREATE INDEX idx_kept_msg_continuations_cont_message_id ON kept_msg_continuations(cont_message_id);

CREATE TABLE chat_item_continuations(
  chat_item_id BIGINT NOT NULL REFERENCES chat_items ON DELETE CASCADE,
  cont_part BIGINT NOT NULL,
  msg_body BYTEA NOT NULL,
  msg_chat_binding TEXT NOT NULL,
  msg_signatures BYTEA NOT NULL,
  PRIMARY KEY (chat_item_id, cont_part)
);
|]

down_m20261213_long_messages :: Text
down_m20261213_long_messages =
  [r|
DROP TABLE chat_item_continuations;

DROP INDEX idx_kept_msg_continuations_cont_message_id;
DROP TABLE kept_msg_continuations;

DROP INDEX idx_kept_msg_heads_author_group_member_id;
DROP INDEX idx_kept_msg_heads_group_id;
DROP INDEX idx_kept_msg_heads_connection_id;
DROP TABLE kept_msg_heads;
|]
