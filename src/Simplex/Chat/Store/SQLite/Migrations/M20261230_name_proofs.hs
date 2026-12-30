{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.SQLite.Migrations.M20261230_name_proofs where

import Database.SQLite.Simple (Query)
import Database.SQLite.Simple.QQ (sql)

m20261230_name_proofs :: Query
m20261230_name_proofs =
  [sql|
UPDATE contact_profiles SET contact_domain_proof = NULL WHERE contact_domain_proof IS NOT NULL;
UPDATE group_profiles SET group_domain_proof = NULL WHERE group_domain_proof IS NOT NULL;
|]

down_m20261230_name_proofs :: Query
down_m20261230_name_proofs =
  [sql|
|]
