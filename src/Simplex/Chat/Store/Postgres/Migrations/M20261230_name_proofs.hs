{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Simplex.Chat.Store.Postgres.Migrations.M20261230_name_proofs where

import Data.Text (Text)
import Text.RawString.QQ (r)

m20261230_name_proofs :: Text
m20261230_name_proofs =
  [r|
UPDATE contact_profiles SET contact_domain_proof = NULL WHERE contact_domain_proof IS NOT NULL;
UPDATE group_profiles SET group_domain_proof = NULL WHERE group_domain_proof IS NOT NULL;
|]

down_m20261230_name_proofs :: Text
down_m20261230_name_proofs =
  [r|
DO $$ BEGIN END $$;
|]
