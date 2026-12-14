{-# LANGUAGE CPP #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Simplex.Chat.Store.Wallets
  ( getWalletEntropy,
    createWallet,
    deleteWallet,
    getWalletInfo,
    setWalletWordsShown,
    createAccount,
    createAccountAt,
  )
where

import Control.Monad (when)
import Control.Monad.Except
import Control.Monad.IO.Class (liftIO)
import Data.Int (Int64)
import Data.Maybe (isJust)
import Data.Time.Clock (UTCTime)
import Simplex.Chat.Store.Shared (StoreError (..), insertedRowId)
import Simplex.Chat.Types (User (..))
import Simplex.Chat.Wallet (WalletInfo (..))
import Simplex.Messaging.Agent.Store.AgentStore (firstRow)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Messaging.Crypto.BIP39 (WalletEntropy)
import Simplex.Messaging.Crypto.BIP44 (AccountIndex)

#if defined(dbPostgres)
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple.SqlQQ (sql)
#else
import Database.SQLite.Simple (Only (..))
import Database.SQLite.Simple.QQ (sql)
#endif

getWalletEntropy :: DB.Connection -> ExceptT StoreError IO WalletEntropy
getWalletEntropy db =
  ExceptT . firstRow fromOnly SEWalletNotFound $
    DB.query_ db "SELECT entropy FROM wallet_seeds"

createWallet :: DB.Connection -> WalletEntropy -> ExceptT StoreError IO WalletInfo
createWallet db entropy =
  ExceptT . firstRow (\(Only nextAccountIndex) -> WalletInfo [] nextAccountIndex False) SEDuplicateWallet $
    DB.query
      db
      [sql|
        INSERT INTO wallet_seeds (entropy, next_account_index) VALUES (?,1)
        ON CONFLICT (single_seed) DO NOTHING
        RETURNING next_account_index
      |]
      (Only entropy)

deleteWallet :: DB.Connection -> ExceptT StoreError IO ()
deleteWallet db = do
  deleted :: [Only Int64] <- liftIO $ DB.query_ db "DELETE FROM wallet_seeds RETURNING wallet_seed_id"
  when (null deleted) $ throwError SEWalletNotFound

getWalletInfo :: DB.Connection -> User -> ExceptT StoreError IO WalletInfo
getWalletInfo db User {userId} = do
  (walletSeedId :: Int64, nextAccountIndex, wordsShownAt :: Maybe UTCTime) <-
    ExceptT . firstRow id SEWalletNotFound $
      DB.query_ db "SELECT wallet_seed_id, next_account_index, words_shown_at FROM wallet_seeds"
  accountIndexes <-
    liftIO $
      map fromOnly
        <$> DB.query
          db
          [sql|
            SELECT account_index FROM wallet_accounts
            WHERE wallet_seed_id = ? AND user_id = ?
            ORDER BY account_index
          |]
          (walletSeedId, userId)
  pure WalletInfo {accountIndexes, nextAccountIndex, wordsShown = isJust wordsShownAt}

setWalletWordsShown :: DB.Connection -> UTCTime -> ExceptT StoreError IO ()
setWalletWordsShown db now = do
  updated :: [Only Int64] <- liftIO $ DB.query db "UPDATE wallet_seeds SET words_shown_at = ? RETURNING wallet_seed_id" (Only now)
  when (null updated) $ throwError SEWalletNotFound

createAccount :: DB.Connection -> User -> ExceptT StoreError IO (WalletEntropy, AccountIndex, Int64)
createAccount db User {userId} = do
  (walletSeedId :: Int64, entropy, n) <-
    ExceptT . firstRow id SEWalletNotFound $
      DB.query_
        db
        [sql|
          UPDATE wallet_seeds SET next_account_index = next_account_index + 1
          RETURNING wallet_seed_id, entropy, next_account_index - 1
        |]
  walletAccountId <- liftIO $ insertAccount db walletSeedId n userId
  pure (entropy, n, walletAccountId)

createAccountAt :: DB.Connection -> User -> AccountIndex -> ExceptT StoreError IO Int64
createAccountAt db User {userId} n = do
  walletSeedId <-
    ExceptT . firstRow fromOnly (SEInternalError "the wallet's next account was taken by another order") $
      DB.query
        db
        [sql|
          UPDATE wallet_seeds SET next_account_index = next_account_index + 1
          WHERE next_account_index = ?
          RETURNING wallet_seed_id
        |]
        (Only n)
  liftIO $ insertAccount db walletSeedId n userId

insertAccount :: DB.Connection -> Int64 -> AccountIndex -> Int64 -> IO Int64
insertAccount db walletSeedId n userId = do
  DB.execute db "INSERT INTO wallet_accounts (wallet_seed_id, account_index, user_id) VALUES (?,?,?)" (walletSeedId, n, userId)
  insertedRowId db
