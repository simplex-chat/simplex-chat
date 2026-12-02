{-# LANGUAGE CPP #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

module Simplex.Chat.Store.Names
  ( StoredNameOrder (..),
    NewNameOrder (..),
    createNameOrder,
    updateDraftNameOrder,
    getUnsentDraftNameOrder,
    getNameOrder,
    getNameOrders,
    setNameOrderSending,
    setNameOrderPlaced,
    setNameOrderRefused,
    setNameOrderView,
  )
where

import Control.Monad.Except
import Control.Monad.IO.Class (liftIO)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import Simplex.Chat.Names.Service (RegistrationId (..), RegistrationView (..), SentFields)
import Simplex.Chat.Names.Types
import Simplex.Chat.Store.Shared (StoreError (..))
import Simplex.Chat.Types (User (..))
import Simplex.Chat.Wallet (walletAddress)
import Simplex.Messaging.Agent.Protocol (SimplexDomain)
import Simplex.Messaging.Agent.Store.DB (BoolInt (..))
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Messaging.Crypto.BIP44 (AccountIndex)
import Simplex.Messaging.Encoding.String (StrJSON (..))
import Simplex.Messaging.Eth.Address (Address)
import Simplex.Messaging.Util (decodeJSON, encodeJSON, firstRow, firstRow', maybeFirstRow)
#if defined(dbPostgres)
import Database.PostgreSQL.Simple (Only (..), Query, (:.) (..))
import Database.PostgreSQL.Simple.SqlQQ (sql)
#else
import Database.SQLite.Simple (Only (..), Query, (:.) (..))
import Database.SQLite.Simple.QQ (sql)
#endif

data StoredNameOrder = StoredNameOrder
  { nameOrder :: NameOrder,
    code :: Text,
    contactLink :: Maybe Text,
    sentOrder :: Maybe SentFields,
    lastView :: Maybe RegistrationView,
    shown :: Bool
  }

data NewNameOrder = NewNameOrder
  { simplexDomain :: SimplexDomain,
    opens :: NameOpens,
    contactLink :: Maybe Text,
    code :: Text,
    years :: Int,
    termEnds :: UTCTime,
    terms :: NameTermsText
  }

createNameOrder :: DB.Connection -> User -> Int64 -> Address -> NewNameOrder -> UTCTime -> ExceptT StoreError IO Int64
createNameOrder db User {userId} walletAccountId address NewNameOrder {simplexDomain, opens, contactLink, code, years, termEnds, terms} now =
  ExceptT . firstRow fromOnly (SEInternalError "name order not created") $
    DB.query
      db
      [sql|
        INSERT INTO name_orders
          (user_id, wallet_account_id, address, simplex_domain, opens, contact_link, code, years, term_ends, terms, stage, created_at, updated_at)
        VALUES (?,?,?,?,?,?,?,?,?,?,'draft',?,?)
        RETURNING name_order_id
      |]
      ((userId, walletAccountId, address, simplexDomain, opens, contactLink, code, years) :. (termEnds, encodeJSON terms, now, now))

updateDraftNameOrder :: DB.Connection -> Int64 -> NewNameOrder -> UTCTime -> IO ()
updateDraftNameOrder db nameOrderId NewNameOrder {simplexDomain, opens, contactLink, code, years, termEnds, terms} now =
  DB.execute
    db
    [sql|
      UPDATE name_orders
      SET simplex_domain = ?, opens = ?, contact_link = ?, code = ?, years = ?, term_ends = ?, terms = ?, updated_at = ?
      WHERE name_order_id = ? AND stage = 'draft' AND sent_order IS NULL
    |]
    ((simplexDomain, opens, contactLink, code, years, termEnds, encodeJSON terms, now) :. Only nameOrderId)

getUnsentDraftNameOrder :: DB.Connection -> User -> IO (Maybe Int64)
getUnsentDraftNameOrder db User {userId} =
  maybeFirstRow fromOnly $
    DB.query db "SELECT name_order_id FROM name_orders WHERE user_id = ? AND stage = 'draft' AND sent_order IS NULL" (Only userId)

getNameOrder :: DB.Connection -> User -> UTCTime -> Int64 -> ExceptT StoreError IO StoredNameOrder
getNameOrder db User {userId} now nameOrderId =
  ExceptT . firstRow' (toStoredNameOrder now) (SENameOrderNotFound nameOrderId) $
    DB.query db (nameOrderQuery <> " WHERE o.user_id = ? AND o.name_order_id = ?") (userId, nameOrderId)

getNameOrders :: DB.Connection -> User -> UTCTime -> ExceptT StoreError IO [StoredNameOrder]
getNameOrders db User {userId} now =
  liftEither . mapM (toStoredNameOrder now)
    =<< liftIO (DB.query db (nameOrderQuery <> " WHERE o.user_id = ? ORDER BY o.name_order_id DESC") (Only userId))

nameOrderQuery :: Query
nameOrderQuery =
  [sql|
    SELECT
      o.name_order_id, o.simplex_domain, o.opens, a.account_index, o.address, o.code, o.years, o.term_ends, o.terms, o.created_at,
      o.contact_link, o.sent_order, o.stage, o.registration_id, o.refusal, o.last_view, o.shown
    FROM name_orders o
    JOIN wallet_accounts a ON a.wallet_account_id = o.wallet_account_id
  |]

type NameOrderRow = (Int64, SimplexDomain, NameOpens, AccountIndex, Address, Text, Int, UTCTime, Text, UTCTime) :. (Maybe Text, Maybe Text, Text, Maybe Text, Maybe Text, Maybe Text, BoolInt)

toStoredNameOrder :: UTCTime -> NameOrderRow -> Either StoreError StoredNameOrder
toStoredNameOrder now ((nameOrderId, simplexDomain, opens, accountIndex, address, code, years, termEnds, termsJSON, createdAt) :. (contactLink, sentOrder, stage, registrationId, refusal, lastView, BI shown)) = do
  terms <- maybe (Left $ SEInternalError $ "name order " <> show nameOrderId <> " has unreadable terms") Right $ decodeJSON termsJSON
  orderStage <- case (stage, registrationId) of
    ("draft", _) -> Right NOSDraft
    ("sending", _) -> Right NOSSending
    ("placed", Just rid) -> Right NOSPlaced {registrationId = RegistrationId rid, registration = maybe RGOrdering (registrationStage now shown . vwPhase) view}
    ("refused", _) -> Right NOSRefused {refusal = fromMaybe "" refusal}
    _ -> Left $ SEInternalError $ "name order " <> show nameOrderId <> " has an unknown stage"
  pure
    StoredNameOrder
      { nameOrder =
          NameOrder
            { nameOrderId,
              simplexDomain = StrJSON simplexDomain,
              opens,
              account = walletAddress accountIndex address,
              kind = NOKCode {codeShown = shownCode code, years},
              stage = orderStage,
              termEnds,
              terms,
              createdAt
            },
        code,
        contactLink,
        sentOrder = decodeJSON =<< sentOrder,
        lastView = view,
        shown
      }
  where
    view = decodeJSON =<< lastView

shownCode :: Text -> Text
shownCode code = case T.splitOn "-" code of
  groups@(_ : _ : _ : _) -> T.intercalate "-" (take 2 groups) <> "…" <> last groups
  _ -> code

setNameOrderSending :: DB.Connection -> Int64 -> SentFields -> UTCTime -> IO ()
setNameOrderSending db nameOrderId sent now =
  DB.execute db "UPDATE name_orders SET stage = 'sending', sent_order = ?, updated_at = ? WHERE name_order_id = ? AND stage IN ('draft', 'sending')" (encodeJSON sent, now, nameOrderId)

setNameOrderPlaced :: DB.Connection -> Int64 -> RegistrationId -> UTCTime -> IO ()
setNameOrderPlaced db nameOrderId (RegistrationId rid) now =
  DB.execute db "UPDATE name_orders SET stage = 'placed', registration_id = ?, updated_at = ? WHERE name_order_id = ?" (rid, now, nameOrderId)

setNameOrderRefused :: DB.Connection -> Int64 -> Text -> UTCTime -> IO ()
setNameOrderRefused db nameOrderId refusal now =
  DB.execute db "UPDATE name_orders SET stage = 'refused', refusal = ?, updated_at = ? WHERE name_order_id = ?" (refusal, now, nameOrderId)

setNameOrderView :: DB.Connection -> Int64 -> RegistrationView -> Bool -> UTCTime -> IO ()
setNameOrderView db nameOrderId view shown now =
  DB.execute db "UPDATE name_orders SET last_view = ?, shown = ?, updated_at = ? WHERE name_order_id = ?" (encodeJSON view, BI shown, now, nameOrderId)
