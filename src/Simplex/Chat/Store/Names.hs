{-# LANGUAGE CPP #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

module Simplex.Chat.Store.Names
  ( StoredNameOrder (..),
    NamePayment (..),
    NewNameOrder (..),
    createNameOrder,
    updateDraftNameOrder,
    getUnsentDraftNameOrder,
    deleteDraftNameOrder,
    hasNameOrders,
    getNameOrder,
    getNameOrders,
    setNameOrderSending,
    setNameOrderResent,
    setNameOrderSelecting,
    setNameOrderPlaced,
    setNameOrderBrowser,
    deleteNameOrder,
    setSentNameOrderRefused,
    setPlacedNameOrderRefused,
    setNameOrderBrowserAgain,
    setNameOrderTermsAsked,
    setNameOrderTermsAccepted,
    setNameOrderView,
    MovedName (..),
    createMovedName,
    setNameMoveProgress,
    setMovedNamePlaced,
    setMovingNameRefused,
  )
where

import Control.Monad.Except
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import Simplex.Chat.Badges.Code (nameLengthInt, namePrepaidCodeLength, parseNameCode)
import Simplex.Chat.Names (claimDomain)
import Simplex.Chat.Names.Service (NameMove, RegistrationId (..), RegistrationView (..), SentFields)
import Simplex.Chat.Names.Types
import Simplex.Chat.Store.Shared (StoreError (..))
import Simplex.Chat.Types (LocalProfile (..), User (..))
import Simplex.Chat.Wallet (walletAddress)
import Simplex.Messaging.Agent.Protocol (SimplexDomain)
import Simplex.Messaging.Agent.Store.DB (BoolInt (..))
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Messaging.Crypto.BIP44 (AccountIndex)
import Simplex.Messaging.Encoding.String (StrJSON (..))
import Simplex.Messaging.Eth.Address (Address)
import Simplex.Messaging.Names.Record (USDCents (..))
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
    payment :: NamePayment,
    contactLink :: Maybe Text,
    channelLink :: Maybe Text,
    sentOrder :: Maybe SentFields,
    selection :: Maybe RegistrationId,
    lastView :: Maybe RegistrationView,
    shown :: Bool,
    move :: Maybe NameMove
  }

data NamePayment = NPCode {code :: Text} | NPPaid {price :: USDCents} | NPMoved

data MovedName = MovedName
  { simplexDomain :: SimplexDomain,
    opens :: NameOpens,
    contactLink :: Maybe Text,
    channelLink :: Maybe Text,
    termEnds :: UTCTime,
    terms :: NameTermsText,
    registrationId :: RegistrationId,
    move :: NameMove,
    codeShown :: Text
  }

data NewNameOrder = NewNameOrder
  { simplexDomain :: SimplexDomain,
    opens :: NameOpens,
    contactLink :: Maybe Text,
    channelLink :: Maybe Text,
    payment :: NamePayment,
    years :: Int,
    termEnds :: UTCTime,
    terms :: NameTermsText
  }

paymentColumns :: NamePayment -> (Maybe Text, Maybe Int64)
paymentColumns = \case
  NPCode {code} -> (Just code, Nothing)
  NPPaid {price = USDCents cents} -> (Nothing, Just $ fromIntegral cents)
  NPMoved -> (Nothing, Nothing)

opensColumns :: NameOpens -> (Text, Maybe Int64)
opensColumns = \case
  NOAddress -> ("address", Nothing)
  NOChannel {groupId} -> ("channel", Just groupId)
  NOChannelDeleted -> ("channel", Nothing)
  NONothing -> ("nothing", Nothing)

createNameOrder :: DB.Connection -> User -> Int64 -> Address -> NewNameOrder -> UTCTime -> ExceptT StoreError IO Int64
createNameOrder db User {userId} walletAccountId address NewNameOrder {simplexDomain, opens, contactLink, channelLink, payment, years, termEnds, terms} now =
  ExceptT . firstRow fromOnly (SEInternalError "name order not created") $
    DB.query
      db
      [sql|
        INSERT INTO name_orders
          (user_id, wallet_account_id, address, simplex_domain, opens, group_id, contact_link, channel_link, code, price, years, term_ends, terms, stage, created_at, updated_at)
        VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,'draft',?,?)
        RETURNING name_order_id
      |]
      ((userId, walletAccountId, address, simplexDomain, opensKind, groupId, contactLink, channelLink, code, price) :. (years, termEnds, encodeJSON terms, now, now))
  where
    (code, price) = paymentColumns payment
    (opensKind, groupId) = opensColumns opens

updateDraftNameOrder :: DB.Connection -> Int64 -> NewNameOrder -> UTCTime -> IO ()
updateDraftNameOrder db nameOrderId NewNameOrder {simplexDomain, opens, contactLink, channelLink, payment, years, termEnds, terms} now =
  DB.execute
    db
    [sql|
      UPDATE name_orders
      SET simplex_domain = ?, opens = ?, group_id = ?, contact_link = ?, channel_link = ?, code = ?, price = ?, years = ?, term_ends = ?, terms = ?, updated_at = ?
      WHERE name_order_id = ? AND stage = 'draft' AND sent_order IS NULL
    |]
    ((simplexDomain, opensKind, groupId, contactLink, channelLink, code, price, years, termEnds, encodeJSON terms) :. (now, nameOrderId))
  where
    (code, price) = paymentColumns payment
    (opensKind, groupId) = opensColumns opens

getUnsentDraftNameOrder :: DB.Connection -> User -> IO (Maybe (Int64, SimplexDomain))
getUnsentDraftNameOrder db User {userId} =
  maybeFirstRow id $
    DB.query db "SELECT name_order_id, simplex_domain FROM name_orders WHERE user_id = ? AND stage = 'draft' AND sent_order IS NULL" (Only userId)

getNameOrder :: DB.Connection -> User -> UTCTime -> Int64 -> ExceptT StoreError IO StoredNameOrder
getNameOrder db user@User {userId} now nameOrderId =
  ExceptT . firstRow' (toStoredNameOrder (userClaim user) now) (SENameOrderNotFound nameOrderId) $
    DB.query db (nameOrderQuery <> " WHERE o.user_id = ? AND o.name_order_id = ?") (userId, nameOrderId)

getNameOrders :: DB.Connection -> User -> UTCTime -> ExceptT StoreError IO [StoredNameOrder]
getNameOrders db user@User {userId} now =
  liftEither . mapM (toStoredNameOrder (userClaim user) now)
    =<< liftIO (DB.query db (nameOrderQuery <> " WHERE o.user_id = ? ORDER BY o.name_order_id DESC") (Only userId))

userClaim :: User -> Maybe SimplexDomain
userClaim User {profile = LocalProfile {contactDomain}} = claimDomain <$> contactDomain

nameOrderQuery :: Query
nameOrderQuery =
  [sql|
    SELECT
      o.name_order_id, o.simplex_domain, o.opens, a.account_index, o.address, o.code, o.price, o.years, o.term_ends, o.terms,
      o.created_at, o.contact_link, o.sent_order, o.stage, o.link_expires_at, o.registration_id, o.refusal, o.last_view, o.shown, o.asked_terms,
      o.move, o.move_progress, o.code_shown, o.group_id, o.channel_link, gp.group_domain
    FROM name_orders o
    JOIN wallet_accounts a ON a.wallet_account_id = o.wallet_account_id
    LEFT JOIN groups g ON g.group_id = o.group_id
    LEFT JOIN group_profiles gp ON gp.group_profile_id = g.group_profile_id
  |]

type NameOrderRow = (Int64, SimplexDomain, Text, AccountIndex, Address, Maybe Text, Maybe Int64, Int, UTCTime, Text) :. (UTCTime, Maybe Text, Maybe Text, Text, Maybe UTCTime, Maybe Text, Maybe Text, Maybe Text, BoolInt, Maybe Text) :. (Maybe Text, Maybe NameMoveProgress, Maybe Text, Maybe Int64, Maybe Text, Maybe SimplexDomain)

toStoredNameOrder :: Maybe SimplexDomain -> UTCTime -> NameOrderRow -> Either StoreError StoredNameOrder
toStoredNameOrder userClaimed now ((nameOrderId, simplexDomain, opensKind, accountIndex, address, code_, price_, years, termEnds, termsJSON) :. (createdAt, contactLink, sentOrder_, stage, linkExpiresAt_, registrationId, refusal, lastView_, BI shown, askedTerms_) :. (move_, moveProgress_, codeShown_, groupId_, channelLink, channelClaimed)) = do
  terms <- decoded "terms" termsJSON
  sentOrder <- traverse (decoded "sent order") sentOrder_
  lastView <- traverse (decoded "registration view") lastView_
  askedTerms <- traverse (decoded "asked terms") askedTerms_
  move <- traverse (decoded "move") move_
  opens <- case (opensKind, groupId_) of
    ("address", _) -> Right NOAddress
    ("channel", Just groupId) -> Right NOChannel {groupId}
    ("channel", Nothing) -> Right NOChannelDeleted
    ("nothing", _) -> Right NONothing
    _ -> invalid $ "opens " <> T.unpack opensKind
  case (opens, contactLink, channelLink) of
    (NOAddress, Nothing, _) -> invalid "opens the address without its link"
    (NOChannel {}, _, Nothing) -> invalid "opens the channel without its link"
    (NONothing, Just _, _) -> invalid "opens nothing with a link"
    (NONothing, _, Just _) -> invalid "opens nothing with a link"
    _ -> Right ()
  (payment, kind) <- case (code_, price_, move_) of
    (Just code, Nothing, Nothing) -> Right (NPCode {code}, NOKCode {codeShown = shownNameCode code, minLength = maybe 0 (nameLengthInt . namePrepaidCodeLength) (parseNameCode code), years})
    (Nothing, Just cents, Nothing) -> let price = USDCents $ fromIntegral cents in Right (NPPaid {price}, NOKPaid {price, years})
    (Nothing, Nothing, Just _) -> Right (NPMoved, NOKMoved {codeShown = fromMaybe "" codeShown_})
    _ -> invalid "has not one of a code, a price and a move"
  orderStage <- case (stage, registrationId, sentOrder) of
    ("draft", _, _) -> Right NOSDraft
    ("browser", _, Just _) -> maybe (invalid "is in the browser without the link's expiry") (Right . NOSBrowser) linkExpiresAt_
    ("sending", _, Just _) -> Right NOSSending
    ("moving", Just _, _) -> maybe (invalid "is moving without its progress") (Right . NOSMoving) moveProgress_
    ("placed", Just rid, Nothing) | Just _ <- move -> Right NOSPlaced {registrationId = RegistrationId rid, registration = RGRegistered {expiresAt = termEnds, shownOn}}
    ("placed", Just rid, Just _) -> Right NOSPlaced {registrationId = RegistrationId rid, registration = maybe RGOrdering (registrationStage now shown shownOn askedTerms . vwPhase) lastView}
    ("refused", _, _) -> Right NOSRefused {reference = RegistrationId <$> registrationId, refusal = fromMaybe "" refusal}
    _ -> invalid $ "has the stage " <> T.unpack stage <> " without its order"
  pure
    StoredNameOrder
      { nameOrder =
          NameOrder
            { nameOrderId,
              simplexDomain = StrJSON simplexDomain,
              opens,
              account = walletAddress accountIndex address,
              kind,
              stage = orderStage,
              termEnds,
              terms,
              createdAt
            },
        payment,
        contactLink,
        channelLink,
        sentOrder,
        selection = if stage == "sending" then RegistrationId <$> registrationId else Nothing,
        lastView,
        shown,
        move
      }
  where
    shownOn = case claimed of
      Just d
        | d == simplexDomain -> NSOThis
        | otherwise -> NSOAnother (StrJSON d)
      Nothing -> NSONone
    claimed = case (opensKind, groupId_) of
      ("address", _) -> userClaimed
      ("channel", Just _) -> channelClaimed
      _ -> Nothing
    invalid :: String -> Either StoreError a
    invalid e = Left $ SEInternalError $ "name order " <> show nameOrderId <> " " <> e
    decoded :: FromJSON a => String -> Text -> Either StoreError a
    decoded what = maybe (invalid $ "has an unreadable " <> what) Right . decodeJSON

setNameOrderSending :: DB.Connection -> Int64 -> SentFields -> UTCTime -> UTCTime -> IO Bool
setNameOrderSending db = sentFieldsWritten db "draft"

setNameOrderResent :: DB.Connection -> Int64 -> SentFields -> UTCTime -> UTCTime -> IO Bool
setNameOrderResent db = sentFieldsWritten db "sending"

sentFieldsWritten :: DB.Connection -> Text -> Int64 -> SentFields -> UTCTime -> UTCTime -> IO Bool
sentFieldsWritten db stage nameOrderId sent termEnds now =
  not . null <$> (DB.query db "UPDATE name_orders SET stage = 'sending', sent_order = ?, term_ends = ?, updated_at = ? WHERE name_order_id = ? AND stage = ? RETURNING name_order_id" (encodeJSON sent, termEnds, now, nameOrderId, stage) :: IO [Only Int64])

setNameOrderSelecting :: DB.Connection -> Int64 -> RegistrationId -> NewNameOrder -> SentFields -> UTCTime -> IO Bool
setNameOrderSelecting db nameOrderId (RegistrationId rid) NewNameOrder {simplexDomain, opens, contactLink, channelLink, years, termEnds, terms} sent now =
  not . null
    <$> ( DB.query
            db
            [sql|
              UPDATE name_orders
              SET stage = 'sending', simplex_domain = ?, opens = ?, group_id = ?, contact_link = ?, channel_link = ?, years = ?, term_ends = ?, terms = ?, asked_terms = NULL, sent_order = ?,
                last_view = CASE WHEN price IS NULL THEN NULL ELSE last_view END, shown = 0, updated_at = ?
              WHERE name_order_id = ? AND stage = 'placed' AND registration_id = ?
              RETURNING name_order_id
            |]
            ((simplexDomain, opensKind, groupId, contactLink, channelLink, years, termEnds, encodeJSON terms, encodeJSON sent, now) :. (nameOrderId, rid)) ::
            IO [Only Int64]
        )
  where
    (opensKind, groupId) = opensColumns opens

setNameOrderPlaced :: DB.Connection -> Int64 -> RegistrationId -> UTCTime -> IO ()
setNameOrderPlaced db nameOrderId (RegistrationId rid) now =
  DB.execute db "UPDATE name_orders SET stage = 'placed', registration_id = ?, link_expires_at = NULL, updated_at = ? WHERE name_order_id = ? AND stage IN ('sending', 'browser')" (rid, now, nameOrderId)

setNameOrderBrowser :: DB.Connection -> Int64 -> SentFields -> UTCTime -> UTCTime -> UTCTime -> IO Bool
setNameOrderBrowser db nameOrderId sent termEnds linkExpiresAt now =
  not . null
    <$> ( DB.query
            db
            [sql|
              UPDATE name_orders
              SET stage = 'browser', sent_order = ?, term_ends = ?, link_expires_at = ?, updated_at = ?
              WHERE name_order_id = ? AND stage IN ('draft', 'browser') AND price IS NOT NULL
              RETURNING name_order_id
            |]
            (encodeJSON sent, termEnds, linkExpiresAt, now, nameOrderId) ::
            IO [Only Int64]
        )

setNameOrderBrowserAgain :: DB.Connection -> Int64 -> UTCTime -> IO ()
setNameOrderBrowserAgain db nameOrderId now =
  DB.execute
    db
    "UPDATE name_orders SET stage = 'browser', registration_id = NULL, last_view = NULL, shown = 0, link_expires_at = ?, updated_at = ? WHERE name_order_id = ? AND stage = 'placed' AND price IS NOT NULL"
    (now, now, nameOrderId)

deleteNameOrder :: DB.Connection -> Int64 -> IO Bool
deleteNameOrder db nameOrderId =
  not . null <$> (DB.query db "DELETE FROM name_orders WHERE name_order_id = ? AND stage IN ('draft', 'browser') RETURNING name_order_id" (Only nameOrderId) :: IO [Only Int64])

setSentNameOrderRefused :: DB.Connection -> Int64 -> Text -> UTCTime -> IO ()
setSentNameOrderRefused db = nameOrderRefused db "sending"

setPlacedNameOrderRefused :: DB.Connection -> Int64 -> Text -> UTCTime -> IO ()
setPlacedNameOrderRefused db = nameOrderRefused db "placed"

nameOrderRefused :: DB.Connection -> Text -> Int64 -> Text -> UTCTime -> IO ()
nameOrderRefused db stage nameOrderId refusal now =
  DB.execute db "UPDATE name_orders SET stage = 'refused', refusal = ?, updated_at = ? WHERE name_order_id = ? AND stage = ?" (refusal, now, nameOrderId, stage)

hasNameOrders :: DB.Connection -> IO Bool
hasNameOrders db = not . null <$> (DB.query_ db "SELECT 1 FROM name_orders WHERE stage IN ('browser', 'sending', 'moving', 'placed') LIMIT 1" :: IO [Only Int])

deleteDraftNameOrder :: DB.Connection -> Int64 -> IO ()
deleteDraftNameOrder db nameOrderId =
  DB.execute db "DELETE FROM name_orders WHERE name_order_id = ? AND stage = 'draft'" (Only nameOrderId)

setNameOrderTermsAsked :: DB.Connection -> Int64 -> NameTermsText -> UTCTime -> IO ()
setNameOrderTermsAsked db nameOrderId terms now =
  DB.execute db "UPDATE name_orders SET asked_terms = ?, updated_at = ? WHERE name_order_id = ? AND stage = 'placed'" (encodeJSON terms, now, nameOrderId)

setNameOrderTermsAccepted :: DB.Connection -> Int64 -> NameTermsText -> UTCTime -> IO Bool
setNameOrderTermsAccepted db nameOrderId terms now =
  not . null <$> (DB.query db "UPDATE name_orders SET terms = ?, asked_terms = NULL, updated_at = ? WHERE name_order_id = ? AND stage = 'placed' AND asked_terms = ? RETURNING name_order_id" (encodeJSON terms, now, nameOrderId, encodeJSON terms) :: IO [Only Int64])

createMovedName :: DB.Connection -> User -> Int64 -> Address -> MovedName -> UTCTime -> ExceptT StoreError IO Int64
createMovedName db User {userId} walletAccountId address MovedName {simplexDomain, opens, contactLink, channelLink, termEnds, terms, registrationId = RegistrationId rid, move, codeShown} now = do
  liftIO $ DB.execute db "DELETE FROM name_orders WHERE registration_id = ? AND stage = 'refused' AND move IS NOT NULL" (Only rid)
  ExceptT . firstRow fromOnly (SEInternalError "moved name not created") $
    DB.query
      db
      [sql|
        INSERT INTO name_orders
          (user_id, wallet_account_id, address, simplex_domain, opens, group_id, contact_link, channel_link, years, term_ends, terms, stage, registration_id, move, move_progress, code_shown, created_at, updated_at)
        VALUES (?,?,?,?,?,?,?,?,0,?,?,'moving',?,?,?,?,?,?)
        RETURNING name_order_id
      |]
      ((userId, walletAccountId, address, simplexDomain, opensKind, groupId, contactLink, channelLink) :. (termEnds, encodeJSON terms, rid, encodeJSON move, NMPReleased, codeShown, now, now))
  where
    (opensKind, groupId) = opensColumns opens

setNameMoveProgress :: DB.Connection -> Int64 -> NameMoveProgress -> UTCTime -> IO ()
setNameMoveProgress db nameOrderId progress now =
  DB.execute db "UPDATE name_orders SET move_progress = ?, updated_at = ? WHERE name_order_id = ? AND stage = 'moving'" (progress, now, nameOrderId)

setMovedNamePlaced :: DB.Connection -> Int64 -> UTCTime -> IO ()
setMovedNamePlaced db nameOrderId now =
  DB.execute db "UPDATE name_orders SET stage = 'placed', move_progress = ?, shown = 1, updated_at = ? WHERE name_order_id = ? AND stage = 'moving'" (NMPMoved, now, nameOrderId)

setMovingNameRefused :: DB.Connection -> Int64 -> Text -> UTCTime -> IO ()
setMovingNameRefused db = nameOrderRefused db "moving"

setNameOrderView :: DB.Connection -> Int64 -> RegistrationView -> Bool -> UTCTime -> IO ()
setNameOrderView db nameOrderId view shown now =
  DB.execute db "UPDATE name_orders SET last_view = ?, shown = ?, updated_at = ? WHERE name_order_id = ?" (encodeJSON view, BI shown, now, nameOrderId)
