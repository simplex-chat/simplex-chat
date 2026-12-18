{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Simplex.Chat.Window where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson.TH as JQ
import qualified Data.Attoparsec.ByteString.Char8 as A
import Data.ByteString.Char8 (ByteString)
import Data.Functor (($>))
import Data.Int (Int64)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, maybeToList)
import Data.Ord (Down (..))
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime)
import Simplex.Chat.Messages
import Simplex.Chat.Messages.CIContent (SMsgDirection (..))
import Simplex.Chat.Protocol (ConnectionEntity (..))
import Simplex.Chat.Types
import Simplex.Messaging.Agent.Protocol (UserId)
import Simplex.Messaging.Encoding.String
import Simplex.Messaging.Parsers (defaultJSON)
import Simplex.Messaging.Util (bshow)

newtype WindowId = WindowId Int64
  deriving (Eq, Ord, Show)

instance StrEncoding WindowId where
  strEncode (WindowId wId) = strEncode wId
  strP = WindowId <$> strP

instance FromJSON WindowId where
  parseJSON v = WindowId <$> parseJSON v

instance ToJSON WindowId where
  toJSON (WindowId wId) = toJSON wId
  toEncoding (WindowId wId) = toEncoding wId

newtype UIVersion = UIVersion Int64
  deriving (Eq, Ord, Show)

instance FromJSON UIVersion where
  parseJSON v = UIVersion <$> parseJSON v

instance ToJSON UIVersion where
  toJSON (UIVersion v) = toJSON v
  toEncoding (UIVersion v) = toEncoding v

data ChatKey = ChatKey {chatType :: ChatType, chatId :: Int64}
  deriving (Eq, Ord, Show)

instance StrEncoding ChatKey where
  strEncode (ChatKey cType cId) = encodeUtf8 (chatTypeStr cType) <> bshow cId
  strP = ChatKey <$> chatTypeP <*> A.decimal
    where
      chatTypeP = "<@" $> CTContactRequest <|> "@" $> CTDirect <|> "#" $> CTGroup <|> "*" $> CTLocal <|> ":" $> CTContactConnection

instance FromJSON ChatKey where
  parseJSON = strParseJSON "ChatKey"

instance ToJSON ChatKey where
  toJSON = strToJSON
  toEncoding = strToJEncoding

data Touched
  = TAll
  | TSome {profiles :: Set UserId, chats :: Set ChatKey, sentTo :: Set ChatKey}
  deriving (Eq, Show)

instance Semigroup Touched where
  TAll <> _ = TAll
  _ <> TAll = TAll
  TSome p c s <> TSome p' c' s' = TSome (p <> p') (c <> c') (s <> s')

instance Monoid Touched where
  mempty = TSome S.empty S.empty S.empty

touchChats :: [ChatKey] -> Touched
touchChats ks = TSome S.empty (S.fromList ks) S.empty

touchProfile :: UserId -> Touched
touchProfile uId = TSome (S.singleton uId) S.empty S.empty

profileChats :: User -> Touched
profileChats User {userId} = touchProfile userId

chatInfoKey :: ChatInfo c -> Maybe ChatKey
chatInfoKey = fmap (\(ChatRef cType cId _) -> ChatKey cType cId) . chatInfoToRef

infoChats :: ChatInfo c -> Touched
infoChats = touchChats . maybeToList . chatInfoKey

aInfoChats :: AChatInfo -> Touched
aInfoChats (AChatInfo _ cInfo) = infoChats cInfo

aChatChats :: AChat -> Touched
aChatChats (AChat _ Chat {chatInfo}) = infoChats chatInfo

itemChats :: AChatItem -> Touched
itemChats (AChatItem _ _ cInfo _) = infoChats cInfo

newItemsChats :: [AChatItem] -> Touched
newItemsChats = foldMap $ \(AChatItem _ msgDir cInfo _) -> case msgDir of
  SMDSnd -> let ks = S.fromList $ maybeToList $ chatInfoKey cInfo in TSome S.empty ks ks
  SMDRcv -> infoChats cInfo

itemUpdateChats :: AChatItemUpdate -> Touched
itemUpdateChats (AChatItemUpdate _ _ cInfo _ _) = infoChats cInfo

reactionChats :: ACIReaction -> Touched
reactionChats (ACIReaction _ _ cInfo _) = infoChats cInfo

contactChats :: Contact -> Touched
contactChats Contact {contactId, activeConn, contactRequestId} =
  touchChats $
    ChatKey CTDirect contactId
      : [ChatKey CTContactConnection connId | Connection {connId} <- maybeToList activeConn]
        <> [ChatKey CTContactRequest reqId | reqId <- maybeToList contactRequestId]

groupChats :: GroupInfo -> Touched
groupChats GroupInfo {groupId} = touchChats [ChatKey CTGroup groupId]

pccChats :: PendingContactConnection -> Touched
pccChats PendingContactConnection {pccConnId} = touchChats [ChatKey CTContactConnection pccConnId]

requestChats :: UserContactRequest -> Touched
requestChats UserContactRequest {contactRequestId} = touchChats [ChatKey CTContactRequest contactRequestId]

entityChats :: ConnectionEntity -> Touched
entityChats = \case
  RcvDirectMsgConnection {entityConnection = Connection {connId}, contact} -> maybe (touchChats [ChatKey CTContactConnection connId]) contactChats contact
  RcvGroupMsgConnection {groupInfo} -> groupChats groupInfo
  UserContactConnection {} -> mempty

hostChats :: GroupMember -> Touched
hostChats GroupMember {activeConn} = touchChats [ChatKey CTContactConnection connId | Connection {connId} <- maybeToList activeConn]

data Marked = MChats (Set ChatKey) | MRange

data Dirty = Dirty {marked :: Marked, sentTo :: Set ChatKey}

noDirty :: Dirty
noDirty = Dirty (MChats S.empty) S.empty

markDirty :: UserId -> Touched -> Dirty -> Dirty
markDirty uId touched Dirty {marked, sentTo} = case touched of
  TAll -> Dirty MRange sentTo
  TSome {profiles, chats, sentTo = sentTo'}
    | uId `S.member` profiles -> Dirty MRange (sentTo <> sentTo')
    | otherwise -> Dirty (markChats chats) (sentTo <> sentTo')
  where
    markChats ks = case marked of
      MChats ks' -> MChats (ks <> ks')
      MRange -> MRange

data RowState = RowState {chatTs :: UTCTime, row :: ByteString}
  deriving (Eq, Show)

data WindowState = WindowState
  { rows :: Map ChatKey RowState,
    order :: Maybe [ChatKey],
    lastMove :: Maybe UTCTime,
    moveDue :: Maybe UTCTime
  }

emptyWindowState :: WindowState
emptyWindowState = WindowState M.empty Nothing Nothing Nothing

firstRows :: Int -> Map ChatKey RowState -> Map ChatKey RowState
firstRows n = M.fromList . take n . sortOn rowOrder . M.toList

rowOrder :: (ChatKey, RowState) -> (Down UTCTime, ChatType, Down Int64)
rowOrder (ChatKey cType cId, RowState {chatTs}) = (Down chatTs, cType, Down cId)

heldAfterRead :: Int -> Set ChatKey -> Map ChatKey RowState -> Map ChatKey RowState -> Maybe (Map ChatKey RowState)
heldAfterRead n ks held rowsRead
  | M.size held >= n && (M.size held' < n || lastRow held' > lastRow held) = Nothing
  | otherwise = Just held'
  where
    held' = firstRows n $ M.union rowsRead (M.withoutKeys held ks)
    lastRow m
      | M.null m = Nothing
      | otherwise = Just $ maximum $ map rowOrder $ M.toList m

data WindowUpdate = WindowUpdate
  { changedRows :: [ChatKey],
    newOrder :: Maybe [ChatKey],
    windowState :: WindowState
  }

moveInterval :: NominalDiffTime
moveInterval = 2

updateWindow :: UTCTime -> Set ChatKey -> Map ChatKey RowState -> WindowState -> WindowUpdate
updateWindow now sentTo held WindowState {rows, order, lastMove} =
  WindowUpdate
    { changedRows = filter (\k -> M.lookup k rows /= M.lookup k held) target,
      newOrder = if Just order' == order then Nothing else Just order',
      windowState = WindowState held (Just order') lastMove' moveDue'
    }
  where
    target = map fst $ sortOn rowOrder $ M.toList held
    sent = fromMaybe [] order
    sentBefore = S.fromList sent
    existing = filter (`S.member` sentBefore) target
    moveIsDue = maybe True ((now >=) . addUTCTime moveInterval) lastMove
    fixed
      | moveIsDue = S.empty
      | otherwise = S.fromList existing `S.difference` sentTo
    order' = keepPositions fixed (filter (`S.member` fixed) sent) target
    existingIn = filter (`S.member` sentBefore)
    moved = existingIn order' /= filter (`M.member` held) sent
    lastMove'
      | moveIsDue && moved = Just now
      | otherwise = lastMove
    moveDue'
      | existingIn order' /= existing = addUTCTime moveInterval <$> lastMove'
      | otherwise = Nothing

keepPositions :: Set ChatKey -> [ChatKey] -> [ChatKey] -> [ChatKey]
keepPositions fixed = go
  where
    go fs (k : ks)
      | k `S.member` fixed, f : fs' <- fs = f : go fs' ks
      | otherwise = k : go fs ks
    go _ [] = []

data WindowChange = WindowChange
  { windowId :: WindowId,
    rows :: [AChat],
    order :: Maybe [ChatKey]
  }
  deriving (Show)

data Frame = Frame
  { version :: UIVersion,
    changes :: [WindowChange]
  }
  deriving (Show)

$(JQ.deriveJSON defaultJSON ''WindowChange)

$(JQ.deriveJSON defaultJSON ''Frame)
