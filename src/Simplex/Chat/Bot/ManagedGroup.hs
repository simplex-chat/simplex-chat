{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -fno-warn-ambiguous-fields #-}

module Simplex.Chat.Bot.ManagedGroup
  ( ManagedGroup (..),
    ManagedGroupStore (..),
    ManagedGroupConfig (..),
    ManagedGroupEvent (..),
    createManagedGroup,
    managedGroupAcceptance,
    managedGroupEvent,
    runManagedGroup,
    logUncaught,
    noOwnerHint,
    orphanHint,
  )
where

import Control.Concurrent.STM (TMVar, TQueue, atomically, flushTQueue, readTMVar, readTQueue)
import Control.Logger.Simple (logError, logNote)
import Control.Monad (forM_, unless, void)
import Control.Monad.Reader (runReaderT)
import Data.Functor ((<&>))
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Text (Text)
import GHC.Stack (HasCallStack, withFrozenCallStack)
import Simplex.Chat.Bot.Store (withDB')
import Simplex.Chat.Controller
import Simplex.Chat.Library.Commands (execChatCommand')
import Simplex.Chat.Markdown (viewName)
import Simplex.Chat.Messages
import Simplex.Chat.Messages.CIContent (CIContent (..))
import Simplex.Chat.Protocol (MsgContent (..))
import Simplex.Chat.Store.Profiles (GroupLinkInfo (..))
import Simplex.Chat.Types
import Simplex.Chat.Types.Preferences (ChatBotCommand, GroupPreferences (..), emptyGroupPrefs)
import Simplex.Chat.Types.Shared (GroupAcceptance (..), GroupMemberRole (..))
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Messaging.Util (catchOwn', tshow)

data ManagedGroup = ManagedGroup
  { groupId :: GroupId,
    ownerSetUp :: Bool
  }

data ManagedGroupStore = ManagedGroupStore
  { getManagedGroup :: DB.Connection -> IO (Maybe ManagedGroup),
    setManagedGroup :: DB.Connection -> GroupId -> CreatedLinkContact -> IO (),
    setOwnerSetUp :: DB.Connection -> GroupId -> IO Bool
  }

data ManagedGroupConfig e = ManagedGroupConfig
  { store :: ManagedGroupStore,
    commands :: [ChatBotCommand],
    onStart :: GroupId -> IO (),
    onCommand :: GroupId -> GroupMemberRole -> Text -> IO (),
    onEvent :: GroupId -> e -> IO (),
    dropSuperseded :: [ManagedGroupEvent e] -> [ManagedGroupEvent e]
  }

data ManagedGroupEvent e
  = MGEJoined GroupId
  | MGEProfileUpdated GroupId
  | MGECommand GroupId GroupMemberRole Text
  | MGEOther e
  deriving (Eq, Show)

createManagedGroup :: ChatController -> ManagedGroupStore -> User -> GroupProfile -> IO (Either Text (GroupInfo, CreatedLinkContact))
createManagedGroup cc ManagedGroupStore {setManagedGroup} User {userId} p =
  chatCmd cc (APINewGroup userId False p) >>= \case
    Right CRGroupCreated {groupInfo = g@GroupInfo {groupId}} ->
      chatCmd cc (APICreateGroupLink groupId GRMember) >>= \case
        Right CRGroupLinkCreated {groupLink = GroupLink {connLinkContact}} ->
          withDB' "setManagedGroup" cc (\db -> setManagedGroup db groupId connLinkContact) <&> \case
            Right () -> Right (g, connLinkContact)
            Left _ -> Left $ "group " <> tshow groupId <> " not recorded - " <> orphanHint (groupName' g)
        r -> pure $ Left $ "group " <> tshow groupId <> " link failed: " <> tshow r <> " - " <> orphanHint (groupName' g)
    r -> pure $ Left $ "group creation failed: " <> tshow r

orphanHint :: GroupName -> Text
orphanHint gName = "delete this orphan group with /d #" <> viewName gName

managedGroupAcceptance :: TMVar ChatController -> ManagedGroupStore -> GroupInfo -> GroupLinkInfo -> Profile -> IO (Either GroupRejectionReason (GroupAcceptance, GroupMemberRole))
managedGroupAcceptance startedCC ManagedGroupStore {getManagedGroup} GroupInfo {groupId} GroupLinkInfo {memberRole} _ = do
  cc <- atomically $ readTMVar startedCC
  withDB' "getManagedGroup" cc getManagedGroup <&> \managed -> Right (acceptance managed, memberRole)
  where
    acceptance = \case
      Right (Just ManagedGroup {groupId = managedGroupId, ownerSetUp}) | managedGroupId == groupId && ownerSetUp -> GAPendingReview
      Right _ -> GAAccepted
      Left _ -> GAPendingReview

managedGroupEvent :: ChatEvent -> Maybe (ManagedGroupEvent e)
managedGroupEvent = \case
  CEvtJoinedGroupMember {groupInfo = GroupInfo {groupId}} -> Just $ MGEJoined groupId
  CEvtGroupUpdated {toGroup = GroupInfo {groupId}} -> Just $ MGEProfileUpdated groupId
  CEvtNewChatItems {chatItems = AChatItem _ _ (GroupChat GroupInfo {groupId} scope) ChatItem {chatDir = CIGroupRcv m, content = CIRcvMsgContent (MCText t), meta = CIMeta {itemDeleted, itemLive}} : _}
    | isNothing scope && isNothing itemDeleted && itemLive /= Just True -> Just $ MGECommand groupId (memberRole' m) t
  _ -> Nothing

runManagedGroup :: ChatController -> ManagedGroupConfig e -> TQueue (ManagedGroupEvent e) -> IO ()
runManagedGroup cc cfg@ManagedGroupConfig {store = ManagedGroupStore {getManagedGroup}, onStart, onCommand, onEvent, dropSuperseded} q =
  readManagedGroup >>= \g_ -> mapM_ start g_ >> serve g_
  where
    serve g_ = do
      evs <- atomically $ (:) <$> readTQueue q <*> flushTQueue q
      g_' <- maybe readManagedGroup (pure . Just) g_
      forM_ g_' $ \ManagedGroup {groupId} -> mapM_ (logUncaught . handle groupId) (dropSuperseded evs)
      serve g_'
    readManagedGroup = either (const Nothing) id <$> withDB' "getManagedGroup" cc getManagedGroup
    start ManagedGroup {groupId} = do
      restoreProfile cc cfg groupId
      setUpOwner cc cfg groupId
      onStart groupId
    handle groupId = \case
      MGEJoined gId | gId == groupId -> setUpOwner cc cfg groupId
      MGEProfileUpdated gId | gId == groupId -> restoreProfile cc cfg groupId
      MGECommand gId role t | gId == groupId -> onCommand groupId role t
      MGEOther e -> onEvent groupId e
      _ -> pure ()

logUncaught :: HasCallStack => IO () -> IO ()
logUncaught a = a `catchOwn'` withFrozenCallStack (logError . tshow)

restoreProfile :: ChatController -> ManagedGroupConfig e -> GroupId -> IO ()
restoreProfile cc cfg@ManagedGroupConfig {store = ManagedGroupStore {getManagedGroup}} groupId =
  withDB' "getManagedGroup" cc getManagedGroup >>= \case
    Right (Just ManagedGroup {ownerSetUp}) ->
      chatCmd cc (APIGroupInfo groupId) >>= \case
        Right CRGroupInfo {groupInfo} -> syncProfile cc cfg ownerSetUp groupInfo
        r -> logError ("managed group info failed: " <> tshow r)
    _ -> pure ()

syncProfile :: ChatController -> ManagedGroupConfig e -> Bool -> GroupInfo -> IO ()
syncProfile cc ManagedGroupConfig {commands} ownerSetUp GroupInfo {groupId, membership, groupProfile} =
  unless (p' == groupProfile || not (memberCurrent membership && memberRole' membership == GROwner)) $
    chatCmd cc (APIUpdateGroupProfile groupId p') >>= \case
      Right CRGroupUpdated {} -> logNote "managed group profile updated"
      r -> logError ("managed group profile update failed: " <> tshow r)
  where
    p' = managedProfile commands ownerSetUp groupProfile

managedProfile :: [ChatBotCommand] -> Bool -> GroupProfile -> GroupProfile
managedProfile cmds ownerSetUp p@GroupProfile {groupPreferences, memberAdmission} =
  p {groupPreferences = Just (prefs {commands = Just cmds} :: GroupPreferences), memberAdmission = admission}
  where
    prefs = fromMaybe emptyGroupPrefs groupPreferences
    admission
      | ownerSetUp = Just (fromMaybe emptyGroupMemberAdmission memberAdmission) {review = Just MCAll}
      | otherwise = memberAdmission

setUpOwner :: ChatController -> ManagedGroupConfig e -> GroupId -> IO ()
setUpOwner cc cfg@ManagedGroupConfig {store = ManagedGroupStore {getManagedGroup, setOwnerSetUp}} groupId =
  withDB' "getManagedGroup" cc getManagedGroup >>= \case
    Right (Just ManagedGroup {ownerSetUp}) ->
      chatCmd cc (APIListMembers groupId) >>= \case
        Right CRGroupMembers {group = Group {groupInfo = g@GroupInfo {membership}, members}}
          | not (memberCurrent membership) -> pure ()
          | any (\m -> memberRole' m == GROwner && memberCurrent m) members -> do
              unless ownerSetUp $ void $ withDB' "setOwnerSetUp" cc (`setOwnerSetUp` groupId)
              syncProfile cc cfg True g
          | ownerSetUp -> logError $ noOwnerHint (groupName' g)
          | otherwise -> forM_ (listToMaybe $ sortOn groupMemberId' $ filter joined members) $ promoteFirstOwner g
        r -> logError $ "managed group members not listed: " <> tshow r
    _ -> pure ()
  where
    joined m = memberStatus m `elem` [GSMemConnected, GSMemComplete]
    promoteFirstOwner g member =
      withDB' "setOwnerSetUp" cc (`setOwnerSetUp` groupId) >>= \case
        Right True -> do
          chatCmd cc (APIMembersRole groupId (groupMemberId' member :| []) GROwner) >>= \case
            Right CRMembersRoleUser {members = _ : _} -> logNote $ "managed group owner promoted: member " <> tshow (groupMemberId' member)
            r -> logError $ "managed group owner promotion failed: " <> tshow r <> " - " <> noOwnerHint (groupName' g)
          syncProfile cc cfg True g
        _ -> pure ()

noOwnerHint :: GroupName -> Text
noOwnerHint gName =
  "the managed group has no member owner, make one with /mr #" <> viewName gName <> " <member> owner"
    <> ", or a member pending review with /accept member #" <> viewName gName <> " @<member> owner"

chatCmd :: ChatController -> ChatCommand -> IO (Either ChatError ChatResponse)
chatCmd cc cmd = runReaderT (execChatCommand' cmd 0) cc
