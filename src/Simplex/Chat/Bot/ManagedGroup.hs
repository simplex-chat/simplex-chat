{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Simplex.Chat.Bot.ManagedGroup
  ( ManagedGroup (..),
    ManagedGroupStore (..),
    ManagedGroupConfig (..),
    ManagedGroupEvent (..),
    createManagedGroup,
    managedGroupAcceptance,
    managedGroupEvent,
    runManagedGroup,
  )
where

import Control.Concurrent.STM (TMVar, TQueue)
import Data.Text (Text)
import Simplex.Chat.Controller (ChatController, ChatEvent)
import Simplex.Chat.Store.Profiles (GroupLinkInfo (..))
import Simplex.Chat.Types
import Simplex.Chat.Types.Preferences (ChatBotCommand)
import Simplex.Chat.Types.Shared (GroupAcceptance (..), GroupMemberRole)
import qualified Simplex.Messaging.Agent.Store.DB as DB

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

createManagedGroup :: ChatController -> ManagedGroupStore -> User -> GroupProfile -> IO (Either Text (GroupInfo, CreatedLinkContact))
createManagedGroup _ _ _ _ = pure $ Left "not supported"

managedGroupAcceptance :: TMVar ChatController -> ManagedGroupStore -> GroupInfo -> GroupLinkInfo -> Profile -> IO (Either GroupRejectionReason (GroupAcceptance, GroupMemberRole))
managedGroupAcceptance _ _ _ GroupLinkInfo {memberRole} _ = pure $ Right (GAAccepted, memberRole)

managedGroupEvent :: ChatEvent -> Maybe (ManagedGroupEvent e)
managedGroupEvent _ = Nothing

runManagedGroup :: ChatController -> ManagedGroupConfig e -> TQueue (ManagedGroupEvent e) -> IO ()
runManagedGroup _ _ _ = pure ()
