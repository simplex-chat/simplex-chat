{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}

module Broadcast.Bot where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Control.Monad
import Data.Maybe (maybeToList)
import qualified Data.Text as T
import Broadcast.Options
import Simplex.Chat.Bot
import Simplex.Chat.Bot.KnownContacts
import Simplex.Chat.Controller
import Simplex.Chat.Core
import Simplex.Chat.Messages
import Simplex.Chat.Messages.CIContent
import Simplex.Chat.Options
import Simplex.Chat.Protocol (MsgContent (..))
import Simplex.Chat.Types
import qualified Simplex.Messaging.TMap as TM
import Simplex.Messaging.Util (tshow)
import System.Directory (getAppUserDataDirectory)

welcomeGetOpts :: IO BroadcastBotOpts
welcomeGetOpts = do
  appDir <- getAppUserDataDirectory "simplex"
  opts@BroadcastBotOpts {coreOptions} <- getBroadcastBotOpts appDir "simplex_status_bot"
  putStrLn $ "SimpleX Chat Bot v" ++ versionNumber
  printDbOpts coreOptions
  pure opts

broadcastBot :: BroadcastBotOpts -> User -> ChatController -> IO ()
broadcastBot BroadcastBotOpts {publishers, welcomeMessage, prohibitedMessage} _user cc = do
  initializeBotAddress cc
  partialItems <- TM.emptyIO :: IO (TM.TMap ContactId (ChatItemId, MsgContent))
  forever $ do
    (_, evt) <- atomically . readTBQueue $ outputQ cc
    case evt of
      Right (CEvtContactConnected _ ct _) -> do
        contactConnected ct
        sendMessage cc ct welcomeMessage
      Right CEvtNewChatItems {chatItems = (AChatItem _ SMDRcv (DirectChat ct) ci@ChatItem {meta = CIMeta {itemPartial}, content = CIRcvMsgContent mc}) : _}
        | sender `notElem` publishers -> do
            sendReply prohibitedMessage
            deleteMessage cc ct $ chatItemId' ci
        | otherwise -> do
            held <- maybeToList <$> atomically (TM.lookupDelete (contactId' ct) partialItems)
            items <-
              if
                | not (allowContent mc) -> held <$ sendReply "!1 Message is not supported!"
                | itemPartial == Just True -> held <$ atomically (TM.insert (contactId' ct) (chatItemId' ci, mc) partialItems)
                | otherwise -> pure $ held <> [(chatItemId' ci, mc)]
            void $ forkIO $ mapM_ (uncurry $ broadcast ct) items
        where
          sendReply = sendComposedMessage cc ct (Just $ chatItemId' ci) . MCText
          sender = KnownContact {contactId = contactId' ct, localDisplayName = localDisplayName' ct}
          allowContent = \case
            MCText _ -> True
            MCLink {} -> True
            MCImage {} -> True
            _ -> False
      Right (CEvtChatItemUpdated _ (AChatItemUpdate _ SMDRcv (DirectChat ct) ci@ChatItem {meta = CIMeta {itemPartial}, content = CIRcvMsgContent mc} _)) -> do
        complete_ <-
          atomically $
            TM.lookup (contactId' ct) partialItems >>= \case
              Just (heldItemId, _)
                | heldItemId == chatItemId' ci ->
                    if itemPartial == Just True
                      then Nothing <$ TM.insert (contactId' ct) (heldItemId, mc) partialItems
                      else Just (heldItemId, mc) <$ TM.delete (contactId' ct) partialItems
              _ -> pure Nothing
        forM_ complete_ $ void . forkIO . uncurry (broadcast ct)
      _ -> pure ()
  where
    contactConnected ct = putStrLn $ T.unpack (localDisplayName' ct) <> " connected"
    broadcast ct itemId mc =
      sendChatCmd cc (SendMessageBroadcast mc) >>= \case
        Right CRBroadcastSent {successes, failures} ->
          sendComposedMessage cc ct (Just itemId) $ MCText $ "Forwarded to " <> tshow successes <> " contact(s), " <> tshow failures <> " errors"
        r -> putStrLn $ "Error broadcasting message: " <> show r
