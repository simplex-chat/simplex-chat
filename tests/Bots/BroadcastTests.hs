{-# LANGUAGE CPP #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Bots.BroadcastTests where

import Broadcast.Bot
import Broadcast.Options
import ChatClient
import ChatTests.DBUtils
import ChatTests.Utils
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (bracket)
import Simplex.Chat.Bot.KnownContacts
import Simplex.Chat.Core
import Simplex.Chat.Options (ChatOpts (..), CoreChatOpts (..))
import Simplex.Chat.Options.DB
import Simplex.Chat.Types (ChatPeerType (..), Profile (..))
import Test.Hspec hiding (it)
#if !defined(dbPostgres)
import System.FilePath ((</>))
#endif

broadcastBotTests :: SpecWith TestParams
broadcastBotTests = do
  it "should broadcast message" testBroadcastMessages
  it "should broadcast long message whole" testBroadcastLongMessage

withBroadcastBot :: TestParams -> BroadcastBotOpts -> IO () -> IO ()
withBroadcastBot ps opts test =
  bracket (forkIO bot) killThread (\_ -> threadDelay 500000 >> test)
  where
    bot = simplexChatCore (fst $ testPortsCfg ps testCfg testOpts) (mkChatOpts opts) $ broadcastBot opts

broadcastBotProfile :: Profile
broadcastBotProfile = Profile {displayName = "broadcast_bot", fullName = "Broadcast Bot", shortDescr = Nothing, description = Nothing, image = Nothing, contactLink = Nothing, peerType = Just CPTBot, preferences = Nothing, badge = Nothing, contactDomain = Nothing}

mkBotOpts :: TestParams -> [KnownContact] -> BroadcastBotOpts
mkBotOpts ps publishers =
  BroadcastBotOpts
    { coreOptions =
        coreOpts
          { dbOptions =
#if defined(dbPostgres)
              testClientDBOpts ps botDbPrefix
#else
              (dbOptions testCoreOpts)
                {dbFilePrefix = tmpPath ps </> botDbPrefix}
#endif

          },
      botDisplayName = "broadcast_bot",
      publishers,
      welcomeMessage = defaultWelcomeMessage publishers,
      prohibitedMessage = defaultWelcomeMessage publishers
    }
  where
    (_, ChatOpts {coreOptions = coreOpts}) = testPortsCfg ps testCfg testOpts

botDbPrefix :: FilePath
botDbPrefix = "broadcast_bot"

testBroadcastMessages :: HasCallStack => TestParams -> IO ()
testBroadcastMessages ps = do
  botLink <-
    withNewTestChat ps botDbPrefix broadcastBotProfile $ \bc_bot ->
      withNewTestChat ps "alice" aliceProfile $ \alice -> do
        connectUsers bc_bot alice
        bc_bot ##> "/ad"
        getContactLink bc_bot True
  let botOpts = mkBotOpts ps [KnownContact 2 "alice"]
  withBroadcastBot ps botOpts $
    withTestChat ps "alice" $ \alice ->
      withNewTestChat ps "bob" bobProfile $ \bob ->
        withNewTestChat ps "cath" cathProfile $ \cath -> do
          alice <## "subscribed 1 connections on server localhost"
          bob `connectVia` botLink
          bob #> "@broadcast_bot hello"
          bob <# "broadcast_bot> > hello"
          bob <## "      Hello! I am a broadcast bot."
          bob <## "I broadcast messages to all connected users from @alice."
          cath `connectVia` botLink
          alice #> "@broadcast_bot hello all!"
          alice <# "broadcast_bot> hello all!" -- we broadcast to the sender too, /feed is used by bot
          bob <# "broadcast_bot> hello all!"
          cath <# "broadcast_bot> hello all!"
          alice <# "broadcast_bot> > hello all!"
          alice <## "      Forwarded to 3 contact(s), 0 errors"

testBroadcastLongMessage :: HasCallStack => TestParams -> IO ()
testBroadcastLongMessage ps = do
  botLink <-
    withNewTestChat ps botDbPrefix broadcastBotProfile $ \bc_bot ->
      withNewTestChat ps "alice" aliceProfile $ \alice -> do
        connectUsers bc_bot alice
        bc_bot ##> "/ad"
        getContactLink bc_bot True
  withBroadcastBot ps (mkBotOpts ps [KnownContact 2 "alice"]) $
    withTestChat ps "alice" $ \alice ->
      withNewTestChat ps "bob" bobProfile $ \bob -> do
        alice <## "subscribed 1 connections on server localhost"
        bob `connectVia` botLink
        Right _ <- sendChatCmdStr (chatController alice) ("@broadcast_bot " <> multilineText 'a' 16)
        receiveMultiline bob "broadcast_bot> " 'a' 16 ""
        receiveMultiline alice "broadcast_bot> " 'a' 16 ""
        alice <# ("broadcast_bot> > " <> replicate 120 'a' <> "...")
        alice <## "      Forwarded to 2 contact(s), 0 errors"

connectVia :: HasCallStack => TestCC -> String -> IO ()
cc `connectVia` botLink = do
  cc ##> ("/c " <> botLink)
  cc <## "connection request sent!"
  cc <## "broadcast_bot (Broadcast Bot): contact is connected"
  cc <# "broadcast_bot> Hello! I am a broadcast bot."
  cc <## "I broadcast messages to all connected users from @alice."
