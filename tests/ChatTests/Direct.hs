{-# LANGUAGE CPP #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PostfixOperators #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

module ChatTests.Direct where

import ChatClient
import ChatTests.DBUtils
import ChatTests.Groups (itemPriority, lastSndEventPriority, lastSndMsgPriority, rcvItemPrioritiesCfg)
import ChatTests.Utils
import Control.Concurrent (newEmptyMVar, putMVar, readMVar, threadDelay)
import Control.Concurrent.Async (concurrently_, poll, wait)
import Control.Monad (forM_, void, (>=>))
import Control.Monad.Except (runExceptT)
import Control.Monad.Reader (runReaderT)
import Data.Either (isLeft, isRight)
import Data.Aeson (ToJSON)
import qualified Data.Aeson as J
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.List (intercalate, isPrefixOf, stripPrefix)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing)
import qualified Data.Text as T
import GHC.Conc (ThreadStatus (..), threadStatus)
import Simplex.Chat.AppSettings (defaultAppSettings)
import qualified Simplex.Chat.AppSettings as AS
import Simplex.Chat.Call
import Simplex.Chat.Controller (CM, ChatConfig (..), ChatController (..), ChatError, ChatErrorType (..), ChatEvent (..), ChatHooks (..), PresetServers (..), defaultChatHooks, throwChatError, toView, withStore', withStoreTx)
import Simplex.Chat.Messages (AChatItemUpdate (..), CIMeta (CIMeta, itemText), ChatItem (ChatItem, meta), ChatItemId)
import Simplex.Chat.Options
import Simplex.Chat.Protocol (MsgPriority (..), supportedChatVRange)
import Simplex.Chat.Terminal.Notification (hideException)
import Simplex.Chat.Terminal.Output (ChatTerminal (ChatTerminal, activeTo))
import Simplex.Chat.Types (ContactId, VersionRangeChat, authErrDisableCount, sameVerificationCode, verificationCode, data VersionChat)
import Simplex.Messaging.Agent.Env.SQLite
import Simplex.Messaging.Agent.RetryInterval
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Messaging.Client (NetworkTimeout (..), defaultNetworkConfig)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Encoding.String (strEncode)
import Simplex.Messaging.Server.Env.STM hiding (subscriptions)
import Simplex.Messaging.Transport
import Simplex.Messaging.Util (catchAllErrors, safeDecodeUtf8)
import Simplex.Messaging.Version
import System.Directory (copyFile, doesDirectoryExist, doesFileExist)
import System.Mem.Weak (deRefWeak)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Hspec hiding (it)
#if defined(dbPostgres)
import Database.PostgreSQL.Simple (Only (..))
#else
import Database.SQLite.Simple (Only (..))
import Simplex.Chat.Options.DB
import Simplex.Chat.Terminal.Input (updateTermState)
import Simplex.Chat.Terminal.Output (TerminalState (inputString), mkTermState)
import System.Terminal (Key (TabKey))
#endif
#if defined(test_hooks)
import Control.Concurrent.Async (async)
import Control.Concurrent.STM (check, readTVar, swapTVar, writeTVar)
import Simplex.Chat.Core (sendChatCmdStr)
import Simplex.Chat.Messages (AChatItem (..))
import Simplex.Messaging.Agent (getConnectionsVerifyCodes)
import Simplex.Messaging.Util (whenM)
import System.Timeout (timeout)
#if !defined(dbPostgres)
import qualified Database.SQLite.Simple as SQL
#endif
#endif

chatDirectTests :: SpecWith TestParams
chatDirectTests = do
  describe "direct messages" $ do
    describe "add contact and send/receive messages" testAddContact
    it "retry connecting via the same link" testRetryConnecting
    it "retry connecting via the same link with client timeout" testRetryConnectingClientTimeout
    it "mark multiple messages as read" testMarkReadDirect
    it "clear chat with contact" testContactClear
    it "deleting contact deletes profile" testDeleteContactDeletesProfile
    it "delete contact keeping conversation" testDeleteContactKeepConversation
    it "delete conversation keeping contact" testDeleteConversationKeepContact
    it "delete contact connected via invitation with notice" testDeleteContactInvitationNotice
    it "archive contact" testArchiveContact
    it "direct message quoted replies" testDirectMessageQuotedReply
    it "direct message update" testDirectMessageUpdate
    it "updated item event has the previous item" testDirectMessageUpdatePrevItem
    it "update as new is ignored in a direct chat" testDirectUpdateAsNewIgnored
    it "receiver drops an edit after 78 hours" testDirectEditReceiverLimit
    it "direct message edit history" testDirectMessageEditHistory
    it "direct message delete" testDirectMessageDelete
    it "direct message delete multiple" testDirectMessageDeleteMultiple
    it "direct message delete multiple (many chat batches)" testDirectMessageDeleteMultipleManyBatches
    it "direct live message" testDirectLiveMessage
    it "direct timed message" testDirectTimedMessage
    it "direct silent message" testDirectSilentMessage
    it "silent message does not change terminal active chat" testDirectSilentMessageTerminal
    it "repeat AUTH errors disable contact" testRepeatAuthErrorsDisableContact
    it "should send multiline message" testMultilineMessage
    it "send large message" testLargeMessage
    it "chain addresses in a received message" testChainAddressesMessage
    it "phone link" testPhoneLink
    it "initial chat pagination" testChatPaginationInitial
    it "skip handled message redelivered after failed acknowledgement" testRedeliveredMessage
    it "skip handled message redelivered after chat stop" testRedeliveredHandledMessage
    it "skip handled message redelivered after reconnection" testRedeliveredAfterReconnect
    it "skip handled batch redelivered after chat stop" testRedeliveredBatch
    it "skip integrity error of redelivered receipt" testRedeliveredReceiptIntegrity
    it "skip integrity error of handled message redelivered after chat stop" testRedeliveredHandledIntegrity
    it "roll back writes and events of a failed store transaction" testStoreTxRollback
    it "commit store transaction without the writes of a failed store call" testStoreTxSavepoint
    it "rethrow the error of a nested store transaction" testStoreTxNested
    it "receive message again after its handling failed to commit" testRedeliveredUncommittedMessage
    it "receive contact deletion again after its handling failed to commit" testRedeliveredUncommittedContactDeletion
#if !defined(dbPostgres)
    it "roll back store transaction after a failed savepoint rollback" testStoreTxAborted
#endif
#if defined(test_hooks)
    it "suspend chat after the open message transaction ends" testSuspendDuringHandling
    it "receive messages after activation during the suspension wait" testActivateDuringSuspension
#if !defined(dbPostgres)
    it "handle message once when its commit is retried" testRetriedCommit
#endif
    it "receive file accepted while its description is handled" testReceiveFileDuringDescriptionHandling
    it "set chat TTL while a file description is handled" testChatLockDuringDescriptionHandling
#endif
  describe "batch send messages" $ do
    it "send multiple messages api" testSendMulti
    it "send multiple timed messages" testSendMultiTimed
    it "send multiple messages, including quote" testSendMultiWithQuote
    it "send multiple messages (many chat batches)" testSendMultiManyBatches
  describe "duplicate contacts" $ do
    it "duplicate contacts are separate (contacts don't merge)" testDuplicateContactsSeparate
    it "new contact is separate with multiple duplicate contacts (contacts don't merge)" testDuplicateContactsMultipleSeparate
  describe "invitation link connection plan" $ do
    it "invitation link ok to connect" testPlanInvitationLinkOk
    it "own invitation link" testPlanInvitationLinkOwn
    it "connecting via invitation link" testPlanInvitationLinkConnecting
  describe "SMP servers" $ do
    it "get and set SMP servers" testGetSetSMPServers
    it "test SMP server connection" testTestSMPServerConnection
  describe "XFTP servers" $ do
    it "get and set XFTP servers" testGetSetXFTPServers
    it "test XFTP server connection" testTestXFTPServer
  describe "operators and usage conditions" $ do
    it "get and enable operators, accept conditions" testOperators
  describe "async connection handshake" $ do
    it "connect when initiating client goes offline" $ testAsyncInitiatingOffline True
    it "connect when accepting client goes offline" $ testAsyncAcceptingOffline True
    it "connect, fully asynchronous (when clients are never simultaneously online)" $ testFullAsyncFast
  describe "webrtc calls api" $ do
    it "negotiate call" testNegotiateCall
    it "negotiate call between current and v1 clients" testNegotiateCallV1
    it "mark expired call invitation missed on restore" testExpireCallInvitation
    it "mark call invitation missed when the caller ends the call" testMissedCall
  describe "maintenance mode" $ do
    it "stop chat stops all threads, start chat restarts them" testStopStartChat
    it "start chat recorded for the apps" testStartChatFixture
#if !defined(dbPostgres)
    it "start/stop/export/import chat" testMaintenanceMode
    it "export/import chat with files" testMaintenanceModeWithFiles
    it "encrypt/decrypt database" testDatabaseEncryption
#endif
  describe "connections synchronization" $ do
    it "should report users missing in agent" testConnSyncMissingAgentUsers
    it "should remove and report extra users in agent" testConnSyncExtraAgentUsers
    it "should report connections missing in agent" testConnSyncMissingAgentConns
    it "should remove and report extra connections in agent" testConnSyncExtraAgentConns
  describe "coordination between app and NSE" $ do
    it "should not subscribe in NSE and subscribe in the app" testSubscribeAppNSE
  describe "mute/unmute messages" $ do
    it "mute/unmute contact" testMuteContact
    it "mute/unmute group and member" testMuteGroup
  describe "multiple users" $ do
    it "create second user" testCreateSecondUser
    it "multiple users subscribe and receive messages after restart" testUsersSubscribeAfterRestart
    it "both users have contact link" testMultipleUserAddresses
    it "service request and response over a DR address" testServiceRequestResponse
    it "signed service request delivers the verified key" testSignedServiceRequest
    it "service request dropped when service processing is off" testServiceRequestDroppedWhenOff
    it "service request to a non-DR address fails fast" testServiceRequestNonDRAddress
    it "create user with same servers" testCreateUserSameServers
    it "delete user" testDeleteUser
    it "delete user with chat tags" testDeleteUserChatTags
    it "rejects raw chat TTL updates for another user's chat" testRejectCrossUserChatTTL
    it "users have different chat item TTL configuration, chat items expire" testUsersDifferentCIExpirationTTL
    it "chat items expire after restart for all users according to per user configuration" testUsersRestartCIExpiration
    it "chat items only expire for users who configured expiration" testEnableCIExpirationOnlyForOneUser
    it "disabling chat item expiration doesn't disable it for other users" testDisableCIExpirationOnlyForOneUser
    it "both users have configured timed messages with contacts, messages expire, restart" testUsersTimedMessages
    it "user profile privacy: hide profiles and notifications" testUserPrivacy
    it "set direct chat expiration TTL" testSetDirectChatTTL
  describe "settings" $ do
    it "set chat item expiration TTL" testSetChatItemTTL
    it "save/get app settings" testAppSettings
  describe "terminal" $ do
    it "should stop a notification at its time limit" $ \_ ->
      timeout 100000 (hideException (\_ -> threadDelay 1000000) ()) `shouldReturn` Nothing
#if !defined(dbPostgres)
    it "should stop a name completion at its time limit" testNameCompletionTimeLimit
#endif
  describe "connection switch" $ do
    it "switch contact to a different queue" testSwitchContact
    it "stop switching contact to a different queue" testAbortSwitchContact
    it "switch group member to a different queue" testSwitchGroupMember
    it "stop switching group member to a different queue" testAbortSwitchGroupMember
  describe "connection verification code" $ do
    it "verificationCode function converts ByteString to series of digits" $ \_ ->
      verificationCode (C.sha256Hash "abcd") `shouldBe` "61889 38426 63934 09576 96390 79389 84124 85253 63658 69469 70853 37788 95900 68296 20156 25"
    it "sameVerificationCode function should ignore spaces" $ \_ ->
      sameVerificationCode "123 456 789" "12345 6789" `shouldBe` True
    it "mark contact verified" testMarkContactVerified
    it "mark group member verified" testMarkGroupMemberVerified
#if !defined(dbPostgres)
  -- TODO [postgres] restore from outdated db backup (same as in agent)
  describe "message errors" $ do
    it "show message decryption error" testMsgDecryptError
    it "should report ratchet de-synchronization, synchronize ratchets" testSyncRatchet
    it "synchronize ratchets, reset connection code" testSyncRatchetCodeReset
#endif
  describe "message reactions" $ do
    it "set message reactions" testSetMessageReactions
  describe "delivery receipts" $ do
    it "should send delivery receipts" testSendDeliveryReceipts
    it "should send delivery receipts depending on configuration" testConfigureDeliveryReceipts
    it "should clear receipt overrides of one profile only" testClearReceiptOverridesOfProfile
  describe "link content filter" $ do
    it "filter chat by link content" testLinkContentFilter
  describe "negotiate connection peer chat protocol version range" $ do
    describe "peer version range correctly set for new connection via invitation" $ do
      testInvVRange supportedChatVRange supportedChatVRange
      testInvVRange supportedChatVRange vr11
      testInvVRange vr11 supportedChatVRange
      testInvVRange vr11 vr11
    describe "peer version range correctly set for new connection via contact request" $ do
      testReqVRange supportedChatVRange supportedChatVRange
      testReqVRange supportedChatVRange vr11
      testReqVRange vr11 supportedChatVRange
      testReqVRange vr11 vr11
    it "update peer version range on received messages" testUpdatePeerChatVRange
  where
    testInvVRange vr1 vr2 = it (vRangeStr vr1 <> " - " <> vRangeStr vr2) $ testConnInvChatVRange vr1 vr2
    testReqVRange vr1 vr2 = it (vRangeStr vr1 <> " - " <> vRangeStr vr2) $ testConnReqChatVRange vr1 vr2

testAddContact :: HasCallStack => SpecWith TestParams
testAddContact = versionTestMatrix2 runTestAddContact
  where
    runTestAddContact pqExpected withShortLink alice bob = do
      alice ##> "/_connect 1"
      inv <- (if withShortLink then getInvitation else getInvitationNoShortLink) alice
      bob ##> ("/_connect 1 " <> inv)
      bob <## "confirmation sent!"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob): contact is connected")
      threadDelay 100000
      chatsEmpty
      alice #> "@bob hello there 🙂"
      bob <# "alice> hello there 🙂"
      alice ##> "/_unread chat @2 on"
      alice <## "ok"
      alice ##> "/_unread chat @2 off"
      alice <## "ok"
      chatsOneMessage
      bob #> "@alice hello there"
      alice <# "bob> hello there"
      bob #> "@alice how are you?"
      alice <# "bob> how are you?"
      chatsManyMessages
      where
        chatsEmpty = do
          alice @@@ [("@bob", lastChatFeature)]
          alice #$> ("/_get chat @2 count=100", chat, features)
          bob @@@ [("@alice", lastChatFeature)]
          bob #$> ("/_get chat @2 count=100", chat, features)
        chatsOneMessage = do
          alice @@@ [("@bob", "hello there 🙂")]
          alice #$> ("/_get chat @2 count=100", chat, features <> [(1, "hello there 🙂")])
          bob @@@ [("@alice", "hello there 🙂")]
          bob #$> ("/_get chat @2 count=100", chat, features <> [(0, "hello there 🙂")])
        chatsManyMessages = do
          alice @@@ [("@bob", "how are you?")]
          alice #$> ("/_get chat @2 count=100", chat, features <> [(1, "hello there 🙂"), (0, "hello there"), (0, "how are you?")])
          bob @@@ [("@alice", "how are you?")]
          bob #$> ("/_get chat @2 count=100", chat, features <> [(0, "hello there 🙂"), (1, "hello there"), (1, "how are you?")])
          -- pagination
          alice #$> ("/_get chat @2 after=" <> itemId 1 <> " count=100", chat, [(0, "hello there"), (0, "how are you?")])
          alice #$> ("/_get chat @2 before=" <> itemId 2 <> " count=100", chat, features <> [(1, "hello there 🙂")])
          alice #$> ("/_get chat @2 around=" <> itemId 2 <> " count=2", chat, [(0, "Audio/video calls: enabled"), (1, "hello there 🙂"), (0, "hello there"), (0, "how are you?")])
          -- search
          alice #$> ("/_get chat @2 count=100 search=ello ther", chat, [(1, "hello there 🙂"), (0, "hello there")])
          -- read messages
          alice #$> ("/_read chat @2", id, "ok")
          bob #$> ("/_read chat @2", id, "ok")
          alice #$> ("/read user", id, "ok")
          alice #$> ("/_read user 1", id, "ok")
        features = if pqExpected then chatFeatures else chatFeaturesNoPQ

testRetryConnecting :: HasCallStack => TestParams -> IO ()
testRetryConnecting ps = testChatCfgOpts2 cfg' opts' aliceProfile bobProfile test ps
  where
    tmp = tmpPath ps
    test alice bob = do
      inv <- withSmpServer' serverCfg' $ do
        alice ##> "/_connect 1"
        getInvitation alice
      alice <## "disconnected 1 connections on server localhost"
      bob ##> ("/_connect plan 1 " <> inv)
      bob <## "invitation link: ok to connect"
      _sLinkData <- getTermLine bob
      bob ##> ("/_connect 1 " <> inv)
      bob <##. "smp agent error: BROKER"
      withSmpServer' serverCfg' $ do
        alice <## "subscribed 1 connections on server localhost"
        threadDelay 250000
        bob ##> ("/_connect plan 1 " <> inv)
        bob <## "invitation link: ok to connect"
        _sLinkData <- getTermLine bob
        bob ##> ("/_connect 1 " <> inv)
        bob <## "confirmation sent!"
        concurrently_
          (bob <## "alice (Alice): contact is connected")
          (alice <## "bob (Bob): contact is connected")
        alice #> "@bob message 1"
        bob <# "alice> message 1"
        bob #> "@alice message 2"
        alice <# "bob> message 2"
      bob <## "disconnected 1 connections on server localhost"
      alice <## "disconnected 1 connections on server localhost"
    serverCfg' =
      (smpServerCfg ps)
        { transports = [(smpTestPort2 ps, transport @TLS, False)],
          msgQueueQuota = 2,
          serverStoreCfg = persistentServerStoreCfg tmp
        }
    fastRetryInterval = defaultReconnectInterval {initialInterval = 50000} -- same as in agent tests
    cfg' =
      testCfg
        { agentConfig =
            testAgentCfg
              { quotaExceededTimeout = 1,
                messageRetryInterval = RetryInterval2 {riFast = fastRetryInterval, riSlow = fastRetryInterval},
                persistErrorInterval = 0
              }
        }
    opts' =
      testOpts
        { coreOptions =
            testCoreOpts
              { smpServers = ["smp://LcJUMfVhwD8yxjAiSaDzzGF3-kLG4Uh0Fl_ZIjrRwjI=:server_password@localhost:7003"]
              }
        }

testRetryConnectingClientTimeout :: HasCallStack => TestParams -> IO ()
testRetryConnectingClientTimeout ps = do
  inv <- withSmpServer' serverCfg' $ do
    withNewTestChatCfgOpts ps cfg' opts' "alice" aliceProfile $ \alice -> do
      alice ##> "/_connect 1"
      inv <- getInvitation alice

      withNewTestChatCfgOpts ps cfgZeroTimeout opts' "bob" bobProfile $ \bob -> do
        bob ##> ("/_connect plan 1 " <> inv)
        bob <## "invitation link: ok to connect"
        _sLinkData <- getTermLine bob
        bob ##> ("/_connect 1 " <> inv)
        bob <## ("smp agent error: BROKER {brokerAddress = \"smp://" <> testServerKeyHash <> "@localhost:" <> smpTestPort2 ps <> "\", brokerErr = TIMEOUT}")

      pure inv

  -- TODO enable with slow_servers SMP response delay, the client may drop SKEY before sending
  -- logFile <- readFile $ tmp <> "/smp-server-store.log"
  -- logFile `shouldContain` "SECURE"

  withSmpServer' serverCfg' $ do
    withTestChatCfgOpts ps cfg' opts' "alice" $ \alice -> do
      withTestChatCfgOpts ps cfg' opts' "bob" $ \bob -> do
        threadDelay 250000
        alice <## "subscribed 1 connections on server localhost"
        -- bob <## "1 subscription errors (run with -c option to show each error)"
        bob ##> ("/_connect plan 1 " <> inv)
        bob <## "invitation link: ok to connect"
        _sLinkData <- getTermLine bob
        bob ##> ("/_connect 1 " <> inv)
        bob <## "confirmation sent!"

        concurrently_
          (bob <## "alice (Alice): contact is connected")
          (alice <## "bob (Bob): contact is connected")
        alice #> "@bob message 1"
        bob <# "alice> message 1"
        bob #> "@alice message 2"
        alice <# "bob> message 2"
  where
    tmp = tmpPath ps
    serverCfg' =
      (smpServerCfg ps)
        { transports = [(smpTestPort2 ps, transport @TLS, False)],
          msgQueueQuota = 2,
          serverStoreCfg = persistentServerStoreCfg tmp
        }
    fastRetryInterval = defaultReconnectInterval {initialInterval = 50000} -- same as in agent tests
    cfg' =
      testCfg
        { agentConfig =
            testAgentCfg
              { quotaExceededTimeout = 1,
                messageRetryInterval = RetryInterval2 {riFast = fastRetryInterval, riSlow = fastRetryInterval}
              }
        }
    ChatConfig {presetServers = presetSrvs@PresetServers {netCfg}} = testCfg
    cfgZeroTimeout =
      (testCfg :: ChatConfig)
        { agentConfig =
            testAgentCfg
              { quotaExceededTimeout = 1,
                messageRetryInterval = RetryInterval2 {riFast = fastRetryInterval, riSlow = fastRetryInterval}
              },
          presetServers = presetSrvs {netCfg = (netCfg :: NetworkConfig) {tcpTimeout = NetworkTimeout 0 0}}
        }
    opts' =
      testOpts
        { coreOptions =
            testCoreOpts
              { smpServers = ["smp://LcJUMfVhwD8yxjAiSaDzzGF3-kLG4Uh0Fl_ZIjrRwjI=:server_password@localhost:7003"]
              }
        }

testMarkReadDirect :: HasCallStack => TestParams -> IO ()
testMarkReadDirect = testChat2 aliceProfile bobProfile $ \alice bob -> do
  connectUsers alice bob
  alice #> "@bob 1"
  alice #> "@bob 2"
  alice #> "@bob 3"
  alice #> "@bob 4"
  bob <# "alice> 1"
  bob <# "alice> 2"
  bob <# "alice> 3"
  bob <# "alice> 4"
  bob ##> "/last_item_id"
  i :: ChatItemId <- read <$> getTermLine bob
  let itemIds = intercalate "," $ map show [i - 3 .. i]
  bob #$> ("/_read chat items @2 " <> itemIds, id, "items read for chat")

testChatPaginationInitial :: HasCallStack => TestParams -> IO ()
testChatPaginationInitial = testChatOpts2 opts aliceProfile bobProfile $ \alice bob -> do
  connectUsers alice bob
  -- Wait, otherwise ids are going to be wrong.
  threadDelay 1000000

  -- Send messages from alice to bob
  forM_ ([1 .. 10] :: [Int]) $ \n -> alice #> ("@bob " <> show n)

  -- Bob receives the messages.
  forM_ ([1 .. 10] :: [Int]) $ \n -> bob <# ("alice> " <> show n)

  -- All messages are unread for bob, should return area around unread
  bob #$> ("/_get chat @2 initial=2", chat, [(0, "Voice messages: enabled"), (0, "Audio/video calls: enabled"), (0, "1"), (0, "2"), (0, "3")])

  -- Read next 2 items
  let itemIds = intercalate "," $ map itemId [1 .. 2]
  bob #$> ("/_read chat items @2 " <> itemIds, id, "items read for chat")
  bob #$> ("/_get chat @2 initial=2", chat, [(0, "Audio/video calls: enabled"), (0, "1"), (0, "2"), (0, "3"), (0, "4")])

  -- Read all items
  bob #$> ("/_read chat @2", id, "ok")
  bob #$> ("/_get chat @2 initial=3", chat, [(0, "8"), (0, "9"), (0, "10")])
  bob #$> ("/_get chat @2 initial=5", chat, [(0, "6"), (0, "7"), (0, "8"), (0, "9"), (0, "10")])
  where
    opts =
      testOpts
        { markRead = False
        }

testDuplicateContactsSeparate :: HasCallStack => TestParams -> IO ()
testDuplicateContactsSeparate =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice <##> bob

      alice ##> "/c"
      inv' <- getInvitation alice
      bob ##> ("/c " <> inv')
      bob <## "confirmation sent!"
      concurrently_
        (alice <## "bob_1 (Bob): contact is connected")
        (bob <## "alice_1 (Alice): contact is connected")

      alice <##> bob
      alice #> "@bob_1 1"
      bob <# "alice_1> 1"
      bob #> "@alice_1 2"
      alice <# "bob_1> 2"

      alice @@@ [("@bob", "hey"), ("@bob_1", "2")]
      alice `hasContactProfiles` ["alice", "bob", "bob"]
      bob @@@ [("@alice", "hey"), ("@alice_1", "2")]
      bob `hasContactProfiles` ["bob", "alice", "alice"]

testDuplicateContactsMultipleSeparate :: HasCallStack => TestParams -> IO ()
testDuplicateContactsMultipleSeparate =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice <##> bob

      alice ##> "/c"
      inv' <- getInvitation alice
      bob ##> ("/c " <> inv')
      bob <## "confirmation sent!"
      concurrently_
        (alice <## "bob_1 (Bob): contact is connected")
        (bob <## "alice_1 (Alice): contact is connected")

      alice ##> "/c"
      inv'' <- getInvitation alice
      bob ##> ("/c " <> inv'')
      bob <## "confirmation sent!"
      concurrently_
        (alice <## "bob_2 (Bob): contact is connected")
        (bob <## "alice_2 (Alice): contact is connected")

      alice <##> bob
      alice #> "@bob_1 1"
      bob <# "alice_1> 1"
      bob #> "@alice_1 2"
      alice <# "bob_1> 2"
      alice #> "@bob_2 3"
      bob <# "alice_2> 3"
      bob #> "@alice_2 4"
      alice <# "bob_2> 4"

      alice ##> "/contacts"
      alice <### ["bob (Bob)", "bob_1 (Bob)", "bob_2 (Bob)"]
      bob ##> "/contacts"
      bob <### ["alice (Alice)", "alice_1 (Alice)", "alice_2 (Alice)"]
      alice `hasContactProfiles` ["alice", "bob", "bob", "bob"]
      bob `hasContactProfiles` ["bob", "alice", "alice", "alice"]

testPlanInvitationLinkOk :: HasCallStack => TestParams -> IO ()
testPlanInvitationLinkOk =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      alice ##> "/c"
      inv <- getInvitation alice
      bob ##> ("/_connect plan 1 " <> inv)
      bob <## "invitation link: ok to connect"
      _sLinkData <- getTermLine bob

      bob ##> ("/c " <> inv)
      bob <## "confirmation sent!"
      concurrently_
        (alice <## "bob (Bob): contact is connected")
        (bob <## "alice (Alice): contact is connected")

      bob ##> ("/_connect plan 1 " <> inv)
      bob <## "invitation link: ok to connect" -- conn_req_inv is forgotten after connection
      _sLinkData <- getTermLine bob
      alice <##> bob

testPlanInvitationLinkOwn :: HasCallStack => TestParams -> IO ()
testPlanInvitationLinkOwn ps =
  withNewTestChat ps "alice" aliceProfile $ \alice -> do
    alice ##> "/c"
    inv <- getInvitation alice
    alice ##> ("/_connect plan 1 " <> inv)
    alice <## "invitation link: own link"

    let invSchema2 = linkAnotherSchema inv
    alice ##> ("/_connect plan 1 " <> invSchema2)
    alice <## "invitation link: own link"

    alice ##> ("/c " <> inv)
    alice <## "confirmation sent!"
    alice
      <### [ "alice_1 (Alice): contact is connected",
             "alice_2 (Alice): contact is connected"
           ]

    alice ##> ("/_connect plan 1 " <> inv)
    alice <## "invitation link: ok to connect" -- conn_req_inv is forgotten after connection
    _sLinkData <- getTermLine alice
    threadDelay 100000
    alice @@@ [("@alice_1", lastChatFeature), ("@alice_2", lastChatFeature)]
    alice `send` "@alice_2 hi"
    alice
      <### [ WithTime "@alice_2 hi",
             WithTime "alice_1> hi"
           ]
    alice `send` "@alice_1 hey"
    alice
      <### [ WithTime "@alice_1 hey",
             WithTime "alice_2> hey"
           ]
    alice @@@ [("@alice_1", "hey"), ("@alice_2", "hey")]

testPlanInvitationLinkConnecting :: HasCallStack => TestParams -> IO ()
testPlanInvitationLinkConnecting ps = do
  inv <- withNewTestChat ps "alice" aliceProfile $ \alice -> do
    alice ##> "/c"
    getInvitation alice
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    bob ##> ("/c " <> inv)
    bob <## "confirmation sent!"

    bob ##> ("/_connect plan 1 " <> inv)
    bob <## "invitation link: connecting"

    let invSchema2 = linkAnotherSchema inv
    bob ##> ("/_connect plan 1 " <> invSchema2)
    bob <## "invitation link: connecting"

testContactClear :: HasCallStack => TestParams -> IO ()
testContactClear =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice <##> bob
      threadDelay 500000
      alice #$> ("/clear bob", id, "bob: all messages are removed locally ONLY")
      alice #$> ("/_get chat @2 count=100", chat, [(1,"chat banner")])
      bob #$> ("/clear alice", id, "alice: all messages are removed locally ONLY")
      bob #$> ("/_get chat @2 count=100", chat, [(1,"chat banner")])

testDeleteContactDeletesProfile :: HasCallStack => TestParams -> IO ()
testDeleteContactDeletesProfile =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice <##> bob
      -- alice deletes contact, profile is deleted
      alice ##> "/_delete @2 full notify=on"
      alice <## "bob: contact is deleted"
      bob <## "alice (Alice) deleted contact with you"
      alice ##> "/_contacts 1"
      (alice </)
      alice `hasContactProfiles` ["alice"]
      -- bob deletes contact, profile is deleted
      bob ##> "/d alice"
      bob <## "alice: contact is deleted"
      bob ##> "/contacts"
      (bob </)
      bob `hasContactProfiles` ["bob"]

testDeleteContactKeepConversation :: HasCallStack => TestParams -> IO ()
testDeleteContactKeepConversation =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice <##> bob

      alice ##> "/_delete @2 entity notify=on"
      alice <## "bob: contact is deleted"
      bob <## "alice (Alice) deleted contact with you"

      alice @@@ [("@bob", "hey")]
      alice ##> "@bob hi"
      alice <## "bob: not ready"
      bob @@@ [("@alice", "contact deleted")]
      bob ##> "@alice hey"
      bob <## "alice: not ready"

testDeleteContactInvitationNotice :: HasCallStack => TestParams -> IO ()
testDeleteContactInvitationNotice =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice ##> "/_delete @2 messages notice={\"ttl\":86400}"
      alice <## "bad chat command: notice requires deleting the contact"
      alice ##> "/_delete @2 full notice={\"ttl\":0}"
      alice <## "bad chat command: notice ttl must be positive"
      alice ##> "/_delete @2 full notice={\"ttl\":86400}"
      alice <## "bob: contact is deleted"
      bob <// 500000
      linkNoticesCount bob `shouldReturn` 0

testArchiveContact :: HasCallStack => TestParams -> IO ()
testArchiveContact =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice <##> bob

      alice ##> "/_delete @2 archive notice={}"
      alice <## "bad chat command: notice requires deleting the contact"
      alice ##> "/_delete @2 archive"
      alice <## "bob: contact is deleted"
      chatDeleted alice `shouldReturn` True
      alice #$> ("/_get chat @2 count=1", chat, [(0, "hey")])

      bob #> "@alice hi"
      alice <# "bob> hi"
      chatDeleted alice `shouldReturn` False

      alice ##> "/_delete @2 archive"
      alice <## "bob: contact is deleted"
      alice ##> "/_delete @2 entity notify=off"
      alice <## "bob: contact is deleted"
      chatDeleted alice `shouldReturn` True
      alice ##> "/_delete @2 archive"
      alice <## "bob: contact is deleted"
      chatDeleted alice `shouldReturn` True
      alice #$> ("/_get chat @2 count=1", chat, [(0, "hi")])

      alice ##> "/c"
      _ <- getInvitation alice
      [Only connId] <- withCCTransaction alice $ \db -> DB.query_ db "SELECT max(connection_id) FROM connections" :: IO [Only Int]
      alice ##> ("/_delete :" <> show connId <> " archive")
      alice <## "bad chat command: archive is not supported for pending connections"
  where
    chatDeleted cc = do
      [Only (DB.BI d)] <- withCCTransaction cc $ \db -> DB.query_ db "SELECT chat_deleted FROM contacts WHERE contact_id = 2"
      pure d

testDeleteConversationKeepContact :: HasCallStack => TestParams -> IO ()
testDeleteConversationKeepContact =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice <##> bob

      alice @@@ [("@bob", "hey")]

      alice ##> "/_delete @2 messages"
      alice <## "bob: contact is deleted"

      alice @@@ [("@bob", "chat banner")] -- UI would filter
      bob @@@ [("@alice", "hey")]
      bob #> "@alice hi"
      alice <# "bob> hi"
      alice @@@ [("@bob", "hi")]
      alice <##> bob

testDirectMessageQuotedReply :: HasCallStack => TestParams -> IO ()
testDirectMessageQuotedReply =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice ##> "/_send @2 text hello! how are you?"
      alice <# "@bob hello! how are you?"
      bob <# "alice> hello! how are you?"
      bob #> "@alice hi!"
      alice <# "bob> hi!"
      bob `send` "> @alice (hello) all good - you?"
      bob <# "@alice > hello! how are you?"
      bob <## "      all good - you?"
      alice <# "bob> > hello! how are you?"
      alice <## "      all good - you?"
      bob #$> ("/_get chat @2 count=1", chat', [((1, "all good - you?"), Just (0, "hello! how are you?"))])
      alice #$> ("/_get chat @2 count=1", chat', [((0, "all good - you?"), Just (1, "hello! how are you?"))])
      bob `send` ">> @alice (all good) will tell more"
      bob <# "@alice >> all good - you?"
      bob <## "      will tell more"
      alice <# "bob> >> all good - you?"
      alice <## "      will tell more"
      bob #$> ("/_get chat @2 count=1", chat', [((1, "will tell more"), Just (1, "all good - you?"))])
      alice #$> ("/_get chat @2 count=1", chat', [((0, "will tell more"), Just (0, "all good - you?"))])

testDirectMessageUpdate :: HasCallStack => TestParams -> IO ()
testDirectMessageUpdate =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob

      -- msg id 1
      alice #> "@bob hello 🙂"
      bob <# "alice> hello 🙂"

      -- msg id 2
      bob `send` "> @alice (hello) hi alice"
      bob <# "@alice > hello 🙂"
      bob <## "      hi alice"
      alice <# "bob> > hello 🙂"
      alice <## "      hi alice"

      alice #$> ("/_get chat @2 count=100", chat', chatFeatures' <> [((1, "hello 🙂"), Nothing), ((0, "hi alice"), Just (1, "hello 🙂"))])
      bob #$> ("/_get chat @2 count=100", chat', chatFeatures' <> [((0, "hello 🙂"), Nothing), ((1, "hi alice"), Just (0, "hello 🙂"))])

      alice ##> ("/_update item @2 " <> itemId 1 <> " text hello 🙂")
      alice <## "message didn't change"

      alice ##> ("/_update item @2 " <> itemId 1 <> " text hey 👋")
      alice <# "@bob [edited] hey 👋"
      bob <# "alice> [edited] hey 👋"

      alice #$> ("/_get chat @2 count=100", chat', chatFeatures' <> [((1, "hey 👋"), Nothing), ((0, "hi alice"), Just (1, "hello 🙂"))])
      bob #$> ("/_get chat @2 count=100", chat', chatFeatures' <> [((0, "hey 👋"), Nothing), ((1, "hi alice"), Just (0, "hello 🙂"))])

      -- msg id 3
      bob `send` "> @alice (hey) hey alice"
      bob <# "@alice > hey 👋"
      bob <## "      hey alice"
      alice <# "bob> > hey 👋"
      alice <## "      hey alice"

      alice #$> ("/_get chat @2 count=100", chat', chatFeatures' <> [((1, "hey 👋"), Nothing), ((0, "hi alice"), Just (1, "hello 🙂")), ((0, "hey alice"), Just (1, "hey 👋"))])
      bob #$> ("/_get chat @2 count=100", chat', chatFeatures' <> [((0, "hey 👋"), Nothing), ((1, "hi alice"), Just (0, "hello 🙂")), ((1, "hey alice"), Just (0, "hey 👋"))])

      alice ##> ("/_update item @2 " <> itemId 1 <> " text greetings 🤝")
      alice <# "@bob [edited] greetings 🤝"
      bob <# "alice> [edited] greetings 🤝"

      alice #$> ("/_update item @2 " <> itemId 2 <> " text updating bob's message", id, "cannot update this item")

      alice #$> ("/_get chat @2 count=100", chat', chatFeatures' <> [((1, "greetings 🤝"), Nothing), ((0, "hi alice"), Just (1, "hello 🙂")), ((0, "hey alice"), Just (1, "hey 👋"))])
      bob #$> ("/_get chat @2 count=100", chat', chatFeatures' <> [((0, "greetings 🤝"), Nothing), ((1, "hi alice"), Just (0, "hello 🙂")), ((1, "hey alice"), Just (0, "hey 👋"))])

      bob ##> ("/_update item @2 " <> itemId 2 <> " text hey Alice")
      bob <# "@alice [edited] > hello 🙂"
      bob <## "      hey Alice"
      alice <# "bob> [edited] > hello 🙂"
      alice <## "      hey Alice"

      bob ##> ("/_update item @2 " <> itemId 3 <> " text greetings Alice")
      bob <# "@alice [edited] > hey 👋"
      bob <## "      greetings Alice"
      alice <# "bob> [edited] > hey 👋"
      alice <## "      greetings Alice"

      alice #$> ("/_get chat @2 count=100", chat', chatFeatures' <> [((1, "greetings 🤝"), Nothing), ((0, "hey Alice"), Just (1, "hello 🙂")), ((0, "greetings Alice"), Just (1, "hey 👋"))])
      bob #$> ("/_get chat @2 count=100", chat', chatFeatures' <> [((0, "greetings 🤝"), Nothing), ((1, "hey Alice"), Just (0, "hello 🙂")), ((1, "greetings Alice"), Just (0, "hey 👋"))])

testDirectMessageEditHistory :: HasCallStack => TestParams -> IO ()
testDirectMessageEditHistory =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice #> "@bob hello!"
      bob <# "alice> hello!"

      alice ##> ("/_get item info @2 " <> itemId 1)
      alice <##. "sent at: "
      alice <## "message history:"
      alice .<## ": hello!"
      bob ##> ("/_get item info @2 " <> itemId 1)
      bob <##. "sent at: "
      bob <##. "received at: "
      bob <## "message history:"
      bob .<## ": hello!"

      alice ##> ("/_update item @2 " <> itemId 1 <> " text hey 👋")
      alice <# "@bob [edited] hey 👋"
      bob <# "alice> [edited] hey 👋"

      alice ##> ("/_get item info @2 " <> itemId 1)
      alice <##. "sent at: "
      alice <## "message history:"
      alice .<## ": hey 👋"
      alice .<## ": hello!"
      bob ##> ("/_get item info @2 " <> itemId 1)
      bob <##. "sent at: "
      bob <##. "received at: "
      bob <## "message history:"
      bob .<## ": hey 👋"
      bob .<## ": hello!"

      alice ##> ("/_update item @2 " <> itemId 1 <> " text hello there")
      alice <# "@bob [edited] hello there"
      bob <# "alice> [edited] hello there"

      alice ##> "/item info @bob hello"
      alice <##. "sent at: "
      alice <## "message history:"
      alice .<## ": hello there"
      alice .<## ": hey 👋"
      alice .<## ": hello!"
      bob ##> "/item info @alice hello"
      bob <##. "sent at: "
      bob <##. "received at: "
      bob <## "message history:"
      bob .<## ": hello there"
      bob .<## ": hey 👋"
      bob .<## ": hello!"

      bob #$> ("/_delete item @2 " <> itemId 1 <> " internal", id, "message deleted")

      alice ##> ("/_update item @2 " <> itemId 1 <> " text hey there")
      alice <# "@bob [edited] hey there"
      bob <# "alice> hey there"

      alice ##> "/item info @bob hey"
      alice <##. "sent at: "
      alice <## "message history:"
      alice .<## ": hey there"
      alice .<## ": hello there"
      alice .<## ": hey 👋"
      alice .<## ": hello!"
      bob ##> "/item info @alice hey"
      bob <##. "sent at: "
      bob <##. "received at: "
      bob <## "message history:"
      bob .<## ": hey there"

testDirectMessageUpdatePrevItem :: HasCallStack => TestParams -> IO ()
testDirectMessageUpdatePrevItem ps = do
  updates <- newTVarIO []
  encoded <- newTVarIO []
  events <- newTVarIO []
  let hook _ evt = do
        recordItemEvent events evt
        case evt of
          Right e@CEvtChatItemUpdated {} -> atomically $ modifyTVar' encoded (<> [J.toJSON e])
          _ -> pure ()
        case J.decode . J.encode <$> evt of
          Right (Just (CEvtChatItemUpdated _ (AChatItemUpdate _ _ _ ci prevCi))) -> atomically $ modifyTVar' updates (<> [(itemText' ci, itemText' prevCi)])
          _ -> pure ()
        pure evt
      itemText' :: ChatItem c d -> T.Text
      itemText' ChatItem {meta = CIMeta {itemText}} = itemText
  withNewTestChatCfgOpts ps testCfg {chatHooks = defaultChatHooks {eventHook = Just hook}} testOpts {markRead = False} "alice" aliceProfile $ \alice ->
    withNewTestChat ps "bob" bobProfile $ \bob -> do
      connectUsers alice bob
      eventsFixture "updates/direct-edit" events $ do
        bob #> "@alice hello"
        alice <# "bob> hello"
        withCCTransaction bob (\db -> DB.query db "SELECT item_status FROM chat_items WHERE item_text = ?" (Only ("hello" :: String))) `shouldEventuallyReturn` [Only ("snd_rcvd ok complete" :: String)]
        apiFixture "updates/update-response" bob [] FixtureRequests {frMarkdown = [], frUris = [], frCommands = ["/_update item @2 " <> itemId 1 <> " text hello there"]}
        alice <# "bob> [edited] hello there"
        bob #> "@alice how are you"
        alice <# "bob> how are you"
        bob ##> ("/_update item @2 " <> itemId 1 <> " text hello, alice")
        bob <# "@alice [edited] hello, alice"
        alice <# "bob> [edited] hello, alice"
      alice #$> ("/_delete item @2 " <> itemId 1 <> " internal", id, "message deleted")
      eventsFixture "updates/direct-recreated" events $ do
        bob ##> ("/_update item @2 " <> itemId 1 <> " text hello again")
        bob <# "@alice [edited] hello again"
        alice <# "bob> hello again"
      alice #$> ("/_get chat @2 count=1", chat, [(0, "hello again")])
      readTVarIO updates `shouldReturn` [("hello there", "hello"), ("hello, alice", "hello there")]
      J.Object evt : _ <- readTVarIO encoded
      KM.member "chatItemUpdate" evt `shouldBe` True

testDirectUpdateAsNewIgnored :: HasCallStack => TestParams -> IO ()
testDirectUpdateAsNewIgnored =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    bob #> "@alice status"
    alice <# "bob> status"
    statusId <- lastItemId bob
    alice #> "@bob hi"
    bob <# "alice> hi"
    bob ##> ("/_update item @2 " <> statusId <> " as_new=on text status 2")
    bob <# "@alice [edited] status 2"
    alice <# "bob> [edited] status 2"
    alice #$> ("/_get chat @2 count=2", chat, [(0, "status 2"), (1, "hi")])
    bob #$> ("/_get chat @2 count=2", chat, [(1, "status 2"), (0, "hi")])

testDirectEditReceiverLimit :: HasCallStack => TestParams -> IO ()
testDirectEditReceiverLimit =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    bob #> "@alice hello"
    alice <# "bob> hello"
    helloId <- lastItemId bob
    aliceHelloId <- lastItemId alice
    setItemAge alice aliceHelloId (79 * 3600)
    bob ##> ("/_update item @2 " <> helloId <> " text hello there")
    bob <# "@alice [edited] hello there"
    alice <## "error: x.msg.update: edit too late"
    getItemText alice aliceHelloId `shouldReturn` "hello"

testDirectMessageDelete :: HasCallStack => TestParams -> IO ()
testDirectMessageDelete =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob

      -- Test for exception not interrupting the delivery - uncomment lines in newContentMessage
      -- alice #> "@bob hello 111"
      -- bob <## "exception: user error (#####################)"
      -- -- bob <## "bad chat command: #####################"
      -- -- bob <# "alice> hello 111"

      -- alice, bob: msg id 1
      alice #> "@bob hello 🙂"
      bob <# "alice> hello 🙂"

      -- alice, bob: msg id 2
      bob `send` "> @alice (hello 🙂) hey alic"
      bob <# "@alice > hello 🙂"
      bob <## "      hey alic"
      alice <# "bob> > hello 🙂"
      alice <## "      hey alic"

      -- alice: deletes msg ids 1,2
      alice #$> ("/_delete item @2 " <> itemId 1 <> " internal", id, "message deleted")
      alice #$> ("/_delete item @2 " <> itemId 2 <> " internal", id, "message deleted")

      alice @@@ [("@bob", lastChatFeature)]
      alice #$> ("/_get chat @2 count=100", chat, chatFeatures)

      -- alice: msg id 3
      bob ##> ("/_update item @2 " <> itemId 2 <> " text hey alice")
      bob <# "@alice [edited] > hello 🙂"
      bob <## "      hey alice"
      alice <# "bob> hey alice"
      alice @@@ [("@bob", "hey alice")]
      alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "hey alice")])

      -- bob: marks deleted msg id 2
      bob #$> ("/_delete item @2 " <> itemId 2 <> " broadcast", id, "message marked deleted")
      bob @@@ [("@alice", "hey alice [marked deleted]")]
      alice <# "bob> [marked deleted] hey alice"
      alice @@@ [("@bob", "hey alice [marked deleted]")]
      alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "hey alice [marked deleted]")])

      -- alice: deletes msg id 3 that was broadcast deleted by bob
      alice #$> ("/_delete item @2 " <> itemId 3 <> " internal", id, "message deleted")
      alice @@@ [("@bob", lastChatFeature)]
      alice #$> ("/_get chat @2 count=100", chat, chatFeatures)

      -- alice: msg id 4, bob: msg id 3 (quoting message alice deleted locally)
      bob `send` "> @alice (hello 🙂) do you receive my messages?"
      bob <# "@alice > hello 🙂"
      bob <## "      do you receive my messages?"
      alice <# "bob> > hello 🙂"
      alice <## "      do you receive my messages?"
      alice @@@ [("@bob", "do you receive my messages?")]
      alice #$> ("/_get chat @2 count=100", chat', chatFeatures' <> [((0, "do you receive my messages?"), Just (1, "hello 🙂"))])
      alice #$> ("/_delete item @2 " <> itemId 4 <> " broadcast", id, "cannot delete this item")

      -- alice: msg id 5, bob: msg id 4
      bob #> "@alice how are you?"
      alice <# "bob> how are you?"

      -- alice: deletes msg id 5
      alice #$> ("/_delete item @2 " <> itemId 5 <> " internal", id, "message deleted")

      -- bob: marks deleted msg id 4 (that alice deleted locally)
      bob #$> ("/_delete item @2 " <> itemId 4 <> " broadcast", id, "message marked deleted")
      alice <## "bob> [deleted - original message not found]"

      alice @@@ [("@bob", "do you receive my messages?")]
      alice #$> ("/_get chat @2 count=100", chat', chatFeatures' <> [((0, "do you receive my messages?"), Just (1, "hello 🙂"))])
      bob @@@ [("@alice", "how are you? [marked deleted]")]
      bob #$> ("/_get chat @2 count=100", chat', chatFeatures' <> [((0, "hello 🙂"), Nothing), ((1, "hey alice [marked deleted]"), Just (0, "hello 🙂")), ((1, "do you receive my messages?"), Just (0, "hello 🙂")), ((1, "how are you? [marked deleted]"), Nothing)])

      -- bob: deletes msg ids 2,4 (that he has marked deleted)
      bob #$> ("/_delete item @2 " <> itemId 2 <> " internal", id, "message deleted")
      bob #$> ("/_delete item @2 " <> itemId 4 <> " internal", id, "message deleted")
      bob #$> ("/_get chat @2 count=100", chat', chatFeatures' <> [((0, "hello 🙂"), Nothing), ((1, "do you receive my messages?"), Just (0, "hello 🙂"))])

testDirectMessageDeleteMultiple :: HasCallStack => TestParams -> IO ()
testDirectMessageDeleteMultiple =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob

      alice #> "@bob hello"
      bob <# "alice> hello"
      msgId1 <- lastItemId alice

      alice #> "@bob hey"
      bob <# "alice> hey"
      msgId2 <- lastItemId alice

      alice ##> ("/_delete item @2 " <> msgId1 <> "," <> msgId2 <> " broadcast")
      alice <## "2 messages deleted"
      bob <# "alice> [marked deleted] hello"
      bob <# "alice> [marked deleted] hey"

      alice #$> ("/_get chat @2 count=2", chat, [(1, "hello [marked deleted]"), (1, "hey [marked deleted]")])
      bob #$> ("/_get chat @2 count=2", chat, [(0, "hello [marked deleted]"), (0, "hey [marked deleted]")])

testDirectMessageDeleteMultipleManyBatches :: HasCallStack => TestParams -> IO ()
testDirectMessageDeleteMultipleManyBatches =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob

      msgIdZero <- lastItemId alice

      let cm i = "{\"msgContent\": {\"type\": \"text\", \"text\": \"message " <> show i <> "\"}}"
          cms = intercalate ", " (map cm [1 .. 300 :: Int])

      alice `send` ("/_send @2 json [" <> cms <> "]")
      _ <- getTermLine alice

      alice <## "300 messages sent"
      msgIdLast <- lastItemId alice

      forM_ [(1 :: Int) .. 300] $ \i -> do
        bob <# ("alice> message " <> show i)

      let mIdFirst = (read msgIdZero :: Int) + 1
          mIdLast = read msgIdLast :: Int
          deleteIds = intercalate "," (map show [mIdFirst .. mIdLast])
      alice `send` ("/_delete item @2 " <> deleteIds <> " broadcast")
      _ <- getTermLine alice
      alice <## "300 messages deleted"
      forM_ [(1 :: Int) .. 300] $ \i -> do
        bob <# ("alice> [marked deleted] message " <> show i)

testDirectLiveMessage :: HasCallStack => TestParams -> IO ()
testDirectLiveMessage =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    -- non-empty live message is sent instantly
    alice `send` "/live @bob hello"
    bob <# "alice> [LIVE started] use /show [on/off/8] hello"
    alice ##> ("/_update item @2 " <> itemId 1 <> " text hello there")
    alice <# "@bob [LIVE] hello there"
    bob <# "alice> [LIVE ended] hello there"
    -- empty live message is also sent instantly
    alice `send` "/live @bob"
    bob <# "alice> [LIVE started] use /show [on/off/9]"
    alice ##> ("/_update item @2 " <> itemId 2 <> " text hello 2")
    alice <# "@bob [LIVE] hello 2"
    bob <# "alice> [LIVE ended] hello 2"
    -- live message has edit history
    alice ##> ("/_get item info @2 " <> itemId 2)
    alice <##. "sent at: "
    alice <## "message history:"
    alice .<## ": hello 2"
    alice .<## ":"
    bob ##> ("/_get item info @2 " <> itemId 2)
    bob <##. "sent at: "
    bob <##. "received at: "
    bob <## "message history:"
    bob .<## ": hello 2"
    bob .<## ":"

testDirectTimedMessage :: HasCallStack => TestParams -> IO ()
testDirectTimedMessage =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob

      alice ##> "/_send @2 ttl=1 text hello!"
      alice <# "@bob hello!"
      bob <# "alice> hello!"
      alice <## "timed message deleted: hello!"
      bob <## "timed message deleted: hello!"

      alice ##> "/_send @2 live=off ttl=1 text hey"
      alice <# "@bob hey"
      bob <# "alice> hey"
      alice <## "timed message deleted: hey"
      bob <## "timed message deleted: hey"

      alice ##> "/_send @2 ttl=default text hello"
      alice <# "@bob hello"
      bob <# "alice> hello"

      alice ##> "/_send @2 live=off text hi"
      alice <# "@bob hi"
      bob <# "alice> hi"

testDirectSilentMessage :: HasCallStack => TestParams -> IO ()
testDirectSilentMessage ps = do
  (rcvItems, cfg) <- rcvItemPrioritiesCfg
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatCfg ps cfg "bob" bobProfile $ \bob -> do
      connectUsers alice bob
      let sendWithPriority t p sent stored = do
            alice ##> ("/_send @2 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"" <> t <> "\"}, \"priority\": " <> show (p :: Int) <> "}]")
            alice <# ("@bob " <> t)
            bob <# ("alice> " <> t)
            lastSndMsgPriority alice `shouldReturn` sent
            forM_ [alice, bob] $ \cc -> itemPriority cc "/_get chat @2 count=1" `shouldReturn` stored

      sendWithPriority "hi" (-1) (Just (-1)) MPSilent
      alice ##> "! @bob hi there"
      alice <# "@bob [edited] hi there"
      bob <# "alice> [edited] hi there"
      lastSndEventPriority alice "x.msg.update" `shouldReturn` Nothing
      forM_ [alice, bob] $ \cc -> itemPriority cc "/_get chat @2 count=1" `shouldReturn` MPNormal

      sendWithPriority "hello again" 1 Nothing MPNormal
      helloId <- lastItemId alice
      alice ##> ("/_update item @2 " <> helloId <> " json {\"msgContent\": {\"type\": \"text\", \"text\": \"hello again\"}, \"mentions\": {}, \"priority\": 1}")
      alice <## "message didn't change"
      alice ##> ("/_update item @2 " <> helloId <> " json {\"msgContent\": {\"type\": \"text\", \"text\": \"hello again!\"}, \"mentions\": {}, \"priority\": 1}")
      alice <# "@bob [edited] hello again!"
      bob <# "alice> [edited] hello again!"
      lastSndEventPriority alice "x.msg.update" `shouldReturn` Nothing
      forM_ [alice, bob] $ \cc -> itemPriority cc "/_get chat @2 count=1" `shouldReturn` MPNormal
      alice #> "@bob bye"
      bob <# "alice> bye"
      readTVarIO rcvItems `shouldReturn` [("hi", MPSilent, Just "F"), ("hello again", MPNormal, Just "T"), ("bye", MPNormal, Just "T")]

testDirectSilentMessageTerminal :: HasCallStack => TestParams -> IO ()
testDirectSilentMessageTerminal =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
      connectUsers alice bob
      connectUsers cath bob
      cath #> "@bob hi"
      bob <# "cath> hi"
      activeChat bob `shouldEventuallyReturn` "@cath "

      alice ##> "/_send @2 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"hello\"}, \"priority\": -1}]"
      alice <# "@bob hello"
      bob <# "alice> hello"
      helloId <- lastItemId alice
      alice ##> ("/_update item @2 " <> helloId <> " json {\"msgContent\": {\"type\": \"text\", \"text\": \"hello there\"}, \"mentions\": {}, \"priority\": -1}")
      alice <# "@bob [edited] hello there"
      bob <# "alice> [edited] hello there"
      alice ##> "/_send @2 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"hey\"}, \"priority\": -1}]"
      alice <# "@bob hey"
      bob <# "alice> hey"
      activeChat bob `shouldReturn` "@cath "

      alice #> "@bob hi"
      bob <# "alice> hi"
      activeChat bob `shouldEventuallyReturn` "@alice "
  where
    activeChat TestCC {chatTerminal = ChatTerminal {activeTo}} = readTVarIO activeTo

testRepeatAuthErrorsDisableContact :: HasCallStack => TestParams -> IO ()
testRepeatAuthErrorsDisableContact =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    alice <##> bob
    threadDelay 500000
    bob ##> "/_delete @2 notify=off"
    bob <## "alice: contact is deleted"
    (withCCAgentTransaction bob $ \db -> DB.query_ db "SELECT count(1) FROM connections" :: IO [[Int]]) `shouldEventuallyReturn` [[0]]
    forM_ [1 .. authErrDisableCount - 1] $ \_ -> sendAuth alice []
    sendAuth alice ["[bob] connection is disabled, to enable: /enable bob, to delete: /d bob"]
    alice ##> "@bob hey"
    alice <## "bob: disabled, to enable: /enable bob, to delete: /d bob"
    alice ##> "/enable bob"
    alice <## "ok"
    sendAuth alice []
  where
    sendAuth alice disabled = do
      alice `send` "@bob hey"
      alice <### (WithTime "@bob hey" : "[bob, contactId: 2, connId: 1] error: connection authorization failed - this could happen if connection was deleted, secured with different credentials, or due to a bug - please re-create the connection" : disabled)

testMultilineMessage :: HasCallStack => TestParams -> IO ()
testMultilineMessage = testChat3 aliceProfile bobProfile cathProfile $ \alice bob cath -> do
  connectUsers alice bob
  connectUsers alice cath
  alice `send` "@bob \"hello\\nthere\"" -- @bob "hello\nthere"
  alice <# "@bob hello"
  alice <## "there"
  bob <# "alice> hello"
  bob <## "there"
  alice `send` "/feed \"hello\\nthere\"" -- /feed "hello\nthere"
  alice <##. "/feed (2)"
  alice <## "there"
  bob <# "alice> hello"
  bob <## "there"
  cath <# "alice> hello"
  cath <## "there"

testLargeMessage :: HasCallStack => TestParams -> IO ()
testLargeMessage =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob

      img <- genProfileImg
      let profileImage = "data:image/png;base64," <> B.unpack img
      alice `send` ("/_profile 1 {\"displayName\": \"alice2\", \"fullName\": \"\", \"image\": \"" <> profileImage <> "\"}")
      _trimmedCmd1 <- getTermLine alice
      alice <## "user profile is changed to alice2 (your 1 contacts are notified)"
      bob <## "contact alice changed to alice2"
      bob <## "use @alice2 <message> to send messages"

testChainAddressesMessage :: HasCallStack => TestParams -> IO ()
testChainAddressesMessage ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps testOpts {markRead = False} "bob" bobProfile $ \bob -> do
      connectUsers alice bob
      alice #> ("@bob " <> addressMsg)
      bob <# ("alice> " <> addressMsg)
      apiFixture "chain-addresses/links" bob [] FixtureRequests {frMarkdown = addressTexts, frUris = [], frCommands = ["/_get chat @2 count=1"]}
      withCCTransaction alice (\db -> DB.query db "SELECT item_status FROM chat_items WHERE item_text = ?" (Only addressMsg)) `shouldEventuallyReturn` [Only ("snd_rcvd ok complete" :: String)]
      apiFixture "chain-addresses/sent" alice [] FixtureRequests {frMarkdown = [], frUris = [], frCommands = ["/_get chat @2 count=1"]}
      createCCNoteFolder alice
      alice >* ("donate " <> btcAddr)
      apiFixture "chain-addresses/note" alice [] FixtureRequests {frMarkdown = [], frUris = [], frCommands = ["/_get chat *1 count=1"]}
  where
    addressMsg = "donate " <> btcAddr <> ", [Donate](monero:" <> xmrAddr <> ") or " <> lnInvoice
    addressTexts =
      [ btcAddr,
        "bitcoin:" <> btcAddr <> "?amount=0.001&label=SimpleX&message=Thank%20you",
        "[Donate](monero:" <> xmrAddr <> ")",
        "[Dinner](ethereum:0xc2132D05D31c914a87C6611C10748AEb04B58e8F@137/transfer?address=" <> ethAddr <> "&uint256=10000000)",
        "[Donate](ethereum:" <> ethAddr <> "@99999)",
        lnInvoice,
        "lightning:lno1pgx9getnwss8vetrw3hhyuckyypwa3eyt44h6txtxquqh7lz5djge4afgfjn7k4rgrkuag0jsd5xvxg",
        "lightning:LNURL1DP68GURN8GHJ7UM9WFMXJCM99E3K7MF0V9CXJ0M385EKVCENXC6R2C35XVUKXEFCV5MKVV34X5EKZD3EV56NYD3HXQURZEPEXEJXXEPNXSCRVWFNV9NXZCN9XQ6XYEFHVGCXXCMYXYMNSERXFQ5FNS",
        "ethereum:0xd7047fe3eecb2f2ff78d839dd927be27bc12c86a",
        "ethereum:0xdAC17F958D2ee523a2206206994597C13D831ec7@1/transfer?address=0xD7047Fe3Eecb2f2FF78d839dD927Be27Bc12c86a&uint256=5000000",
        "ethereum:0xc2132D05D31c914a87C6611C10748AEb04B58e8F@137/transfer?address=" <> ethAddr <> "&uint256=10000000",
        "ethereum:0x1111111111111111111111111111111111111111@137/transfer?address=" <> ethAddr <> "&uint256=10000000",
        "ethereum:0xdAC17F958D2ee523a2206206994597C13D831ec7@99999/transfer?address=" <> ethAddr <> "&uint256=10000000",
        "ethereum:" <> ethAddr <> "@100?value=1e16",
        "solana:7JCf5m3TiHmYKZVr6jCu1KeZVtb9Y1jRMQDU69p5ARnu?amount=0.5",
        "solana:7JCf5m3TiHmYKZVr6jCu1KeZVtb9Y1jRMQDU69p5ARnu?amount=10&spl-token=EPjFWdd5AufqSSqeM2qN1xzybapC8G4wEGGkZwyTDt1v",
        "flux:t1fwjQW5gpFhDqXNhxqDWyF9j9WeKvVS5Jg?amount=5&message=Thanks",
        "zel:t1fwjQW5gpFhDqXNhxqDWyF9j9WeKvVS5Jg?amount=5",
        "za19w5tpzrsd8x250l6h8qdxv70kg4an9ywljf4cqs5qk2hkw5ej5jw0zc0htg7qxws8vgm6xs3pj3",
        "Donations: " <> btcAddr <> ". Cheers",
        "Suggested donation: bitcoin:" <> btcAddr <> "?amount=0.001&label=SimpleX Thank you!",
        "For the coffee: " <> lnInvoice <> " thanks!",
        "If you want to support the project: [Donate](monero:" <> xmrAddr <> "). Cheers",
        "Or this exact amount: monero:" <> xmrAddr <> "?tx_amount=0.25&recipient_name=SimpleX",
        "On Ethereum: " <> ethAddr,
        "Cheaper on Arbitrum: ethereum:" <> ethAddr <> "@42161?value=1e16",
        "Other networks: t1fwjQW5gpFhDqXNhxqDWyF9j9WeKvVS5Jg, ltc1q2gy6f02nn6vvcxs0pnu29tpnpyz0qf66snwfdv, D99pV4n9TrPxBPCkQGx4w4SMSa6QjRBxPf, qq6c8vfvxqrk6rhdysgvkhqc24sggkfsx5nqvdlqcg, solana:7JCf5m3TiHmYKZVr6jCu1KeZVtb9Y1jRMQDU69p5ARnu",
        "[" <> btcAddr <> "](bitcoin:" <> btcAddr <> ")",
        "<bitcoin:" <> btcAddr <> "?amount=0.001&label=SimpleX>"
      ]
    btcAddr = "bc1q2gy6f02nn6vvcxs0pnu29tpnpyz0qf66505d4u"
    ethAddr = "0xD7047Fe3Eecb2f2FF78d839dD927Be27Bc12c86a"
    xmrAddr = "8A3ZWAXrrQddvnT1fPrtbK86ZAoM4nai3Gjg1LEow3JWcryJtovMnHYZnxTJpCLmAbfWbnPMeTzPmMBjAhyd4xoM89hYq1c"
    lnInvoice = "lnbc2500u1pvjluezsp5zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zygspp5qqqsyqcyq5rqwzqfqqqsyqcyq5rqwzqfqqqsyqcyq5rqwzqfqypqdq5xysxxatsyp3k7enxv4jsxqzpu9qrsgquk0rl77nj30yxdy8j9vdx85fkpmdla2087ne0xh8nhedh8w27kyke0lp53ut353s06fv3qfegext0eh0ymjpf39tuven09sam30g4vgpfna3rh"

testPhoneLink :: HasCallStack => TestParams -> IO ()
testPhoneLink ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    apiFixture "links/phone" alice [] FixtureRequests {frMarkdown = ["+44 7700 900123"], frUris = [], frCommands = []}

testSendMulti :: HasCallStack => TestParams -> IO ()
testSendMulti =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob

      alice ##> "/_send @2 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"test 1\"}}, {\"msgContent\": {\"type\": \"text\", \"text\": \"test 2\"}}]"
      alice <# "@bob test 1"
      alice <# "@bob test 2"
      bob <# "alice> test 1"
      bob <# "alice> test 2"

testSendMultiTimed :: HasCallStack => TestParams -> IO ()
testSendMultiTimed =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob

      alice ##> "/_send @2 ttl=1 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"test 1\"}}, {\"msgContent\": {\"type\": \"text\", \"text\": \"test 2\"}}]"
      alice <# "@bob test 1"
      alice <# "@bob test 2"
      bob <# "alice> test 1"
      bob <# "alice> test 2"

      alice
        <### [ "timed message deleted: test 1",
               "timed message deleted: test 2"
             ]
      bob
        <### [ "timed message deleted: test 1",
               "timed message deleted: test 2"
             ]

testSendMultiWithQuote :: HasCallStack => TestParams -> IO ()
testSendMultiWithQuote =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob

      alice #> "@bob hello"
      bob <# "alice> hello"
      msgId1 <- lastItemId alice

      threadDelay 1000000

      bob #> "@alice hi"
      alice <# "bob> hi"
      msgId2 <- lastItemId alice

      let cm1 = "{\"msgContent\": {\"type\": \"text\", \"text\": \"message 1\"}}"
          cm2 = "{\"quotedItemId\": " <> msgId1 <> ", \"msgContent\": {\"type\": \"text\", \"text\": \"message 2\"}}"
          cm3 = "{\"quotedItemId\": " <> msgId2 <> ", \"msgContent\": {\"type\": \"text\", \"text\": \"message 3\"}}"

      alice ##> ("/_send @2 json [" <> cm1 <> ", " <> cm2 <> ", " <> cm3 <> "]")
      alice <## "bad chat command: invalid multi send: live and more than one quote not supported"

      alice ##> ("/_send @2 json [" <> cm1 <> ", " <> cm2 <> "]")

      alice <# "@bob message 1"
      alice <# "@bob >> hello"
      alice <## "      message 2"

      bob <# "alice> message 1"
      bob <# "alice> >> hello"
      bob <## "      message 2"

      alice ##> ("/_send @2 json [" <> cm3 <> ", " <> cm1 <> "]")

      alice <# "@bob > hi"
      alice <## "      message 3"
      alice <# "@bob message 1"

      bob <# "alice> > hi"
      bob <## "      message 3"
      bob <# "alice> message 1"

testSendMultiManyBatches :: HasCallStack => TestParams -> IO ()
testSendMultiManyBatches =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob

      threadDelay 1000000

      msgIdAlice <- lastItemId alice
      msgIdBob <- lastItemId bob

      let cm i = "{\"msgContent\": {\"type\": \"text\", \"text\": \"message " <> show i <> "\"}}"
          cms = intercalate ", " (map cm [1 .. 300 :: Int])

      alice `send` ("/_send @2 json [" <> cms <> "]")
      _ <- getTermLine alice

      alice <## "300 messages sent"

      forM_ [(1 :: Int) .. 300] $ \i ->
        bob <# ("alice> message " <> show i)

      aliceItemsCount <- withCCTransaction alice $ \db ->
        DB.query db "SELECT count(1) FROM chat_items WHERE chat_item_id > ?" (Only msgIdAlice) :: IO [[Int]]
      aliceItemsCount `shouldBe` [[300]]

      bobItemsCount <- withCCTransaction bob $ \db ->
        DB.query db "SELECT count(1) FROM chat_items WHERE chat_item_id > ?" (Only msgIdBob) :: IO [[Int]]
      bobItemsCount `shouldBe` [[300]]

      threadDelay 1000000

testGetSetSMPServers :: HasCallStack => TestParams -> IO ()
testGetSetSMPServers =
  testChat aliceProfile $
    \alice -> do
      alice ##> "/_servers 1"
      alice <## "Your servers"
      alice <## "  SMP servers"
      alice <## ("    " <> smpServerStr alice)
      alice <## "  XFTP servers"
      alice <## ("    " <> xftpServerStr alice)
      alice #$> ("/smp smp://1234-w==@smp1.example.im", id, "ok")
      alice ##> "/smp"
      alice <## "Your servers"
      alice <## "  SMP servers"
      alice <## "    smp://1234-w==@smp1.example.im"
      alice #$> ("/smp smp://1234-w==:password@smp1.example.im", id, "ok")
      -- alice #$> ("/smp", id, "smp://1234-w==:password@smp1.example.im")
      alice ##> "/smp"
      alice <## "Your servers"
      alice <## "  SMP servers"
      alice <## "    smp://1234-w==:password@smp1.example.im"
      alice #$> ("/smp smp://2345-w==@smp2.example.im smp://3456-w==@smp3.example.im:5224", id, "ok")
      alice ##> "/smp"
      alice <## "Your servers"
      alice <## "  SMP servers"
      alice <## "    smp://2345-w==@smp2.example.im"
      alice <## "    smp://3456-w==@smp3.example.im:5224"
      alice #$> ("/smp smp://2345-w==@smp2.example.im,smp4.example.im", id, "ok")
      alice ##> "/smp smp://2345-w==@smp2.example.im,smp4.example.im,smp5.example.im"
      alice <##. "bad chat command: user servers validation error(s): [USETooManyHosts"
      alice ##> "/smp"
      alice <## "Your servers"
      alice <## "  SMP servers"
      alice <## "    smp://2345-w==@smp2.example.im,smp4.example.im"

testTestSMPServerConnection :: HasCallStack => TestParams -> IO ()
testTestSMPServerConnection =
  testChat aliceProfile $
    \alice -> do
      alice ##> ("/smp test smp://" <> testServerKeyHash <> "@localhost:" <> smpTestPort alice)
      alice <## "SMP server test passed"
      -- to test with password:
      -- alice <## "SMP server test failed at CreateQueue, error: SMP AUTH"
      -- alice <## "Server requires authorization to create queues, check password"
      alice ##> ("/smp test " <> smpServerStr alice)
      alice <## "SMP server test passed"
      alice ##> ("/smp test smp://LcJU@localhost:" <> smpTestPort alice)
      alice <## ("SMP server test failed at Connect, error: BROKER {brokerAddress = \"smp://LcJU@localhost:" <> smpTestPort alice <> "\", brokerErr = NETWORK {networkError = NEUnknownCAError}}")
      alice <## "Certificate fingerprint in SMP server address does not match server certificate"

testGetSetXFTPServers :: HasCallStack => TestParams -> IO ()
testGetSetXFTPServers =
  testChat aliceProfile $
    \alice -> withXFTPServer alice $ do
      alice ##> "/_servers 1"
      alice <## "Your servers"
      alice <## "  SMP servers"
      alice <## ("    " <> smpServerStr alice)
      alice <## "  XFTP servers"
      alice <## ("    " <> xftpServerStr alice)
      alice #$> ("/xftp xftp://1234-w==@xftp1.example.im", id, "ok")
      alice ##> "/xftp"
      alice <## "Your servers"
      alice <## "  XFTP servers"
      alice <## "    xftp://1234-w==@xftp1.example.im"
      alice #$> ("/xftp xftp://1234-w==:password@xftp1.example.im", id, "ok")
      alice ##> "/xftp"
      alice <## "Your servers"
      alice <## "  XFTP servers"
      alice <## "    xftp://1234-w==:password@xftp1.example.im"
      alice #$> ("/xftp xftp://2345-w==@xftp2.example.im xftp://3456-w==@xftp3.example.im:5224", id, "ok")
      alice ##> "/xftp"
      alice <## "Your servers"
      alice <## "  XFTP servers"
      alice <## "    xftp://2345-w==@xftp2.example.im"
      alice <## "    xftp://3456-w==@xftp3.example.im:5224"

testTestXFTPServer :: HasCallStack => TestParams -> IO ()
testTestXFTPServer =
  testChat aliceProfile $
    \alice -> withXFTPServer alice $ do
      alice ##> ("/xftp test xftp://" <> testServerKeyHash <> "@localhost:" <> xftpTestPort alice)
      alice <## "XFTP server test passed"
      -- to test with password:
      -- alice <## "XFTP server test failed at CreateFile, error: XFTP AUTH"
      -- alice <## "Server requires authorization to upload files, check password"
      alice ##> ("/xftp test " <> xftpServerStr alice)
      alice <## "XFTP server test passed"
      alice ##> ("/xftp test xftp://LcJU@localhost:" <> xftpTestPort alice)
      alice <## ("XFTP server test failed at Connect, error: BROKER {brokerAddress = \"xftp://LcJU@localhost:" <> xftpTestPort alice <> "\", brokerErr = NETWORK {networkError = NEUnknownCAError}}")
      alice <## "Certificate fingerprint in XFTP server address does not match server certificate"

testOperators  :: HasCallStack => TestParams -> IO ()
testOperators =
  testChatCfgOpts testCfg opts' aliceProfile $
    \alice -> do
      -- initial load
      alice ##> "/_conditions"
      alice <##. "Current conditions: 2."
      alice ##> "/_operators"
      alice <##. "1 (simplex). SimpleX Chat (SimpleX Chat Ltd), domains: simplex.im, servers: enabled, conditions: required"
      alice <## "2 (flux). Flux (InFlux Technologies Limited), domains: simplexonflux.com, servers: SMP enabled proxy, XFTP enabled, conditions: required"
      alice <##. "The new conditions will be accepted for SimpleX Chat Ltd, InFlux Technologies Limited at "
      -- set conditions notified
      alice ##> "/_conditions_notified 2"
      alice <## "ok"
      alice ##> "/_operators"
      alice <##. "1 (simplex). SimpleX Chat (SimpleX Chat Ltd), domains: simplex.im, servers: enabled, conditions: required"
      alice <## "2 (flux). Flux (InFlux Technologies Limited), domains: simplexonflux.com, servers: SMP enabled proxy, XFTP enabled, conditions: required"
      alice ##> "/_conditions"
      alice <##. "Current conditions: 2 (notified)."
      -- accept conditions
      alice ##> "/_accept_conditions 2 1,2"
      alice <##. "1 (simplex). SimpleX Chat (SimpleX Chat Ltd), domains: simplex.im, servers: enabled, conditions: accepted ("
      alice <##. "2 (flux). Flux (InFlux Technologies Limited), domains: simplexonflux.com, servers: SMP enabled proxy, XFTP enabled, conditions: accepted ("
      -- update operators
      alice ##> "/operators 2:on:smp=proxy:xftp=off"
      alice <##. "1 (simplex). SimpleX Chat (SimpleX Chat Ltd), domains: simplex.im, servers: enabled, conditions: accepted ("
      alice <##. "2 (flux). Flux (InFlux Technologies Limited), domains: simplexonflux.com, servers: SMP enabled proxy, XFTP disabled (servers known), conditions: accepted ("
  where
    opts' = testOpts {coreOptions = testCoreOpts {smpServers = [], xftpServers = []}}

testAsyncInitiatingOffline :: HasCallStack => Bool -> TestParams -> IO ()
testAsyncInitiatingOffline withShortLink ps = do
  inv <- withNewTestChat ps "alice" aliceProfile $ \alice -> do
    threadDelay 250000
    alice ##> "/c"
    (if withShortLink then getInvitation else getInvitationNoShortLink) alice
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    threadDelay 250000
    bob ##> ("/c " <> inv)
    bob <## "confirmation sent!"
    withTestChat ps "alice" $ \alice -> do
      alice <## "subscribed 1 connections on server localhost"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob): contact is connected")

testAsyncAcceptingOffline :: HasCallStack => Bool -> TestParams -> IO ()
testAsyncAcceptingOffline withShortLink ps = do
  inv <- withNewTestChat ps "alice" aliceProfile $ \alice -> do
    alice ##> "/c"
    (if withShortLink then getInvitation else getInvitationNoShortLink) alice
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    threadDelay 250000
    bob ##> ("/c " <> inv)
    bob <## "confirmation sent!"
  withTestChat ps "alice" $ \alice -> do
    withTestChat ps "bob" $ \bob -> do
      concurrently_
        (bob <### ["subscribed 1 connections on server localhost", "alice (Alice): contact is connected"])
        (alice <### ["subscribed 1 connections on server localhost", "bob (Bob): contact is connected"])

testFullAsyncFast :: HasCallStack => TestParams -> IO ()
testFullAsyncFast ps = do
  inv <- withNewTestChat ps "alice" aliceProfile $ \alice -> do
    threadDelay 250000
    alice ##> "/c"
    getInvitation alice
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    threadDelay 250000
    bob ##> ("/c " <> inv)
    bob <## "confirmation sent!"
    threadDelay 250000
  withTestChat ps "alice" $ \alice -> do
    alice <### ["subscribed 1 connections on server localhost", "bob (Bob): contact is connected"]
  withTestChat ps "bob" $ \bob -> do
    bob <### ["subscribed 1 connections on server localhost", "alice (Alice): contact is connected"]

testCallType :: CallType
testCallType = CallType {media = CMVideo, capabilities = CallCapabilities {encryption = True}}

testWebRTCSession :: WebRTCSession
testWebRTCSession =
  WebRTCSession
    { rtcSession = "{}",
      rtcIceCandidates = "[]"
    }

testWebRTCCallOffer :: WebRTCCallOffer
testWebRTCCallOffer =
  WebRTCCallOffer
    { callType = testCallType,
      rtcSession = testWebRTCSession
    }

serialize :: ToJSON a => a -> String
serialize = B.unpack . LB.toStrict . J.encode

repeatM_ :: Int -> IO a -> IO ()
repeatM_ n a = forM_ [1 .. n] $ const a

testNegotiateCall :: HasCallStack => TestParams -> IO ()
testNegotiateCall =
  withTestOutput $ testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    -- just for testing db query
    alice ##> "/_call get"
    -- alice invite bob to call
    alice ##> ("/_call invite @2 " <> serialize testCallType)
    alice <## "ok"
    alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(1, "outgoing call: calling...")])
    bob <## "alice wants to connect with you via WebRTC video call (e2e encrypted)"
    repeatM_ 3 $ getTermLine bob
    bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "incoming call: calling...")])
    -- bob accepts call by sending WebRTC offer
    bob ##> ("/_call offer @2 " <> serialize testWebRTCCallOffer)
    bob <## "ok"
    bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "incoming call: accepted")])
    alice <## "bob accepted your WebRTC video call (e2e encrypted)"
    repeatM_ 3 $ getTermLine alice
    threadDelay 100000
    (alice ##> "/_get chat @2 count=100" >> chat <$> getTermLine alice) `shouldEventuallyReturn` (chatFeatures <> [(1, "outgoing call: accepted")])
    -- alice confirms call by sending WebRTC answer
    alice ##> ("/_call answer @2 " <> serialize testWebRTCSession)
    alice <## "ok"
    threadDelay 100000
    alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(1, "outgoing call: connecting...")])
    bob <## "alice continued the WebRTC call"
    repeatM_ 3 $ getTermLine bob
    threadDelay 100000
    (bob ##> "/_get chat @2 count=100" >> chat <$> getTermLine bob) `shouldEventuallyReturn` (chatFeatures <> [(0, "incoming call: connecting...")])
    -- participants can update calls as connected
    alice ##> "/_call status @2 connected"
    alice <## "ok"
    threadDelay 100000
    alice #$> ("/_get chat @2 count=100", callChat, chatFeatures <> [(1, "outgoing call: in progress")])
    bob ##> "/_call status @2 connected"
    bob <## "ok"
    threadDelay 100000
    bob #$> ("/_get chat @2 count=100", callChat, chatFeatures <> [(0, "incoming call: in progress")])
    -- either party can restart ICE of a connected call
    bob ##> "/_call extra @2 {\"rtcSession\":\"{}\",\"rtcIceCandidates\":\"[]\"}"
    bob <## "ok"
    alice <## "call extra info from bob"
    alice ##> "/_call extra @2 {\"rtcSession\":\"{}\",\"rtcIceCandidates\":\"[]\"}"
    alice <## "ok"
    bob <## "call extra info from alice"
    -- either party can end the call
    bob ##> "/_call end @2"
    bob <## "ok"
    threadDelay 100000
    bob #$> ("/_get chat @2 count=100", callChat, chatFeatures <> [(0, "incoming call: ended")])
    alice <## "call with bob ended"
    (alice ##> "/_get chat @2 count=100" >> callChat <$> getTermLine alice) `shouldEventuallyReturn` (chatFeatures <> [(1, "outgoing call: ended")])
  where
    callChat = map (fmap noDuration) . chat
    noDuration s = case words s of
      ws@(_ : _) | "(0" `isPrefixOf` last ws -> unwords $ init ws
      _ -> s

testCfgCallV1 :: ChatConfig
testCfgCallV1 = testCfg {callVRange = callInitialVRange}

currentCall :: TestCC -> ContactId -> IO Call
currentCall cc ctId = M.lookup ctId <$> readTVarIO (currentCalls $ chatController cc) >>= maybe (fail "no current call") pure

callRowCount :: TestCC -> IO Int
callRowCount cc = do
  [Only n] <- withCCTransaction cc $ \db -> DB.query_ db "SELECT count(1) FROM calls"
  pure n

inviteToCall :: HasCallStack => TestCC -> TestCC -> IO ()
inviteToCall alice bob = do
  alice ##> ("/_call invite @2 " <> serialize testCallType)
  alice <## "ok"
  bob <## "alice wants to connect with you via WebRTC video call (e2e encrypted)"
  repeatM_ 3 $ getTermLine bob

testNegotiateCallV1 :: TestParams -> IO ()
testNegotiateCallV1 =
  runTestCfg2 testCfg testCfgCallV1 $ \alice bob -> do
    connectUsers alice bob
    inviteToCall alice bob
    Call {callState = CallInvitationSent {localDhPrivKey = Just alicePrivKey}} <- currentCall alice 2
    Call {callState = CallInvitationReceived {localDhPubKey = Just bobPubKey, sharedKey = Just bobKey, callVersion}} <- currentCall bob 2
    callVersion `shouldBe` Just initialCallVersion
    bobKey `shouldBe` C.Key (C.dhBytes' $ C.dh' bobPubKey alicePrivKey)
    bob ##> ("/_call offer @2 " <> serialize testWebRTCCallOffer)
    bob <## "ok"
    alice <## "bob accepted your WebRTC video call (e2e encrypted)"
    repeatM_ 3 $ getTermLine alice
    (show . callStateTag . callState <$> currentCall alice 2) `shouldEventuallyReturn` "CSTCallOfferReceived"
    Call {callState = CallOfferReceived {sharedKey = aliceKey}} <- currentCall alice 2
    aliceKey `shouldBe` Just bobKey
    alice ##> ("/_call answer @2 " <> serialize testWebRTCSession)
    alice <## "ok"
    bob <## "alice continued the WebRTC call"
    repeatM_ 3 $ getTermLine bob
    bob ##> "/_call end @2"
    bob <## "ok"
    alice <## "call with bob ended"

testExpireCallInvitation :: HasCallStack => TestParams -> IO ()
testExpireCallInvitation ps =
  withNewTestChat ps "alice" aliceProfile $ \alice -> do
    withNewTestChat ps "bob" bobProfile $ \bob -> do
      connectUsers alice bob
      inviteToCall alice bob
      callRowCount bob `shouldReturn` 1
    withTestChat ps "bob" $ \bob -> do
      bob <## "subscribed 1 connections on server localhost"
      Call {callState = CallInvitationReceived {}} <- currentCall bob 2
      callRowCount bob `shouldReturn` 1
      bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "incoming call: calling...")])
    withTestChatCfg ps testCfg {callInvitationTTL = 0} "bob" $ \bob -> do
      bob <## "subscribed 1 connections on server localhost"
      M.member 2 <$> readTVarIO (currentCalls $ chatController bob) `shouldReturn` False
      callRowCount bob `shouldReturn` 0
      bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "incoming call: missed")])

testMissedCall :: HasCallStack => TestParams -> IO ()
testMissedCall ps = do
  events <- newTVarIO []
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatCfgOpts ps testCfg {chatHooks = defaultChatHooks {eventHook = Just $ \_ evt -> evt <$ recordItemEvent events evt}} testOpts {markRead = False} "bob" bobProfile $ \bob -> do
      connectUsers alice bob
      eventsFixture "updates/missed-call" events $ do
        inviteToCall alice bob
        alice ##> "/_call end @2"
        alice <## "ok"
        bob <## "call with alice ended"
        (length <$> readTVarIO events) `shouldEventuallyReturn` 2
      bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "incoming call: missed")])

testRedeliveredMessage :: HasCallStack => TestParams -> IO ()
testRedeliveredMessage =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers bob alice
    withCCAgentTransaction bob (`DB.execute_` "ALTER TABLE commands RENAME TO commands_")
    alice #> "@bob hello"
    bob <# "alice> hello"
    bob <##. "internal error: "
    withCCAgentTransaction bob (`DB.execute_` "ALTER TABLE commands_ RENAME TO commands")
    bob ##> "/_stop"
    bob <## "chat stopped"
    bob ##> "/_start"
    bob <### ["chat started", "subscribed 1 connections on server localhost"]
    alice #> "@bob hi"
    bob <# "alice> hi"
    bob #$> ("/_get chat @2 count=2", chat, [(0, "hello"), (0, "hi")])

testRedeliveredHandledMessage :: HasCallStack => TestParams -> IO ()
testRedeliveredHandledMessage ps = do
  (received, cfg) <- blockFirstEventCfg $ newItemText ("hello" ==)
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatCfg ps cfg "bob" bobProfile $ \bob -> do
      connectUsers alice bob
      alice #> "@bob hello"
      received
      bob ##> "/_stop"
      bob <## "chat stopped"
      bob ##> "/_start"
      bob <### ["chat started", "subscribed 1 connections on server localhost"]
      alice #> "@bob hi"
      bob <# "alice> hi"
      bob #$> ("/_get chat @2 count=2", chat, [(0, "hello"), (0, "hi")])

testRedeliveredAfterReconnect :: HasCallStack => TestParams -> IO ()
testRedeliveredAfterReconnect ps = do
  release <- newEmptyMVar
  (received, cfg) <- blockFirstEventUntilCfg (readMVar release) $ newItemText ("hello" ==)
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatCfg ps cfg "bob" bobProfile $ \bob -> do
      connectUsers alice bob
      alice #> "@bob hello"
      received
      bob ##> "/reconnect"
      bob <## "ok"
      withCCAgentTransaction bob (`DB.query_` "SELECT count(1) FROM rcv_messages WHERE receive_attempts > 0") `shouldEventuallyReturn` [Only (1 :: Int)]
      putMVar release ()
      bob <# "alice> hello"
      bob <### ["disconnected 1 connections on server localhost", "subscribed 1 connections on server localhost"]
      alice #> "@bob hi"
      bob <# "alice> hi"
      bob #$> ("/_get chat @2 count=2", chat, [(0, "hello"), (0, "hi")])

testRedeliveredBatch :: HasCallStack => TestParams -> IO ()
testRedeliveredBatch ps = do
  (received, cfg) <- blockFirstEventCfg $ newItemText ("hello" ==)
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatCfg ps cfg "bob" bobProfile $ \bob -> do
      connectUsers alice bob
      alice ##> "/_send @2 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"hello\"}}, {\"msgContent\": {\"type\": \"text\", \"text\": \"hey\"}}]"
      alice <# "@bob hello"
      alice <# "@bob hey"
      received
      bob ##> "/_stop"
      bob <## "chat stopped"
      bob ##> "/_start"
      bob <### ["chat started", "subscribed 1 connections on server localhost"]
      alice #> "@bob hi"
      bob <# "alice> hi"
      bob #$> ("/_get chat @2 count=3", chat, [(0, "hello"), (0, "hey"), (0, "hi")])

testRedeliveredReceiptIntegrity :: HasCallStack => TestParams -> IO ()
testRedeliveredReceiptIntegrity ps = do
  (received, cfg) <- blockFirstEventCfg $ newItemText ("skipped message" `T.isPrefixOf`)
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatCfg ps cfg "bob" bobProfile $ \bob -> do
      connectUsers bob alice
      withCCAgentTransaction bob (`DB.execute_` "UPDATE connections SET last_external_snd_msg_id = last_external_snd_msg_id - 1")
      bob #> "@alice hi"
      alice <# "bob> hi"
      received
      bob ##> "/_stop"
      bob <## "chat stopped"
      bob ##> "/_start"
      bob <### ["chat started", "subscribed 1 connections on server localhost"]
      alice #> "@bob hey"
      bob <# "alice> hey"
      withCCTransaction bob (\db -> DB.query_ db "SELECT count(1) FROM chat_items WHERE item_content LIKE '%rcvIntegrityError%'") `shouldReturn` [Only (1 :: Int)]

testRedeliveredHandledIntegrity :: HasCallStack => TestParams -> IO ()
testRedeliveredHandledIntegrity ps = do
  (received, cfg) <- blockFirstEventCfg $ newItemText ("hello" ==)
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatCfg ps cfg "bob" bobProfile $ \bob -> do
      connectUsers alice bob
      withCCAgentTransaction bob (`DB.execute_` "UPDATE connections SET last_external_snd_msg_id = last_external_snd_msg_id - 1")
      alice #> "@bob hello"
      bob <#. "alice> skipped message ID "
      received
      bob ##> "/_stop"
      bob <## "chat stopped"
      bob ##> "/_start"
      bob <### ["chat started", "subscribed 1 connections on server localhost"]
      alice #> "@bob hey"
      bob <# "alice> hey"
      withCCTransaction bob (\db -> DB.query_ db "SELECT count(1) FROM chat_items WHERE item_content LIKE '%rcvIntegrityError%'") `shouldReturn` [Only (1 :: Int)]

testStoreTxRollback :: HasCallStack => TestParams -> IO ()
testStoreTxRollback =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    r <- runInStoreTx bob True $ do
      withStore' (`DB.execute_` "UPDATE contact_profiles SET local_alias = 'changed' WHERE display_name = 'alice'")
      toView CEvtChatSuspended
      throwChatError $ CEInternalError "rollback"
    isLeft r `shouldBe` True
    aliceAlias bob `shouldReturn` [Only ("" :: T.Text)]
    bob <// 100000

testStoreTxSavepoint :: HasCallStack => TestParams -> IO ()
testStoreTxSavepoint =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    r <- runInStoreTx bob False $ do
      withStore' (`DB.execute_` "UPDATE contact_profiles SET local_alias = 'kept' WHERE display_name = 'alice'")
      withStore' (\db -> DB.execute_ db "UPDATE contact_profiles SET local_alias = 'undone' WHERE display_name = 'alice'" >> DB.execute_ db "UPDATE contact_profiles SET local_alias = NULL WHERE display_name = 'alice'")
        `catchAllErrors` \_ -> pure ()
      toView CEvtChatSuspended
    either (const False) isRight r `shouldBe` True
    aliceAlias bob `shouldReturn` [Only ("kept" :: T.Text)]
    bob <## "chat suspended"

testStoreTxNested :: HasCallStack => TestParams -> IO ()
testStoreTxNested ps =
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    r <- runInStoreTx bob False $ withStoreTx (const False) (throwChatError (CEInternalError "nested") :: CM ())
    either (const False) isLeft r `shouldBe` True

testRedeliveredUncommittedMessage :: HasCallStack => TestParams -> IO ()
testRedeliveredUncommittedMessage =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    withFailingCommits bob "handled_rcv_msgs" "TRUE" $ do
      alice #> "@bob hello"
      bob <##. "critical error: "
      bob <## "please restart the app"
    bob ##> "/_stop"
    bob <## "chat stopped"
    bob ##> "/_start"
    bob <### ["chat started", "subscribed 1 connections on server localhost", WithTime "alice> hello"]
    alice #> "@bob hi"
    bob <# "alice> hi"
    bob #$> ("/_get chat @2 count=2", chat, [(0, "hello"), (0, "hi")])

testRedeliveredUncommittedContactDeletion :: HasCallStack => TestParams -> IO ()
testRedeliveredUncommittedContactDeletion =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    alice <##> bob
    withFailingCommits bob "messages" "NEW.chat_msg_event = 'x.direct.del'" $ do
      alice ##> "/_delete @2 entity notify=on"
      alice <## "bob: contact is deleted"
      bob <##. "critical error: "
      bob <## "please restart the app"
    bob ##> "/_stop"
    bob <## "chat stopped"
    bob ##> "/_start"
    bob <### ["chat started", "subscribed 1 connections on server localhost", "alice (Alice) deleted contact with you"]
    bob @@@ [("@alice", "contact deleted")]

#if !defined(dbPostgres)
testStoreTxAborted :: HasCallStack => TestParams -> IO ()
testStoreTxAborted =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    withCCTransaction bob (`DB.execute_` "CREATE TRIGGER abort_tx BEFORE UPDATE OF local_alias ON contact_profiles WHEN NEW.local_alias = 'undone' BEGIN SELECT RAISE(ROLLBACK, 'abort'); END")
    r <- runInStoreTx bob False $ do
      withStore' (`DB.execute_` "UPDATE contact_profiles SET local_alias = 'undone' WHERE display_name = 'alice'") `catchAllErrors` \_ -> pure ()
      withStore' (`DB.execute_` "UPDATE contact_profiles SET local_alias = 'changed' WHERE display_name = 'alice'")
    isLeft r `shouldBe` True
    aliceAlias bob `shouldReturn` [Only ("" :: T.Text)]
#endif

#if defined(test_hooks)
testSuspendDuringHandling :: HasCallStack => TestParams -> IO ()
testSuspendDuringHandling ps = do
  (holdHandling, releaseHandling, cfg) <- holdStoreTxCfg $ \ChatController {smpAgent} -> void . runExceptT $ getConnectionsVerifyCodes smpAgent []
  helloEmitted <- newEmptyMVar
  releaseHello <- newEmptyMVar
  let holdHello _ ev = do
        case ev of
          Right (CEvtNewChatItems _ items) | any isHello items -> putMVar helloEmitted () >> readMVar releaseHello
          _ -> pure ()
        pure ev
      isHello (AChatItem _ _ _ ChatItem {meta = CIMeta {itemText}}) = itemText == "hello"
      cfg' = cfg {chatHooks = (chatHooks cfg) {eventHook = Just holdHello}}
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatCfg ps cfg' "bob" bobProfile $ \bob@TestCC {chatController = cc} -> do
      connectUsers bob alice
      holdHandling $ alice #> "@bob hello"
      suspension <- async $ sendChatCmdStr cc "/_app suspend 0"
      threadDelay 500000
      (isNothing <$> poll suspension) `shouldReturn` True
      releaseHandling
      timeout 20000000 (readMVar helloEmitted) `shouldReturn` Just ()
      threadDelay 500000
      (isNothing <$> poll suspension) `shouldReturn` True
      putMVar releaseHello ()
      (isRight <$> wait suspension) `shouldReturn` True
      bob <# "alice> hello"
      handling <- async $ runInStoreTx bob False (pure ())
      threadDelay 500000
      (isNothing <$> poll handling) `shouldReturn` True
      bob ##> "/_app activate"
      bob <## "ok"
      (either (const False) isRight <$> wait handling) `shouldReturn` True
      alice #> "@bob hi"
      bob <# "alice> hi"
      bob #$> ("/_get chat @2 count=2", chat, [(0, "hello"), (0, "hi")])

testActivateDuringSuspension :: HasCallStack => TestParams -> IO ()
testActivateDuringSuspension ps = do
  (holdHandling, releaseHandling, cfg) <- holdStoreTxCfg $ \_ -> pure ()
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatCfg ps cfg "bob" bobProfile $ \bob@TestCC {chatController = cc} -> do
      connectUsers bob alice
      holdHandling $ alice #> "@bob hello"
      bob ##> "/_app suspend 0"
      atomically $ readTVar (chatActivated cc) >>= check . not
      (isRight <$> sendChatCmdStr cc "/_app activate restore=off") `shouldReturn` True
      releaseHandling
      bob <### ["ok", WithTime "alice> hello"]
      alice #> "@bob hi"
      bob <# "alice> hi"

testReceiveFileDuringDescriptionHandling :: HasCallStack => TestParams -> IO ()
testReceiveFileDuringDescriptionHandling ps = do
  (holdHandling, releaseHandling, cfg) <- holdStoreTxCfg $ \_ -> pure ()
  withXFTPServer ps $
    withNewTestChat ps "alice" aliceProfile $ \alice ->
      withNewTestChatCfg ps cfg "bob" bobProfile $ \bob -> do
        connectUsers alice bob
        alice #> "/f @bob ./tests/fixtures/test.pdf"
        alice <## "use /fc 1 to cancel sending"
        bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
        bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
        holdHandling $ alice <## "completed uploading file 1 (test.pdf) for bob"
        bob ##> ("/fr 1 " <> tmpDir ps)
        bob <// 500000
        releaseHandling
        bob
          <### [ ConsoleString $ "saving file 1 from alice to " <> tmpFile ps "test.pdf",
                 "started receiving file 1 (test.pdf) from alice"
               ]
        bob <## "completed receiving file 1 (test.pdf) from alice"
        src <- B.readFile "./tests/fixtures/test.pdf"
        B.readFile (tmpFile ps "test.pdf") `shouldReturn` src

testChatLockDuringDescriptionHandling :: HasCallStack => TestParams -> IO ()
testChatLockDuringDescriptionHandling ps = do
  (holdHandling, releaseHandling, cfg) <- holdStoreTxCfg $ \_ -> pure ()
  withXFTPServer ps $
    withNewTestChat ps "alice" aliceProfile $ \alice ->
      withNewTestChatCfg ps cfg "bob" bobProfile $ \bob -> do
        connectUsers alice bob
        alice #> "/f @bob ./tests/fixtures/test.pdf"
        alice <## "use /fc 1 to cancel sending"
        bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
        bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
        holdHandling $ alice <## "completed uploading file 1 (test.pdf) for bob"
        bob ##> "/_ttl 1 @2 86400"
        threadDelay 500000
        releaseHandling
        bob <## "ok"
        bob ##> ("/fr 1 " <> tmpDir ps)
        bob
          <### [ ConsoleString $ "saving file 1 from alice to " <> tmpFile ps "test.pdf",
                 "started receiving file 1 (test.pdf) from alice"
               ]
        bob <## "completed receiving file 1 (test.pdf) from alice"
        src <- B.readFile "./tests/fixtures/test.pdf"
        B.readFile (tmpFile ps "test.pdf") `shouldReturn` src

#if !defined(dbPostgres)
testRetriedCommit :: HasCallStack => TestParams -> IO ()
testRetriedCommit ps = do
  (holdHandling, releaseHandling, cfg) <- holdStoreTxCfg $ \_ -> pure ()
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatCfg ps cfg "bob" bobProfile $ \bob -> do
      connectUsers bob alice
      holdHandling $ alice #> "@bob hello"
      SQL.withConnection (tmpPath ps </> ("bob" <> chatSuffix)) $ \db -> do
        SQL.execute_ db "BEGIN"
        void (SQL.query_ db "SELECT count(1) FROM users" :: IO [Only Int])
        releaseHandling
        threadDelay 1000000
        SQL.execute_ db "COMMIT"
      bob <# "alice> hello"
      alice #> "@bob hi"
      bob <# "alice> hi"
      bob #$> ("/_get chat @2 count=2", chat, [(0, "hello"), (0, "hi")])
#endif

holdStoreTxCfg :: (ChatController -> IO ()) -> IO (IO () -> IO (), IO (), ChatConfig)
holdStoreTxCfg afterRelease = do
  armed <- newTVarIO False
  entered <- newEmptyMVar
  release <- newEmptyMVar
  let hook cc = whenM (atomically $ swapTVar armed False) $ do
        putMVar entered ()
        readMVar release
        afterRelease cc
      hold :: IO () -> IO ()
      hold action = do
        atomically $ writeTVar armed True
        action
        timeout 20000000 (readMVar entered) `shouldReturn` Just ()
  pure (hold, putMVar release (), testCfg {chatHooks = defaultChatHooks {storeTxHook = Just hook}})
#endif

runInStoreTx :: TestCC -> Bool -> CM a -> IO (Either ChatError (Either ChatError a))
runInStoreTx TestCC {chatController = cc} rollback action =
  runReaderT (runExceptT $ withStoreTx (const rollback) action) cc

aliceAlias :: TestCC -> IO [Only T.Text]
aliceAlias cc = withCCTransaction cc (\db -> DB.query_ db "SELECT local_alias FROM contact_profiles WHERE display_name = 'alice'")

testStopStartChat :: HasCallStack => TestParams -> IO ()
testStopStartChat ps =
  withNewTestChat ps "bob" bobProfile $ \bob ->
    withNewTestChatCfg ps cfg "alice" aliceProfile $ \alice -> do
      connectUsers alice bob
      alice #> "@bob hi"
      bob <# "alice> hi"
      alice #$> ("/_ttl 1 12", id, "ok")
      alice ##> "/_set prefs @2 {\"timedMessages\": {\"allow\": \"yes\", \"ttl\": 6}}"
      alice <## "you updated preferences for bob:"
      alice <## "Disappearing messages: enabled (you allow: yes (6 sec), contact allows: yes)"
      bob <## "alice updated preferences for you:"
      bob <## "Disappearing messages: enabled (you allow: yes (6 sec), contact allows: yes (6 sec))"
      alice #> "@bob hi timed"
      bob <# "alice> hi timed"
      let ChatController {agentAsync, cleanupManagerAsync, expireCIThreads, timedItemThreads} = chatController alice
      Just (a1, Just a2) <- readTVarIO agentAsync
      Just cleanupA <- readTVarIO cleanupManagerAsync
      [Just expireA] <- M.elems <$> readTVarIO expireCIThreads
      [Just timedTId] <- mapM (readTVarIO >=> maybe (pure Nothing) deRefWeak) . M.elems =<< readTVarIO timedItemThreads
      alice ##> "/_stop"
      alice <## "chat stopped"
      forM_ [a1, a2, cleanupA, expireA] $ \a -> isJust <$> poll a `shouldReturn` True
      threadDelay 100000
      threadStatus timedTId `shouldReturn` ThreadFinished
      isNothing <$> readTVarIO agentAsync `shouldReturn` True
      isNothing <$> readTVarIO cleanupManagerAsync `shouldReturn` True
      M.null <$> readTVarIO expireCIThreads `shouldReturn` True
      M.null <$> readTVarIO timedItemThreads `shouldReturn` True
      alice ##> "/_start"
      alice <### ["chat started", "subscribed 1 connections on server localhost"]
      bob #> "@alice hello"
      alice <# "bob> hello"
      threadDelay 3000000
      alice <### ["timed message deleted: hi timed", "timed message deleted: hello"]
      bob <### ["timed message deleted: hi timed", "timed message deleted: hello"]
      threadDelay 8000000
      alice #$> ("/_get chat @2 count=100", chat, [(1, "chat banner")])
      Just (a1', _) <- readTVarIO agentAsync
      (a1' == a1) `shouldBe` False
      Just cleanupA' <- readTVarIO cleanupManagerAsync
      (cleanupA' == cleanupA) `shouldBe` False
      M.keys <$> readTVarIO expireCIThreads `shouldReturn` [1]
  where
    cfg = testCfg {initialCleanupManagerDelay = 0, cleanupManagerStepDelay = 0, ciExpirationInterval = 500000}

testStartChatFixture :: HasCallStack => TestParams -> IO ()
testStartChatFixture ps =
  withNewTestChatOpts ps testOpts {coreOptions = testCoreOpts {maintenance = True}} "alice" aliceProfile $ \alice ->
    apiFixture "database/start" alice [(netCfg, "NET_CFG")] FixtureRequests {frMarkdown = [], frUris = [], frCommands = ["/_start main=on snd_files=on", "/_network " <> netCfg, "/_check running", "/users", "/_start main=on"]}
  where
    netCfg = LB.unpack $ J.encode defaultNetworkConfig

testMaintenanceMode :: HasCallStack => TestParams -> IO ()
testMaintenanceMode ps = do
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    withNewTestChatOpts ps testOpts {coreOptions = testCoreOpts {maintenance = True}} "alice" aliceProfile $ \alice -> do
      alice ##> "/c"
      alice <## "error: chat not started"
      alice ##> "/_start"
      alice <## "chat started"
      connectUsers alice bob
      alice #> "@bob hi"
      bob <# "alice> hi"
      alice ##> ("/_db export {\"archivePath\": \"" <> archive <> "\"}")
      alice <## "error: chat not stopped"
      alice ##> "/_stop"
      alice <## "chat stopped"
      alice ##> "/_start"
      -- chat works after start
      alice <### ["chat started", "subscribed 1 connections on server localhost"]
      alice #> "@bob hi again"
      bob <# "alice> hi again"
      bob #> "@alice hello"
      alice <# "bob> hello"
      -- export / delete / import
      alice ##> "/_stop"
      alice <## "chat stopped"
      alice ##> ("/_db export {\"archivePath\": \"" <> archive <> "\"}")
      alice <## "ok"
      doesFileExist archive `shouldReturn` True
      alice ##> ("/_db import {\"archivePath\": \"" <> archive <> "\"}")
      alice <## "ok"
      -- cannot start chat after import
      alice ##> "/_start"
      alice <## "error: chat store changed, please restart chat"
    -- works after full restart
    withTestChat ps "alice" $ \alice -> testChatWorking alice bob
  where
    archive = tmpFile ps "alice-chat.zip"

testChatWorking :: HasCallStack => TestCC -> TestCC -> IO ()
testChatWorking alice bob = do
  alice <## "subscribed 1 connections on server localhost"
  testChatMessages alice bob

testChatMessages :: HasCallStack => TestCC -> TestCC -> IO ()
testChatMessages alice bob = do
  alice #> "@bob hello again"
  bob <# "alice> hello again"
  bob #> "@alice hello too"
  alice <# "bob> hello too"

testMaintenanceModeWithFiles :: HasCallStack => TestParams -> IO ()
testMaintenanceModeWithFiles ps = withXFTPServer ps $ do
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    withNewTestChatOpts ps testOpts {coreOptions = testCoreOpts {maintenance = True}} "alice" aliceProfile $ \alice -> do
      alice ##> "/_start"
      alice <## "chat started"
      alice ##> ("/_files_folder " <> aliceFiles)
      alice <## "ok"
      connectUsers alice bob

      bob #> "/f @alice ./tests/fixtures/test.jpg"
      bob <## "use /fc 1 to cancel sending"
      alice <# "bob> sends file test.jpg (136.5 KiB / 139737 bytes)"
      alice <## "use /fr 1 [<dir>/ | <path>] to receive it"
      bob <## "completed uploading file 1 (test.jpg) for alice"

      alice ##> "/fr 1"
      alice
        <### [ "saving file 1 from bob to test.jpg",
               "started receiving file 1 (test.jpg) from bob"
             ]
      alice <## "completed receiving file 1 (test.jpg) from bob"

      src <- B.readFile "./tests/fixtures/test.jpg"
      dest <- B.readFile (aliceFiles </> "test.jpg")
      dest `shouldBe` src

      threadDelay 500000

      let backupDBs = [tmpPath ps <> "/alice_chat.db.bak", tmpPath ps <> "/alice_agent.db.bak"]
      forM_ backupDBs $ \f -> B.writeFile f ""
      alice ##> "/_stop"
      alice <## "chat stopped"
      alice ##> ("/_db export {\"archivePath\": \"" <> archive <> "\"}")
      alice <## "ok"
      let exportedDBs = [tmpPath ps <> "/alice_chat.db.exported", tmpPath ps <> "/alice_agent.db.exported"]
      forM_ exportedDBs $ \f -> B.writeFile f ""
      alice ##> "/_db delete"
      alice <## "ok"
      -- cannot start chat after delete
      alice ##> "/_start"
      alice <## "error: chat store changed, please restart chat"
      doesDirectoryExist aliceFiles `shouldReturn` False
      forM_ exportedDBs $ \f -> doesFileExist f `shouldReturn` False
      alice ##> ("/_db import {\"archivePath\": \"" <> archive <> "\"}")
      alice <## "ok"
      B.readFile (aliceFiles </> "test.jpg") `shouldReturn` src
      forM_ backupDBs $ \f -> doesFileExist f `shouldReturn` False
    -- works after full restart
    withTestChat ps "alice" $ \alice -> testChatWorking alice bob
  where
    aliceFiles = tmpFile ps "alice_files"
    archive = tmpFile ps "alice-chat.zip"

#if !defined(dbPostgres)
testDatabaseEncryption :: HasCallStack => TestParams -> IO ()
testDatabaseEncryption ps = do
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    withNewTestChatOpts ps testOpts {coreOptions = testCoreOpts {maintenance = True}} "alice" aliceProfile $ \alice -> do
      alice ##> "/_start"
      alice <## "chat started"
      connectUsers alice bob
      alice #> "@bob hi"
      bob <# "alice> hi"
      alice ##> "/db encrypt mykey"
      alice <## "error: chat not stopped"
      alice ##> "/db decrypt mykey"
      alice <## "error: chat not stopped"
      alice ##> "/_stop"
      alice <## "chat stopped"
      alice ##> "/db decrypt mykey"
      alice <## "error: chat database is not encrypted"
      alice ##> "/db encrypt mykey"
      alice <## "ok"
      alice ##> "/_start"
      alice <## "error: chat store changed, please restart chat"
    withTestChatOpts ps (getTestOpts True "mykey") "alice" $ \alice -> do
      alice ##> "/_start"
      alice <### ["chat started", "subscribed 1 connections on server localhost"]
      testChatMessages alice bob
      alice ##> "/_stop"
      alice <## "chat stopped"
      alice ##> "/db test key wrongkey"
      alice <## "error opening database after encryption: wrong passphrase or invalid database file"
      alice ##> "/db test key mykey"
      alice <## "ok"
      alice ##> "/db key wrongkey nextkey"
      alice <## "error encrypting database: wrong passphrase or invalid database file"
      alice ##> "/db key mykey nextkey"
      alice <## "ok"
      alice ##> "/_db encryption {\"currentKey\":\"nextkey\",\"newKey\":\"anotherkey\"}"
      alice <## "ok"
    withTestChatOpts ps (getTestOpts True "anotherkey") "alice" $ \alice -> do
      alice ##> "/_start"
      alice <### ["chat started", "subscribed 1 connections on server localhost"]
      testChatMessages alice bob
      alice ##> "/_stop"
      alice <## "chat stopped"
      alice ##> "/db decrypt anotherkey"
      alice <## "ok"
    withTestChat ps "alice" $ \alice -> do
      testChatWorking alice bob
#endif

testConnSyncMissingAgentUsers :: HasCallStack => TestParams -> IO ()
testConnSyncMissingAgentUsers ps = do
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    withNewTestChat ps "alice" aliceProfile $ \alice -> do
      connectUsers alice bob

      alice ##> "/create user alisa"
      showActiveUser alice "alisa"
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"

      alice ##> "/_connections diff"
      alice <## "no difference between agent and chat connections"

      void $ withCCAgentTransaction alice $ \db ->
        DB.execute_ db "DELETE FROM users WHERE user_id = 2"

      alice ##> "/_connections diff"
      alice <## "connections difference summary:"
      alice <## "number of missing users in agent: 1"

      alice ##> "/_connections diff show_ids=on"
      alice <## "connections difference:"
      alice <## "missing users in agent (agent IDs): 2"

      void $ withCCTransaction alice $ \db ->
        DB.execute_ db "UPDATE connections_sync SET should_sync = 1 WHERE connections_sync_id = 1"

    withTestChat ps "alice" $ \alice -> do
      alice <## "connections difference summary:"
      alice <## "number of missing users in agent: 1"

      alice <## "subscribed 1 connections on server localhost"

      alice <##> bob

testConnSyncExtraAgentUsers :: HasCallStack => TestParams -> IO ()
testConnSyncExtraAgentUsers ps = do
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    withNewTestChat ps "alice" aliceProfile $ \alice -> do
      connectUsers alice bob

      alice ##> "/_connections diff"
      alice <## "no difference between agent and chat connections"

      void $ withCCAgentTransaction alice $ \db ->
        DB.execute_ db "INSERT INTO users DEFAULT VALUES"
      agentUserCount <- withCCAgentTransaction alice $ \db ->
        DB.query_ db "SELECT count(1) FROM users" :: IO [[Int]]
      agentUserCount `shouldBe` [[2]]

      alice ##> "/_connections diff"
      alice <## "connections difference summary:"
      alice <## "number of extra users in agent: 1"

      alice ##> "/_connections diff show_ids=on"
      alice <## "connections difference:"
      alice <## "extra users in agent (agent IDs): 2"

      void $ withCCTransaction alice $ \db ->
        DB.execute_ db "UPDATE connections_sync SET should_sync = 1 WHERE connections_sync_id = 1"

    withTestChat ps "alice" $ \alice -> do
      alice <###
        [ "connections difference summary:",
          "number of extra users in agent: 1",
          "removed extra users in agent",
          "subscribed 1 connections on server localhost"
        ]

      threadDelay 100000
      agentUserCount <- withCCAgentTransaction alice $ \db ->
        DB.query_ db "SELECT count(1) FROM users" :: IO [[Int]]
      agentUserCount `shouldBe` [[1]]

      alice <##> bob

testConnSyncMissingAgentConns :: HasCallStack => TestParams -> IO ()
testConnSyncMissingAgentConns ps = do
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    withNewTestChat ps "cath" cathProfile $ \cath -> do
      withNewTestChat ps "alice" aliceProfile $ \alice -> do
        connectUsers alice bob

        alice ##> "/create user alisa"
        showActiveUser alice "alisa"

        -- connection with cath is in user 2, below we delete connection by user_id
        -- because it's one of the simplest ways to differentiate them in agent db
        connectUsers alice cath

        alice ##> "/user alice"
        showActiveUser alice "alice (Alice)"

        alice ##> "/_connections diff"
        alice <## "no difference between agent and chat connections"

        void $ withCCAgentTransaction alice $ \db ->
          DB.execute_ db "DELETE FROM connections WHERE user_id = 2"

        alice ##> "/_connections diff"
        alice <## "connections difference summary:"
        alice <## "number of missing connections in agent: 1"

        alice ##> "/_connections diff show_ids=on"
        alice <## "connections difference:"
        alice <##. "missing connections in agent (agent IDs):"

        void $ withCCTransaction alice $ \db ->
          DB.execute_ db "UPDATE connections_sync SET should_sync = 1 WHERE connections_sync_id = 1"

      withTestChat ps "alice" $ \alice -> do
        alice <## "connections difference summary:"
        alice <## "number of missing connections in agent: 1"

        alice <## "subscribed 1 connections on server localhost"
        -- alice <## "[user: alisa] 1 subscription errors (run with -c option to show each error)"

        alice <##> bob

testConnSyncExtraAgentConns :: HasCallStack => TestParams -> IO ()
testConnSyncExtraAgentConns ps = do
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    withNewTestChat ps "cath" cathProfile $ \cath -> do
      withNewTestChat ps "alice" aliceProfile $ \alice -> do
        connectUsers alice bob
        connectUsers alice cath

        alice ##> "/_connections diff"
        alice <## "no difference between agent and chat connections"

        threadDelay 1000000
        -- deleting connection record in chat db
        void $ withCCTransaction alice $ \db ->
          DB.execute_ db "DELETE FROM connections WHERE contact_id = (SELECT contact_id FROM contacts WHERE local_display_name = 'cath')"
        agentConnCount <- withCCAgentTransaction alice $ \db ->
          DB.query_ db "SELECT count(1) FROM connections" :: IO [[Int]]
        agentConnCount `shouldBe` [[2]]

        alice ##> "/_connections diff"
        alice <## "connections difference summary:"
        alice <## "number of extra connections in agent: 1"

        alice ##> "/_connections diff show_ids=on"
        alice <## "connections difference:"
        alice <##. "extra connections in agent (agent IDs):"

        void $ withCCTransaction alice $ \db ->
          DB.execute_ db "UPDATE connections_sync SET should_sync = 1 WHERE connections_sync_id = 1"

      withTestChat ps "alice" $ \alice -> do
        alice <## "connections difference summary:"
        alice <## "number of extra connections in agent: 1"
        alice <## "removed extra connections in agent"

        alice <## "subscribed 1 connections on server localhost"

        threadDelay 100000
        (withCCAgentTransaction alice $ \db -> DB.query_ db "SELECT count(1) FROM connections" :: IO [[Int]]) `shouldEventuallyReturn` [[1]]

        alice <##> bob

testSubscribeAppNSE :: HasCallStack => TestParams -> IO ()
testSubscribeAppNSE ps =
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    withNewTestChat ps "alice" aliceProfile $ \alice -> do
      let ChatController {agentAsync} = chatController alice
      Just (_, Just subscribed) <- readTVarIO agentAsync
      wait subscribed
      withTestChatOpts ps testOpts {coreOptions = testCoreOpts {maintenance = True}} "alice" $ \nseAlice -> do
        alice ##> "/_app suspend 1"
        alice <### ["ok", "chat suspended"]
        nseAlice ##> "/_start main=off"
        nseAlice <## "chat started"
        threadDelay 100000
        nseAlice ##> "/ad"
        cLink <- getContactLink nseAlice True
        bob ##> ("/c " <> cLink)
        bob <## "connection request sent!"
        (nseAlice </)
        alice ##> "/_app activate"
        alice
          <### [ "ok",
                 "subscribed 1 connections on server localhost",
                 "bob (Bob) wants to connect to you!",
                 "to accept: /ac bob",
                 "to reject: /rc bob (the sender will NOT be notified)"
               ]
        alice ##> "/ac bob"
        alice <## "bob (Bob): accepting contact request, you can send messages to contact"
        concurrently_
          (bob <## "alice (Alice): contact is connected")
          (alice <## "bob (Bob): contact is connected")
        threadDelay 100000
        alice <##> bob

testMuteContact :: HasCallStack => TestParams -> IO ()
testMuteContact =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice #> "@bob hello"
      bob <# "alice> hello"
      bob ##> "/mute @alice"
      bob <## "ok"
      alice #> "@bob hi"
      bob <# "alice> hi <muted>"
      bob ##> "/contacts"
      bob <## "alice (Alice) (muted, you can /unmute @alice)"
      bob ##> "/unmute @alice"
      bob <## "ok"
      bob ##> "/contacts"
      bob <## "alice (Alice)"
      alice #> "@bob hi again"
      bob <# "alice> hi again"

testMuteGroup :: HasCallStack => TestParams -> IO ()
testMuteGroup =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
      createGroup3 "team" alice bob cath
      threadDelay 1000000
      alice #> "#team hello!"
      concurrently_
        (bob <# "#team alice> hello!")
        (cath <# "#team alice> hello!")
      bob ##> "/mute #team"
      bob <## "ok"
      alice #> "#team hi"
      concurrently_
        (bob <# "#team alice> hi <muted>")
        (cath <# "#team alice> hi")
      bob #> "#team hello"
      concurrently_
        (alice <# "#team bob> hello")
        (cath <# "#team bob> hello")
      cath `send` "> #team (hello) hello too!"
      cath <# "#team > bob hello"
      cath <## "      hello too!"
      concurrentlyN_
        [ do
            bob <# "#team cath!> > bob hello <muted>"
            bob <## "      hello too! <muted>",
          do
            alice <# "#team cath> > bob hello"
            alice <## "      hello too!"
        ]
      bob ##> "/unmute mentions #team"
      bob <## "ok"
      alice `send` "> #team @bob (hello) hey bob!"
      alice <# "#team > bob hello"
      alice <## "      hey bob!"
      concurrentlyN_
        [ do
            bob <# "#team alice!> > bob hello"
            bob <## "      hey bob!",
          do
            cath <# "#team alice> > bob hello"
            cath <## "      hey bob!"
        ]
      alice `send` "> #team @cath (hello) hey cath!"
      alice <# "#team > cath hello too!"
      alice <## "      hey cath!"
      concurrentlyN_
        [ do
            bob <# "#team alice> > cath hello too! <muted>"
            bob <## "      hey cath! <muted>",
          do
            cath <# "#team alice!> > cath hello too!"
            cath <## "      hey cath!"
        ]
      bob ##> "/gs"
      bob <## "#team (3 members, mentions only, you can /unmute #team)"
      bob ##> "/unmute #team"
      bob <## "ok"

      threadDelay 1000000

      alice #> "#team hi again"
      concurrently_
        (bob <# "#team alice> hi again")
        (cath <# "#team alice> hi again")
      bob ##> "/block #team alice"
      bob <## "admins or above can't block member for self, use /block for all #team alice"
      -- can bypass with api
      bob ##> "/_member settings #1 1 {\"showMessages\": false}"
      bob <## "ok"
      bob ##> "/ms team"
      bob <## "bob (Bob): admin, you, connected"
      bob <## "alice (Alice): owner, host, connected, blocked"
      bob <## "cath (Catherine): admin, connected"

      threadDelay 1000000

      alice #> "#team test 1"
      concurrently_
        (bob <# "#team alice> test 1 [blocked] <muted>")
        (cath <# "#team alice> test 1")

      threadDelay 1000000

      cath #> "#team test 2"
      concurrently_
        (bob <# "#team cath> test 2")
        (alice <# "#team cath> test 2")
      bob ##> "/tail #team 3"
      bob <# "#team alice> hi again"
      bob <# "#team alice> test 1 [blocked]"
      bob <# "#team cath> test 2"
      threadDelay 1000000
      bob ##> "/unblock #team alice"
      bob <## "admins or above can't block member for self, use /unblock for all #team alice"
      -- can bypass with api
      bob ##> "/_member settings #1 1 {\"showMessages\": true}"
      bob <## "ok"
      bob ##> "/ms team"
      bob <## "bob (Bob): admin, you, connected"
      bob <## "alice (Alice): owner, host, connected"
      bob <## "cath (Catherine): admin, connected"
      alice #> "#team test 3"
      concurrently_
        (bob <# "#team alice> test 3")
        (cath <# "#team alice> test 3")
      cath #> "#team test 4"
      concurrently_
        (bob <# "#team cath> test 4")
        (alice <# "#team cath> test 4")
      bob ##> "/gs"
      bob <## "#team (3 members)"

testCreateSecondUser :: HasCallStack => TestParams -> IO ()
testCreateSecondUser =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
      connectUsers alice bob

      alice ##> "/create user alisa"
      showActiveUser alice "alisa"

      -- connect using second user
      connectUsers alice bob
      alice #> "@bob hello"
      bob <# "alisa> hello"
      bob #> "@alisa hey"
      alice <# "bob> hey"

      alice ##> "/user"
      showActiveUser alice "alisa"

      alice ##> "/users"
      alice <## "alice (Alice)"
      alice <## "alisa (active)"

      -- receive message to first user
      bob #> "@alice hey alice"
      (alice, "alice") $<# "bob> hey alice"

      connectUsers alice cath

      -- set active user to first user
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"

      alice ##> "/user"
      showActiveUser alice "alice (Alice)"

      alice ##> "/users"
      alice <## "alice (Alice) (active)"
      alice <## "alisa"

      alice <##> bob

      cath #> "@alisa hey alisa"
      (alice, "alisa") $<# "cath> hey alisa"
      alice ##> "@cath hi cath"
      alice <## "no contact cath"

      -- set active user to second user
      alice ##> "/_user 2"
      showActiveUser alice "alisa"

testUsersSubscribeAfterRestart :: HasCallStack => TestParams -> IO ()
testUsersSubscribeAfterRestart ps = do
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    withNewTestChat ps "alice" aliceProfile $ \alice -> do
      connectUsers alice bob
      alice <##> bob

      alice ##> "/create user alisa"
      showActiveUser alice "alisa"
      connectUsers alice bob
      alice <##> bob

    withTestChat ps "alice" $ \alice -> do
      -- second user is active
      alice <## "subscribed 1 connections on server localhost"
      alice <## "subscribed 1 connections on server localhost"

      -- second user receives message
      alice <##> bob

      -- first user receives message
      bob #> "@alice hey alice"
      (alice, "alice") $<# "bob> hey alice"

testServiceRequestResponse :: HasCallStack => TestParams -> IO ()
testServiceRequestResponse =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    alice ##> "/ad pq_ratchet=on"
    (sLink, _) <- getContactLinks alice True
    alice ##> "/_stop"
    alice <## "chat stopped"
    alice ##> "/_start main=on snd_files=on service_requests=on"
    alice <### ["chat started", "subscribed 1 connections on server localhost"]
    concurrently_
      ( do
          bob ##> ("/_service_request 1 " <> sLink <> " {\"ping\":1}")
          bob <## "service response: {\"pong\":2}"
      )
      ( do
          reqId <- serviceRequestId alice
          alice <## "request: {\"ping\":1}"
          alice ##> ("/_service_response 1 " <> reqId <> " {\"pong\":2}")
          replyConnId <- serviceReplyConnId alice
          alice <## ("service reply sent, connection id: " <> replyConnId)
      )
  where
    serviceRequestId cc = getTermLine cc >>= maybe (serviceRequestId cc) pure . stripPrefix "service request "
    serviceReplyConnId cc = getTermLine cc >>= maybe (serviceReplyConnId cc) pure . stripPrefix "service reply accepted, connection id: "

testSignedServiceRequest :: HasCallStack => TestParams -> IO ()
testSignedServiceRequest =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    alice ##> "/ad pq_ratchet=on"
    (sLink, _) <- getContactLinks alice True
    alice ##> "/_stop"
    alice <## "chat stopped"
    alice ##> "/_start main=on snd_files=on service_requests=on"
    alice <### ["chat started", "subscribed 1 connections on server localhost"]
    g <- C.newRandom
    (pub, priv :: C.PrivateKeyEd25519) <- atomically $ C.generateKeyPair g
    let signKey = B.unpack $ strEncode $ C.StoredPrivateKey priv
        pubStr = B.unpack $ strEncode pub
    concurrently_
      ( do
          bob ##> ("/_service_request 1 " <> sLink <> " sign_key=" <> signKey <> " {\"ping\":1}")
          bob <## "service response: {\"pong\":2}"
      )
      ( do
          reqId <- serviceRequestId alice
          alice <## ("signed by " <> pubStr)
          alice <## "request: {\"ping\":1}"
          alice ##> ("/_service_response 1 " <> reqId <> " {\"pong\":2}")
          replyConnId <- serviceReplyConnId alice
          alice <## ("service reply sent, connection id: " <> replyConnId)
      )
  where
    serviceRequestId cc = getTermLine cc >>= maybe (serviceRequestId cc) pure . stripPrefix "service request "
    serviceReplyConnId cc = getTermLine cc >>= maybe (serviceReplyConnId cc) pure . stripPrefix "service reply accepted, connection id: "

testServiceRequestDroppedWhenOff :: HasCallStack => TestParams -> IO ()
testServiceRequestDroppedWhenOff =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    alice ##> "/ad pq_ratchet=on"
    (sLink, _) <- getContactLinks alice True
    bob ##> ("/_service_request 1 " <> sLink <> " timeout=2 {\"ping\":1}")
    bob <## "smp agent error: AGENT {agentErr = A_SERVICE {serviceError = ASETimeout}}"

testServiceRequestNonDRAddress :: HasCallStack => TestParams -> IO ()
testServiceRequestNonDRAddress =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    alice ##> "/ad"
    (sLink, _) <- getContactLinks alice True
    bob ##> ("/_service_request 1 " <> sLink <> " {\"ping\":1}")
    bob <## "smp agent error: AGENT {agentErr = A_SERVICE {serviceError = ASENotDRAddress}}"

testMultipleUserAddresses :: HasCallStack => TestParams -> IO ()
testMultipleUserAddresses =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
      alice ##> "/ad"
      cLinkAlice <- getContactLink alice True
      bob ##> ("/c " <> cLinkAlice)
      alice <#? bob
      alice @@@ [("@bob", "Audio/video calls: enabled")]
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob): contact is connected")
      threadDelay 100000
      alice @@@ [("@bob", lastChatFeature)]
      alice <##> bob

      alice ##> "/create user alisa"
      showActiveUser alice "alisa"

      -- connect using second user address
      alice ##> "/ad"
      cLinkAlisa <- getContactLink alice True
      bob ##> ("/c " <> cLinkAlisa)
      alice <#? bob
      alice #$> ("/_get chats 2 pcc=on", chats, [("@bob", "Audio/video calls: enabled"), ("@Ask SimpleX Team", ""), ("*", "")])
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alisa: contact is connected")
        (alice <## "bob (Bob): contact is connected")
      threadDelay 100000
      alice #$> ("/_get chats 2 pcc=on", chats, [("@bob", lastChatFeature), ("@Ask SimpleX Team", ""), ("*", "")])
      alice <##> bob

      bob #> "@alice hey alice"
      (alice, "alice") $<# "bob> hey alice"

      -- delete first user address
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"

      alice ##> "/da"
      alice <## "Your chat address is deleted - accepted contacts will remain connected."
      alice <## "To create a new chat address use /ad"

      -- second user receives request when not active
      cath ##> ("/c " <> cLinkAlisa)
      cath <## "connection request sent!"
      alice <## "[user: alisa] cath (Catherine) wants to connect to you!"
      alice <## "to accept: /ac cath"
      alice <## "to reject: /rc cath (the sender will NOT be notified)"

      -- accept request
      alice ##> "/user alisa"
      showActiveUser alice "alisa"

      alice ##> "/ac cath"
      alice <## "cath (Catherine): accepting contact request, you can send messages to contact"
      concurrently_
        (cath <## "alisa: contact is connected")
        (alice <## "cath (Catherine): contact is connected")
      threadDelay 100000
      alice #$> ("/_get chats 2 pcc=on", chats, [("@cath", lastChatFeature), ("@bob", "hey"), ("@Ask SimpleX Team", ""), ("*", "")])
      alice <##> cath

      -- first user doesn't have cath as contact
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      alice @@@ [("@bob", "hey alice")]

testCreateUserSameServers :: HasCallStack => TestParams -> IO ()
testCreateUserSameServers =
  testChat2 aliceProfile bobProfile $
    \alice _ -> do
      alice #$> ("/smp smp://2345-w==@smp2.example.im smp://3456-w==@smp3.example.im:5224", id, "ok")
      alice #$> ("/xftp xftp://2345-w==@xftp2.example.im xftp://3456-w==@xftp3.example.im:5224", id, "ok")
      checkCustomServers alice

      alice ##> "/create user alisa"
      showActiveUser alice "alisa"

      checkCustomServers alice
  where
    checkCustomServers alice = do
      alice ##> "/smp"
      alice <## "Your servers"
      alice <## "  SMP servers"
      alice <## "    smp://2345-w==@smp2.example.im"
      alice <## "    smp://3456-w==@smp3.example.im:5224"
      alice ##> "/xftp"
      alice <## "Your servers"
      alice <## "  XFTP servers"
      alice <## "    xftp://2345-w==@xftp2.example.im"
      alice <## "    xftp://3456-w==@xftp3.example.im:5224"

testDeleteUser :: HasCallStack => TestParams -> IO ()
testDeleteUser =
  testChat4 aliceProfile bobProfile cathProfile danProfile $
    \alice bob cath dan -> do
      connectUsers alice bob

      alice ##> "/create user alisa"
      showActiveUser alice "alisa"

      -- cannot delete active user when there is another user

      alice ##> "/_delete user 2 del_smp=off"
      alice <## "cannot delete active user"

      -- delete user without deleting SMP queues

      connectUsers alice cath
      alice <##> cath

      alice ##> "/users"
      alice <## "alice (Alice)"
      alice <## "alisa (active)"

      alice ##> "/_delete user 1 del_smp=off"
      alice <## "ok"

      alice ##> "/users"
      alice <## "alisa (active)"

      bob #> "@alice hey"
      -- no connection authorization error - connection wasn't deleted
      (alice </)

      -- cannot delete active user when there is another user

      alice ##> "/create user alisa2"
      showActiveUser alice "alisa2"

      connectUsers alice dan
      alice <##> dan

      alice ##> "/delete user alisa2"
      alice <## "cannot delete active user"

      alice ##> "/users"
      alice <## "alisa"
      alice <## "alisa2 (active)"

      alice <##> dan

      -- delete user deleting SMP queues

      alice ##> "/delete user alisa"
      alice <### ["ok", "completed deleting user"]

      alice ##> "/users"
      alice <## "alisa2 (active)"

      cath #> "@alisa hey"
      cath <## "[alisa, contactId: 2, connId: 1] error: connection authorization failed - this could happen if connection was deleted, secured with different credentials, or due to a bug - please re-create the connection"
      (alice </)

      alice <##> dan

      -- delete last active user

      alice ##> "/delete user alisa2 del_smp=off"
      alice <### ["ok", "completed deleting user"]
      alice ##> "/users"
      alice <## "no users"

      alice ##> "/create user alisa3"
      showActiveUser alice "alisa3"
      alice ##> "/delete user alisa3 del_smp=on"
      alice <### ["ok", "completed deleting user"]
      alice ##> "/users"
      alice <## "no users"

      alice ##> "/create user alisa4"
      showActiveUser alice "alisa4"
      connectUsers alice bob
      alice <##> bob
      alice ##> "/delete user alisa4 del_smp=on"
      alice <### ["ok", "completed deleting user"]
      alice ##> "/users"
      alice <## "no users"

testDeleteUserChatTags :: HasCallStack => TestParams -> IO ()
testDeleteUserChatTags =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob

      alice ##> "/_create tag {\"text\":\"my tag\"}"
      alice <## "[{\"chatTagId\":1,\"chatTagText\":\"my tag\"}]"
      alice ##> "/_tags @2 1"
      alice <## "chat tags updated"

      alice ##> "/create user alisa"
      showActiveUser alice "alisa"

      alice ##> "/_delete user 1 del_smp=off"
      alice <## "ok"

      alice ##> "/users"
      alice <## "alisa (active)"

testRejectCrossUserChatTTL :: HasCallStack => TestParams -> IO ()
testRejectCrossUserChatTTL =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob

      alice #$> ("/_ttl 1 @2 2", id, "ok")
      alice #$> ("/ttl @bob", id, "old messages are set to be deleted after: 2 second(s)")

      alice ##> "/create user alisa"
      showActiveUser alice "alisa"

      alice ##> "/_ttl 2 @2 9"
      alice <##. "chat db error:"

      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      alice #$> ("/ttl @bob", id, "old messages are set to be deleted after: 2 second(s)")

testUsersDifferentCIExpirationTTL :: HasCallStack => TestParams -> IO ()
testUsersDifferentCIExpirationTTL ps = do
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    withNewTestChatCfg ps cfg "alice" aliceProfile $ \alice -> do
      -- first user messages
      connectUsers alice bob

      alice #> "@bob alice 1"
      bob <# "alice> alice 1"
      bob #> "@alice alice 2"
      alice <# "bob> alice 2"

      -- second user messages
      alice ##> "/create user alisa"
      showActiveUser alice "alisa"
      connectUsers alice bob

      alice #> "@bob alisa 1"
      bob <# "alisa> alisa 1"
      bob #> "@alisa alisa 2"
      alice <# "bob> alisa 2"

      -- set ttl for first user
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      alice #$> ("/_ttl 1 10", id, "ok")

      -- set ttl for second user
      alice ##> "/user alisa"
      showActiveUser alice "alisa"
      alice #$> ("/_ttl 2 25", id, "ok")

      -- first user messages
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      alice #$> ("/ttl", id, "old messages are set to be deleted after: 10 second(s)")

      alice #> "@bob alice 3"
      bob <# "alice> alice 3"
      bob #> "@alice alice 4"
      alice <# "bob> alice 4"

      alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(1, "alice 1"), (0, "alice 2"), (1, "alice 3"), (0, "alice 4")])

      -- second user messages
      alice ##> "/user alisa"
      showActiveUser alice "alisa"
      alice #$> ("/ttl", id, "old messages are set to be deleted after: 25 second(s)")

      alice #> "@bob alisa 3"
      bob <# "alisa> alisa 3"
      bob #> "@alisa alisa 4"
      alice <# "bob> alisa 4"

      alice #$> ("/_get chat @5 count=100", chat, chatFeatures <> [(1, "alisa 1"), (0, "alisa 2"), (1, "alisa 3"), (0, "alisa 4")])

      threadDelay 12000000

      -- messages both before and after setting chat item ttl are deleted
      -- first user messages
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      (alice ##> "/_get chat @2 count=100" >> chat <$> getTermLine alice) `shouldEventuallyReturn` [(1,"chat banner")]

      -- second user messages
      alice ##> "/user alisa"
      showActiveUser alice "alisa"
      alice #$> ("/_get chat @5 count=100", chat, chatFeatures <> [(1, "alisa 1"), (0, "alisa 2"), (1, "alisa 3"), (0, "alisa 4")])

      threadDelay 15000000

      (alice ##> "/_get chat @5 count=100" >> chat <$> getTermLine alice) `shouldEventuallyReturn` [(1,"chat banner")]
  where
    cfg = testCfg {initialCleanupManagerDelay = 0, cleanupManagerStepDelay = 0, ciExpirationInterval = 500000}

testUsersRestartCIExpiration :: HasCallStack => TestParams -> IO ()
testUsersRestartCIExpiration ps = do
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    withNewTestChatCfg ps cfg "alice" aliceProfile $ \alice -> do
      -- set ttl for first user
      alice #$> ("/_ttl 1 10", id, "ok")
      connectUsers alice bob

      -- create second user and set ttl
      alice ##> "/create user alisa"
      showActiveUser alice "alisa"
      alice #$> ("/_ttl 2 25", id, "ok")
      connectUsers alice bob

      -- first user messages
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"

      alice #> "@bob alice 1"
      bob <# "alice> alice 1"
      bob #> "@alice alice 2"
      alice <# "bob> alice 2"

      -- second user messages
      alice ##> "/user alisa"
      showActiveUser alice "alisa"

      alice #> "@bob alisa 1"
      bob <# "alisa> alisa 1"
      bob #> "@alisa alisa 2"
      alice <# "bob> alisa 2"

      -- first user will be active on restart
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"

    withTestChatCfg ps cfg "alice" $ \alice -> do
      alice <## "subscribed 1 connections on server localhost"
      alice <## "subscribed 1 connections on server localhost"

      -- first user messages
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      alice #$> ("/ttl", id, "old messages are set to be deleted after: 10 second(s)")

      alice #> "@bob alice 3"
      bob <# "alice> alice 3"
      bob #> "@alice alice 4"
      alice <# "bob> alice 4"

      alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(1, "alice 1"), (0, "alice 2"), (1, "alice 3"), (0, "alice 4")])

      -- second user messages
      alice ##> "/user alisa"
      showActiveUser alice "alisa"
      alice #$> ("/ttl", id, "old messages are set to be deleted after: 25 second(s)")

      alice #> "@bob alisa 3"
      bob <# "alisa> alisa 3"
      bob #> "@alisa alisa 4"
      alice <# "bob> alisa 4"

      alice #$> ("/_get chat @5 count=100", chat, chatFeatures <> [(1, "alisa 1"), (0, "alisa 2"), (1, "alisa 3"), (0, "alisa 4")])

      threadDelay 12000000

      -- messages both before and after restart are deleted
      -- first user messages
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      (alice ##> "/_get chat @2 count=100" >> chat <$> getTermLine alice) `shouldEventuallyReturn` [(1,"chat banner")]

      -- second user messages
      alice ##> "/user alisa"
      showActiveUser alice "alisa"
      alice #$> ("/_get chat @5 count=100", chat, chatFeatures <> [(1, "alisa 1"), (0, "alisa 2"), (1, "alisa 3"), (0, "alisa 4")])

      threadDelay 15000000

      (alice ##> "/_get chat @5 count=100" >> chat <$> getTermLine alice) `shouldEventuallyReturn` [(1,"chat banner")]
  where
    cfg = testCfg {initialCleanupManagerDelay = 0, cleanupManagerStepDelay = 0, ciExpirationInterval = 500000}

testEnableCIExpirationOnlyForOneUser :: HasCallStack => TestParams -> IO ()
testEnableCIExpirationOnlyForOneUser ps = do
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    withNewTestChatCfg ps cfg "alice" aliceProfile $ \alice -> do
      -- first user messages
      connectUsers alice bob

      alice #> "@bob alice 1"
      bob <# "alice> alice 1"
      bob #> "@alice alice 2"
      alice <# "bob> alice 2"

      alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(1, "alice 1"), (0, "alice 2")])

      -- second user messages before first user sets ttl
      alice ##> "/create user alisa"
      showActiveUser alice "alisa"
      connectUsers alice bob

      alice #> "@bob alisa 1"
      bob <# "alisa> alisa 1"
      bob #> "@alisa alisa 2"
      alice <# "bob> alisa 2"

      -- set ttl for first user
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      alice #$> ("/_ttl 1 1", id, "ok")

      -- second user messages after first user sets ttl
      alice ##> "/user alisa"
      showActiveUser alice "alisa"

      alice #> "@bob alisa 3"
      bob <# "alisa> alisa 3"
      bob #> "@alisa alisa 4"
      alice <# "bob> alisa 4"

      alice #$> ("/_get chat @5 count=100", chat, chatFeatures <> [(1, "alisa 1"), (0, "alisa 2"), (1, "alisa 3"), (0, "alisa 4")])

      threadDelay 2000000

      -- messages are deleted for first user
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      alice #$> ("/_get chat @2 count=100", chat, [(1,"chat banner")])

      -- messages are not deleted for second user
      alice ##> "/user alisa"
      showActiveUser alice "alisa"
      alice #$> ("/_get chat @5 count=100", chat, chatFeatures <> [(1, "alisa 1"), (0, "alisa 2"), (1, "alisa 3"), (0, "alisa 4")])

    withTestChatCfg ps cfg "alice" $ \alice -> do
      alice <## "subscribed 1 connections on server localhost"
      alice <## "subscribed 1 connections on server localhost"

      -- messages are not deleted for second user after restart
      alice #$> ("/_get chat @5 count=100", chat, chatFeatures <> [(1, "alisa 1"), (0, "alisa 2"), (1, "alisa 3"), (0, "alisa 4")])

      alice #> "@bob alisa 5"
      bob <# "alisa> alisa 5"
      bob #> "@alisa alisa 6"
      alice <# "bob> alisa 6"

      threadDelay 2000000

      -- new messages are not deleted for second user
      alice #$> ("/_get chat @5 count=100", chat, chatFeatures <> [(1, "alisa 1"), (0, "alisa 2"), (1, "alisa 3"), (0, "alisa 4"), (1, "alisa 5"), (0, "alisa 6")])
  where
    cfg = testCfg {initialCleanupManagerDelay = 0, cleanupManagerStepDelay = 0, ciExpirationInterval = 500000}

testDisableCIExpirationOnlyForOneUser :: HasCallStack => TestParams -> IO ()
testDisableCIExpirationOnlyForOneUser ps = do
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    withNewTestChatCfg ps cfg "alice" aliceProfile $ \alice -> do
      -- set ttl for first user
      alice #$> ("/_ttl 1 1", id, "ok")
      connectUsers alice bob

      -- create second user and set ttl
      alice ##> "/create user alisa"
      showActiveUser alice "alisa"
      alice #$> ("/_ttl 2 5", id, "ok")
      connectUsers alice bob

      -- first user disables expiration
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      alice #$> ("/ttl none", id, "ok")
      alice #$> ("/ttl", id, "old messages are not being deleted")

      -- second user still has ttl configured
      alice ##> "/user alisa"
      showActiveUser alice "alisa"
      alice #$> ("/ttl", id, "old messages are set to be deleted after: 5 second(s)")

      alice #> "@bob alisa 1"
      bob <# "alisa> alisa 1"
      bob #> "@alisa alisa 2"
      alice <# "bob> alisa 2"

      alice #$> ("/_get chat @5 count=100", chat, chatFeatures <> [(1, "alisa 1"), (0, "alisa 2")])

      threadDelay 6000000

      -- second user messages are deleted
      (alice ##> "/_get chat @5 count=100" >> chat <$> getTermLine alice) `shouldEventuallyReturn` [(1,"chat banner")]

    withTestChatCfg ps cfg "alice" $ \alice -> do
      alice <## "subscribed 1 connections on server localhost"
      alice <## "subscribed 1 connections on server localhost"

      -- second user still has ttl configured after restart
      alice #$> ("/ttl", id, "old messages are set to be deleted after: 5 second(s)")

      alice #> "@bob alisa 3"
      bob <# "alisa> alisa 3"
      bob #> "@alisa alisa 4"
      alice <# "bob> alisa 4"

      alice #$> ("/_get chat @5 count=100", chat, [(1,"chat banner"), (1, "alisa 3"), (0, "alisa 4")])

      threadDelay 6000000

      -- second user messages are deleted
      (alice ##> "/_get chat @5 count=100" >> chat <$> getTermLine alice) `shouldEventuallyReturn` [(1,"chat banner")]
  where
    cfg = testCfg {initialCleanupManagerDelay = 0, cleanupManagerStepDelay = 0, ciExpirationInterval = 500000}

testUsersTimedMessages :: HasCallStack => TestParams -> IO ()
testUsersTimedMessages ps' = do
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    withNewTestChat ps "alice" aliceProfile $ \alice -> do
      connectUsers alice bob
      configureTimedMessages alice bob "2" "10"

      -- create second user and configure timed messages for contact
      alice ##> "/create user alisa"
      showActiveUser alice "alisa"
      connectUsers alice bob
      configureTimedMessages alice bob "5" "16"

      -- first user messages
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"

      alice #> "@bob alice 1"
      bob <# "alice> alice 1"
      bob #> "@alice alice 2"
      alice <# "bob> alice 2"

      -- second user messages
      alice ##> "/user alisa"
      showActiveUser alice "alisa"

      alice #> "@bob alisa 1"
      bob <# "alisa> alisa 1"
      bob #> "@alisa alisa 2"
      alice <# "bob> alisa 2"

      -- messages are deleted after ttl
      threadDelay 6000000

      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      alice #$> ("/_get chat @2 count=100", chat, [(1,"chat banner"), (1, "alice 1"), (0, "alice 2")])

      alice ##> "/user alisa"
      showActiveUser alice "alisa"
      alice #$> ("/_get chat @5 count=100", chat, [(1,"chat banner"), (1, "alisa 1"), (0, "alisa 2")])

      threadDelay 4000000

      alice <### ["[user: alice] timed message deleted: alice 1", "[user: alice] timed message deleted: alice 2"]
      bob <### ["timed message deleted: alice 1", "timed message deleted: alice 2"]

      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      alice #$> ("/_get chat @2 count=100", chat, [(1,"chat banner")])

      alice ##> "/user alisa"
      showActiveUser alice "alisa"
      alice #$> ("/_get chat @5 count=100", chat, [(1,"chat banner"), (1, "alisa 1"), (0, "alisa 2")])

      threadDelay 7000000

      alice <### ["timed message deleted: alisa 1", "timed message deleted: alisa 2"]
      bob <### ["timed message deleted: alisa 1", "timed message deleted: alisa 2"]

      alice ##> "/user"
      showActiveUser alice "alisa"
      alice #$> ("/_get chat @5 count=100", chat, [(1,"chat banner")])

      -- first user messages
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"

      alice #> "@bob alice 3"
      bob <# "alice> alice 3"
      bob #> "@alice alice 4"
      alice <# "bob> alice 4"

      -- second user messages
      alice ##> "/user alisa"
      showActiveUser alice "alisa"

      alice #> "@bob alisa 3"
      bob <# "alisa> alisa 3"
      bob #> "@alisa alisa 4"
      alice <# "bob> alisa 4"

    withTestChat ps "alice" $ \alice -> do
      alice <## "subscribed 1 connections on server localhost"
      alice <## "subscribed 1 connections on server localhost"

      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      alice #$> ("/_get chat @2 count=100", chat, [(1,"chat banner"), (1, "alice 3"), (0, "alice 4")])

      alice ##> "/user alisa"
      showActiveUser alice "alisa"
      alice #$> ("/_get chat @5 count=100", chat, [(1,"chat banner"), (1, "alisa 3"), (0, "alisa 4")])

      -- messages are deleted after restart
      threadDelay 8000000

      alice <### ["[user: alice] timed message deleted: alice 3", "[user: alice] timed message deleted: alice 4"]
      bob <### ["timed message deleted: alice 3", "timed message deleted: alice 4"]

      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      alice #$> ("/_get chat @2 count=100", chat, [(1,"chat banner")])

      alice ##> "/user alisa"
      showActiveUser alice "alisa"
      alice #$> ("/_get chat @5 count=100", chat, [(1,"chat banner"), (1, "alisa 3"), (0, "alisa 4")])

      threadDelay 8000000

      alice <### ["timed message deleted: alisa 3", "timed message deleted: alisa 4"]
      bob <### ["timed message deleted: alisa 3", "timed message deleted: alisa 4"]

      alice ##> "/user"
      showActiveUser alice "alisa"
      alice #$> ("/_get chat @5 count=100", chat, [(1,"chat banner")])
  where
    ps = ps' {printOutput = True} :: TestParams
    configureTimedMessages :: HasCallStack => TestCC -> TestCC -> String -> String -> IO ()
    configureTimedMessages alice bob bobId ttl = do
      aliceName <- userName alice
      alice ##> ("/_set prefs @" <> bobId <> " {\"timedMessages\": {\"allow\": \"yes\", \"ttl\": " <> ttl <> "}}")
      alice <## "you updated preferences for bob:"
      alice <## ("Disappearing messages: enabled (you allow: yes (" <> ttl <> " sec), contact allows: yes)")
      bob <## (aliceName <> " updated preferences for you:")
      bob <## ("Disappearing messages: enabled (you allow: yes (" <> ttl <> " sec), contact allows: yes (" <> ttl <> " sec))")
      alice #$> ("/clear bob", id, "bob: all messages are removed locally ONLY") -- to remove feature items

testUserPrivacy :: HasCallStack => TestParams -> IO ()
testUserPrivacy =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice ##> "/create user alisa"
      showActiveUser alice "alisa"
      -- connect using second user
      connectUsers alice bob
      threadDelay 1000000
      alice #> "@bob hello"
      threadDelay 1000000
      bob <# "alisa> hello"
      bob #> "@alisa hey"
      alice <# "bob> hey"
      bob #> "@alice hey"
      (alice, "[user: alice] ") ^<# "bob> hey"
      -- hide user profile
      alice ##> "/hide user my_password"
      userHidden alice "current "
      -- shows messages when active
      bob #> "@alisa hello again"
      alice <# "bob> hello again"
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      -- does not show messages to user
      bob #> "@alisa this won't show"
      (alice </)
      -- does not show hidden user
      alice ##> "/users"
      alice <## "alice (Alice) (active)"
      (alice </)
      -- requires password to switch to the user
      alice ##> "/user alisa"
      alice <## "user does not exist or incorrect password"
      alice ##> "/user alisa wrong_password"
      alice <## "user does not exist or incorrect password"
      alice ##> "/user alisa my_password"
      showActiveUser alice "alisa"
      -- shows hidden user when active
      alice ##> "/users"
      alice <## "alice (Alice)"
      alice <## "alisa (active, hidden, muted, unread: 1)"
      -- hidden message is saved
      alice ##> "/tail 11"
      alice <##? chatHistory
      alice ##> "/_get items count=11"
      alice <##? chatHistory
      alice ##> "/_get items before=15 count=10"
      alice
        <##? [ "@bob chat banner",
               ConsoleString ("bob> " <> e2eeInfoPQStr),
               "bob> Disappearing messages: allowed",
               "bob> Full deletion: off",
               "bob> Message reactions: enabled",
               "bob> Voice messages: enabled",
               "bob> Audio/video calls: enabled"
             ]
      alice ##> "/_get items around=13 count=2"
      alice
        <##? [ "bob> Full deletion: off",
               "bob> Message reactions: enabled",
               "bob> Voice messages: enabled",
               "bob> Audio/video calls: enabled",
               "@bob hello"
             ]
      alice ##> "/_get items after=14 count=10"
      alice
        <##? [ "@bob hello",
               "bob> hey",
               "bob> hello again",
               "bob> this won't show"
             ]
      -- change profile password
      alice ##> "/unmute user"
      alice <## "hidden user always muted when inactive"
      alice ##> "/hide user password"
      alice <## "user is already hidden"
      alice ##> "/unhide user wrong_password"
      alice <## "user does not exist or incorrect password"
      alice ##> "/unhide user my_password"
      userVisible alice "current "
      alice ##> "/hide user new_password"
      userHidden alice "current "
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      -- delete last visible active user
      alice ##> "/_delete user 1 del_smp=on"
      alice <### ["ok", "completed deleting user"]
      -- hidden user is not shown
      alice ##> "/users"
      alice <## "no users"
      -- but it is still possible to switch to it
      alice ##> "/user alisa wrong_password"
      alice <## "user does not exist or incorrect password"
      alice ##> "/user alisa new_password"
      showActiveUser alice "alisa"
      alice ##> "/create user alisa2"
      showActiveUser alice "alisa2"
      alice ##> "/_hide user 3 \"password2\""
      alice <## "cannot hide the only not hidden user"
      -- change profile privacy for inactive user via API requires correct password
      alice ##> "/_unmute user 2"
      alice <## "hidden user always muted when inactive"
      alice ##> "/_hide user 2 \"password\""
      alice <## "user is already hidden"
      alice ##> "/_unhide user 2 \"wrong_password\""
      alice <## "user does not exist or incorrect password"
      alice ##> "/_unhide user 2 \"new_password\""
      userVisible alice ""
      alice ##> "/_hide user 2 \"another_password\""
      userHidden alice ""
      alice ##> "/_delete user 2 del_smp=on"
      alice <## "user does not exist or incorrect password"
      alice ##> "/_delete user 2 del_smp=on \"wrong_password\""
      alice <## "user does not exist or incorrect password"
      alice ##> "/_delete user 2 del_smp=on \"another_password\""
      alice <### ["ok", "completed deleting user"]
      alice ##> "/_delete user 3 del_smp=on"
      alice <### ["ok", "completed deleting user"]
  where
    userHidden alice current = do
      alice <## (current <> "user alisa:")
      alice <## "messages are hidden (use /tail to view)"
      alice <## "profile is hidden"
    userVisible alice current = do
      alice <## (current <> "user alisa:")
      alice <## "messages are shown"
      alice <## "profile is visible"
    chatHistory =
      [ "@bob chat banner",
        ConsoleString ("bob> " <> e2eeInfoPQStr),
        "bob> Disappearing messages: allowed",
        "bob> Full deletion: off",
        "bob> Message reactions: enabled",
        "bob> Voice messages: enabled",
        "bob> Audio/video calls: enabled",
        "@bob hello",
        "bob> hey",
        "bob> hello again",
        "bob> this won't show"
      ]

testSetChatItemTTL :: HasCallStack => TestParams -> IO ()
testSetChatItemTTL =
  testChat2 aliceProfile bobProfile $
    \alice bob -> withXFTPServer alice $ do
      connectUsers alice bob
      alice #> "@bob 1"
      bob <# "alice> 1"
      bob #> "@alice 2"
      alice <# "bob> 2"
      -- chat item with file
      alice #$> ("/_files_folder " <> tmpFile alice "app_files", id, "ok")
      copyFile "./tests/fixtures/test.jpg" $ tmpFile alice "app_files/test.jpg"
      alice ##> "/_send @2 json [{\"filePath\": \"test.jpg\", \"msgContent\": {\"text\":\"\",\"type\":\"image\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\"}}]"
      alice <# "/f @bob test.jpg"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 1 (test.jpg) for bob"
      -- above items should be deleted after we set ttl
      threadDelay 6000000
      alice #> "@bob 3"
      bob <# "alice> 3"
      bob #> "@alice 4"
      alice <# "bob> 4"
      alice #$> ("/_get chat @2 count=100", chatF, chatFeaturesF <> [((1, "1"), Nothing), ((0, "2"), Nothing), ((1, ""), Just "test.jpg"), ((1, "3"), Nothing), ((0, "4"), Nothing)])
      checkActionDeletesFile (tmpFile alice "app_files/test.jpg") $
        alice #$> ("/_ttl 1 5", id, "ok")
      alice #$> ("/_get chat @2 count=100", chat, [(1, "chat banner"), (1, "3"), (0, "4")]) -- when expiration is turned on, first cycle is synchronous
      bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "1"), (1, "2"), (0, ""), (0, "3"), (1, "4")])
      alice #$> ("/_ttl 1", id, "old messages are set to be deleted after: 5 second(s)")
      alice #$> ("/ttl week", id, "ok")
      alice #$> ("/ttl", id, "old messages are set to be deleted after: one week")
      alice #$> ("/ttl none", id, "ok")
      alice #$> ("/ttl", id, "old messages are not being deleted")

testSetDirectChatTTL :: HasCallStack => TestParams -> IO ()
testSetDirectChatTTL =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
        connectUsers alice bob
        connectUsers alice cath
        alice #> "@bob 1"
        bob <# "alice> 1"
        bob #> "@alice 2"
        alice <# "bob> 2"
        -- above items should be deleted after we set ttl
        alice #> "@cath 10"
        cath <# "alice> 10"
        cath #> "@alice 11"
        alice <# "cath> 11"
        alice #$> ("/ttl @cath none", id, "ok")
        alice #$> ("/ttl @cath", id, "old messages are not being deleted")

        threadDelay 6000000
        alice #> "@bob 3"
        bob <# "alice> 3"
        bob #> "@alice 4"
        alice <# "bob> 4"
        alice #$> ("/_get chat @2 count=100", chatF, chatFeaturesF <> [((1, "1"), Nothing), ((0, "2"), Nothing), ((1, "3"), Nothing), ((0, "4"), Nothing)])
        alice #$> ("/_ttl 1 5", id, "ok")
         -- when expiration is turned on, first cycle is synchronous
        alice #$> ("/_get chat @2 count=100", chat, [(1, "chat banner"), (1, "3"), (0, "4")])

        -- chat @3 doesn't expire since it was set to not expire
        alice #$> ("/_get chat @3 count=100", chat, chatFeatures <> [(1, "10"), (0, "11")])
        bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "1"), (1, "2"), (0, "3"), (1, "4")])

        -- remove global ttl
        alice #$> ("/ttl none", id, "ok")
        alice #> "@bob 5"
        bob <# "alice> 5"
        bob #> "@alice 6"
        alice <# "bob> 6"
        alice #$> ("/_get chat @3 count=100", chat, chatFeatures <> [(1, "10"), (0, "11")])
        alice #$> ("/_get chat @2 count=100", chat, [(1, "chat banner"), (1, "3"), (0, "4"), (1, "5"), (0, "6")])

        -- set ttl for chat @3, only chat @3 is affected since global ttl is disabled
        alice #$> ("/_ttl 1 @3 1", id, "ok")
        alice #$> ("/ttl @cath", id, "old messages are set to be deleted after: 1 second(s)")
        threadDelay 3000000
        alice #$> ("/_get chat @3 count=100", chat, [(1, "chat banner")])
        alice #$> ("/_get chat @2 count=100", chat, [(1, "chat banner"), (1, "3"), (0, "4"), (1, "5"), (0, "6")])
        bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "1"), (1, "2"), (0, "3"), (1, "4"), (0, "5"), (1, "6")])

        -- set ttl to never expire again
        alice #$> ("/ttl @cath none", id, "ok")
        alice #> "@cath 12"
        cath <# "alice> 12"
        cath #> "@alice 13"
        alice <# "cath> 13"
        threadDelay 3000000
        alice #$> ("/_get chat @3 count=100", chat, [(1, "chat banner"), (1, "12"), (0, "13")])
        alice #$> ("/_get chat @2 count=100", chat, [(1, "chat banner"), (1, "3"), (0, "4"), (1, "5"), (0, "6")])
        bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "1"), (1, "2"), (0, "3"), (1, "4"), (0, "5"), (1, "6")])

        -- set ttl back to default
        alice #$> ("/ttl @cath default", id, "ok")
        alice #$> ("/ttl @cath", id, "old messages are set to delete according to default user config")
        alice #$> ("/_ttl 1 2", id, "ok")
        alice #$> ("/_get chat @3 count=100", chat, [(1, "chat banner")])
        alice #$> ("/_get chat @2 count=100", chat, [(1, "chat banner")])

        alice #$> ("/ttl @cath day", id, "ok")
        alice #$> ("/ttl @cath", id, "old messages are set to be deleted after: one day")
        alice #$> ("/ttl @cath week", id, "ok")
        alice #$> ("/ttl @cath", id, "old messages are set to be deleted after: one week")
        alice #$> ("/ttl @cath month", id, "ok")
        alice #$> ("/ttl @cath", id, "old messages are set to be deleted after: one month")
        alice #$> ("/ttl @cath year", id, "ok")
        alice #$> ("/ttl @cath", id, "old messages are set to be deleted after: one year")

testAppSettings :: HasCallStack => TestParams -> IO ()
testAppSettings ps =
  withNewTestChat ps "alice" aliceProfile $ \alice -> do
    let settings = T.unpack . safeDecodeUtf8 . LB.toStrict $ J.encode defaultAppSettings
        settingsApp = T.unpack . safeDecodeUtf8 . LB.toStrict $ J.encode defaultAppSettings {AS.webrtcICEServers = Just ["non-default.value.com"]}
    -- app-provided defaults
    alice ##> ("/_get app settings " <> settingsApp)
    alice <## ("app settings: " <> settingsApp)
    -- parser defaults fallback
    alice ##> "/_get app settings"
    alice <## ("app settings: " <> settings)
    -- store
    alice ##> ("/_save app settings " <> settingsApp)
    alice <## "ok"
    -- read back
    alice ##> "/_get app settings"
    alice <## ("app settings: " <> settingsApp)

#if !defined(dbPostgres)
testNameCompletionTimeLimit :: HasCallStack => TestParams -> IO ()
testNameCompletionTimeLimit ps =
  withNewTestChat ps "alice" aliceProfile $ \alice@TestCC {chatController = ChatController {chatStore}} ->
    withCCUser alice $ \user -> do
      let complete = updateTermState (Just user) chatStore "" False 80 (TabKey, mempty) mkTermState {inputString = "@a"}
      holdDuring (withCCTransaction alice . const) (timeout 100000 $ void complete) `shouldReturn` Nothing
#endif

testSwitchContact :: HasCallStack => TestParams -> IO ()
testSwitchContact =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice #$> ("/switch bob", id, "switch started")
      bob <## "alice started changing address for you"
      alice <## "bob: you started changing address"
      bob <## "alice changed address for you"
      alice <## "bob: you changed address"
      threadDelay 100000
      (alice ##> "/_get chat @2 count=100" >> chat <$> getTermLine alice) `shouldEventuallyReturn` (chatFeatures <> [(1, "started changing address..."), (1, "you changed address")])
      (bob ##> "/_get chat @2 count=100" >> chat <$> getTermLine bob) `shouldEventuallyReturn` (chatFeatures <> [(0, "started changing address for you..."), (0, "changed address for you")])
      alice <##> bob

testAbortSwitchContact :: HasCallStack => TestParams -> IO ()
testAbortSwitchContact ps = do
  withNewTestChatCfg ps testCfgVPrev "alice" aliceProfile $ \alice -> do
    withNewTestChat ps "bob" bobProfile $ \bob -> do
      connectUsers alice bob
    alice #$> ("/switch bob", id, "switch started")
    alice <## "bob: you started changing address"
    -- repeat switch is prohibited
    alice ##> "/switch bob"
    alice <## "error: command is prohibited, switchConnectionAsync: already switching"
    -- stop switch
    alice #$> ("/abort switch bob", id, "switch aborted")
    -- repeat switch stop is prohibited
    alice ##> "/abort switch bob"
    alice <## "error: command is prohibited, abortConnectionSwitch: not allowed"
    withTestChat ps "bob" $ \bob -> do
      bob <### ["subscribed 1 connections on server localhost", "alice started changing address for you"]
      -- alice changes address again
      alice #$> ("/switch bob", id, "switch started")
      alice <## "bob: you started changing address"
      bob <## "alice started changing address for you"
      bob <## "alice changed address for you"
      alice <## "bob: you changed address"
      threadDelay 100000
      (alice ##> "/_get chat @2 count=100" >> chat <$> getTermLine alice) `shouldEventuallyReturn` (chatFeatures <> [(1, "started changing address..."), (1, "started changing address..."), (1, "you changed address")])
      (bob ##> "/_get chat @2 count=100" >> chat <$> getTermLine bob) `shouldEventuallyReturn` (chatFeatures <> [(0, "started changing address for you..."), (0, "started changing address for you..."), (0, "changed address for you")])
      alice <##> bob

testSwitchGroupMember :: HasCallStack => TestParams -> IO ()
testSwitchGroupMember =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      createGroup2 "team" alice bob
      alice #$> ("/switch #team bob", id, "switch started")
      bob <## "#team: alice started changing address for you"
      alice <## "#team: you started changing address for bob"
      bob <## "#team: alice changed address for you"
      alice <## "#team: you changed address for bob"
      threadDelay 100000
      (alice ##> "/_get chat #1 count=100" >> chat <$> getTermLine alice) `shouldEventuallyReturn` (sndGroupFeatures <> [(0, "connected"), (1, "started changing address for bob..."), (1, "you changed address for bob")])
      (bob ##> "/_get chat #1 count=100" >> chat <$> getTermLine bob) `shouldEventuallyReturn` (groupFeatures <> [(0, "connected"), (0, "started changing address for you..."), (0, "changed address for you")])
      alice #> "#team hey"
      bob <# "#team alice> hey"
      bob #> "#team hi"
      alice <# "#team bob> hi"

testAbortSwitchGroupMember :: HasCallStack => TestParams -> IO ()
testAbortSwitchGroupMember ps = do
  withNewTestChatCfg ps testCfgVPrev "alice" aliceProfile $ \alice -> do
    withNewTestChat ps "bob" bobProfile $ \bob -> do
      createGroup2 "team" alice bob
    alice #$> ("/switch #team bob", id, "switch started")
    alice <## "#team: you started changing address for bob"
    -- repeat switch is prohibited
    alice ##> "/switch #team bob"
    alice <## "error: command is prohibited, switchConnectionAsync: already switching"
    -- stop switch
    alice #$> ("/abort switch #team bob", id, "switch aborted")
    -- repeat switch stop is prohibited
    alice ##> "/abort switch #team bob"
    alice <## "error: command is prohibited, abortConnectionSwitch: not allowed"
    withTestChat ps "bob" $ \bob -> do
      bob <### ["subscribed 2 connections on server localhost", "#team: alice started changing address for you"]
      -- alice changes address again
      alice #$> ("/switch #team bob", id, "switch started")
      alice <## "#team: you started changing address for bob"
      bob <## "#team: alice started changing address for you"
      bob <## "#team: alice changed address for you"
      alice <## "#team: you changed address for bob"
      threadDelay 100000
      (alice ##> "/_get chat #1 count=100" >> chat <$> getTermLine alice) `shouldEventuallyReturn` (sndGroupFeatures <> [(0, "connected"), (1, "started changing address for bob..."), (1, "started changing address for bob..."), (1, "you changed address for bob")])
      (bob ##> "/_get chat #1 count=100" >> chat <$> getTermLine bob) `shouldEventuallyReturn` (groupFeatures <> [(0, "connected"), (0, "started changing address for you..."), (0, "started changing address for you..."), (0, "changed address for you")])
      alice #> "#team hey"
      bob <# "#team alice> hey"
      bob #> "#team hi"
      alice <# "#team bob> hi"

testMarkContactVerified :: HasCallStack => TestParams -> IO ()
testMarkContactVerified =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    alice ##> "/i bob"
    bobInfo alice False
    alice ##> "/code bob"
    bCode <- getTermLine alice
    bob ##> "/code alice"
    aCode <- getTermLine bob
    bCode `shouldBe` aCode
    alice ##> "/verify bob 123"
    alice <##. "connection not verified, current code is "
    alice ##> ("/verify bob " <> aCode)
    alice <## "connection verified"
    alice ##> "/i bob"
    bobInfo alice True
    alice ##> "/verify bob"
    alice <##. "connection not verified, current code is "
    alice ##> "/i bob"
    bobInfo alice False
  where
    bobInfo :: HasCallStack => TestCC -> Bool -> IO ()
    bobInfo alice verified = do
      alice <## "contact ID: 2"
      alice <## "receiving messages via: localhost"
      alice <## "sending messages via: localhost"
      alice <## "you've shared main profile with this contact"
      alice <## connVerified
      alice <## "quantum resistant end-to-end encryption"
      alice <## currentChatVRangeInfo
      where
        connVerified
          | verified = "connection verified"
          | otherwise = "connection not verified, use /code command to see security code"

testMarkGroupMemberVerified :: HasCallStack => TestParams -> IO ()
testMarkGroupMemberVerified =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    createGroup2 "team" alice bob
    alice ##> "/i #team bob"
    bobInfo alice False
    alice ##> "/code #team bob"
    bCode <- getTermLine alice
    bob ##> "/code #team alice"
    aCode <- getTermLine bob
    bCode `shouldBe` aCode
    alice ##> "/verify #team bob 123"
    alice <##. "connection not verified, current code is "
    alice ##> ("/verify #team bob " <> aCode)
    alice <## "connection verified"
    alice ##> "/i #team bob"
    bobInfo alice True
    alice ##> "/verify #team bob"
    alice <##. "connection not verified, current code is "
    alice ##> "/i #team bob"
    bobInfo alice False
  where
    bobInfo :: HasCallStack => TestCC -> Bool -> IO ()
    bobInfo alice verified = do
      alice <## "group ID: 1"
      alice <## "member ID: 2"
      alice <## "receiving messages via: localhost"
      alice <## "sending messages via: localhost"
      alice <## connVerified
      alice <## currentChatVRangeInfo
      where
        connVerified
          | verified = "connection verified"
          | otherwise = "connection not verified, use /code command to see security code"

#if !defined(dbPostgres)
testMsgDecryptError :: HasCallStack => TestParams -> IO ()
testMsgDecryptError ps =
  withNewTestChat ps "alice" aliceProfile $ \alice -> do
    withNewTestChat ps "bob" bobProfile $ \bob -> do
      connectUsers alice bob
      alice #> "@bob hi"
      bob <# "alice> hi"
      bob #> "@alice hey"
      alice <# "bob> hey"
    setupDesynchronizedRatchet ps alice
    withTestChat ps "bob" $ \bob -> do
      bob <## "subscribed 1 connections on server localhost"
      alice #> "@bob hello again"
      bob <# "alice> skipped message ID 7..9"
      bob <# "alice> hello again"
      bob #> "@alice received!"
      alice <# "bob> received!"

setupDesynchronizedRatchet :: HasCallStack => TestParams -> TestCC -> IO ()
setupDesynchronizedRatchet ps alice = do
  alice ##> "/set receipts all off"
  alice <## "ok"
  copyDb "bob" "bob_old"
  withTestChat ps "bob" $ \bob -> do
    bob <## "subscribed 1 connections on server localhost"
    alice #> "@bob 1"
    bob <# "alice> 1"
    bob #> "@alice 2"
    alice <# "bob> 2"
    alice #> "@bob 3"
    bob <# "alice> 3"
    bob #> "@alice 4"
    alice <# "bob> 4"
    threadDelay 500000
  withTestChat ps "bob_old" $ \bob -> do
    bob <## "subscribed 1 connections on server localhost"
    bob ##> "/sync alice"
    bob <## "error: command is prohibited, synchronizeRatchet: not allowed"
    alice #> "@bob 1"
    bob <## "alice: decryption error (connection out of sync), synchronization required"
    bob <## "use /sync alice to synchronize"
    alice #> "@bob 2"
    alice #> "@bob 3"
    (bob </)
    (bob ##> "/tail @alice 1" >> dropTime <$> getTermLine bob) `shouldEventuallyReturn` "alice> decryption error, possibly due to the device change (header, 3 messages)"
    bob ##> "@alice 1"
    bob <## "error: command is prohibited, sendMessagesB: send prohibited"
    (alice </)
  where
    tmp = tmpPath ps
    copyDb from to = do
      copyFile (tmp </> (from <> chatSuffix)) (tmp </> (to <> chatSuffix))
      copyFile (tmp </> (from <> agentSuffix)) (tmp </> (to <> agentSuffix))

testSyncRatchet :: HasCallStack => TestParams -> IO ()
testSyncRatchet ps =
  withNewTestChat ps "alice" aliceProfile $ \alice -> do
    withNewTestChat ps "bob" bobProfile $ \bob -> do
      connectUsers alice bob
      alice #> "@bob hi"
      bob <# "alice> hi"
      bob #> "@alice hey"
      alice <# "bob> hey"
    setupDesynchronizedRatchet ps alice
    withTestChat ps "bob_old" $ \bob -> do
      bob <## "subscribed 1 connections on server localhost"
      bob ##> "/sync alice"
      bob <## "connection synchronization started"
      alice <## "bob: connection synchronization agreed"
      bob <## "alice: connection synchronization agreed"
      alice <## "bob: connection synchronized"
      bob <## "alice: connection synchronized"

      threadDelay 100000
      (bob ##> "/_get chat @2 count=3" >> chat <$> getTermLine bob) `shouldEventuallyReturn` [(1, "connection synchronization started"), (0, "connection synchronization agreed"), (0, "connection synchronized")]
      (alice ##> "/_get chat @2 count=2" >> chat <$> getTermLine alice) `shouldEventuallyReturn` [(0, "connection synchronization agreed"), (0, "connection synchronized")]

      alice #> "@bob hello again"
      bob <# "alice> hello again"
      bob #> "@alice received!"
      alice <# "bob> received!"

testSyncRatchetCodeReset :: HasCallStack => TestParams -> IO ()
testSyncRatchetCodeReset ps =
  withNewTestChat ps "alice" aliceProfile $ \alice -> do
    withNewTestChat ps "bob" bobProfile $ \bob -> do
      connectUsers alice bob
      alice #> "@bob hi"
      bob <# "alice> hi"
      bob #> "@alice hey"
      alice <# "bob> hey"
      -- connection not verified
      bob ##> "/i alice"
      aliceInfo bob False
      -- verify connection
      alice ##> "/code bob"
      bCode <- getTermLine alice
      bob ##> ("/verify alice " <> bCode)
      bob <## "connection verified"
      -- connection verified
      bob ##> "/i alice"
      aliceInfo bob True
    setupDesynchronizedRatchet ps alice
    withTestChat ps "bob_old" $ \bob -> do
      bob <## "subscribed 1 connections on server localhost"
      bob ##> "/sync alice"
      bob <## "connection synchronization started"
      alice <## "bob: connection synchronization agreed"
      bob <## "alice: connection synchronization agreed"
      bob <## "alice: security code changed"
      alice <## "bob: connection synchronized"
      bob <## "alice: connection synchronized"

      threadDelay 100000
      (bob ##> "/_get chat @2 count=4" >> chat <$> getTermLine bob) `shouldEventuallyReturn` [(1, "connection synchronization started"), (0, "connection synchronization agreed"), (0, "security code changed"), (0, "connection synchronized")]
      (alice ##> "/_get chat @2 count=2" >> chat <$> getTermLine alice) `shouldEventuallyReturn` [(0, "connection synchronization agreed"), (0, "connection synchronized")]

      -- connection not verified
      bob ##> "/i alice"
      aliceInfo bob False

      alice #> "@bob hello again"
      bob <# "alice> hello again"
      bob #> "@alice received!"
      alice <# "bob> received!"
  where
    aliceInfo :: HasCallStack => TestCC -> Bool -> IO ()
    aliceInfo bob verified = do
      bob <## "contact ID: 2"
      bob <## "receiving messages via: localhost"
      bob <## "sending messages via: localhost"
      bob <## "you've shared main profile with this contact"
      bob <## connVerified
      bob <## "quantum resistant end-to-end encryption"
      bob <## currentChatVRangeInfo
      where
        connVerified
          | verified = "connection verified"
          | otherwise = "connection not verified, use /code command to see security code"
#endif

testSetMessageReactions :: HasCallStack => TestParams -> IO ()
testSetMessageReactions =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice #> "@bob hi"
      bob <# "alice> hi"
      bob ##> "+1 alice hi"
      bob <## "added 👍"
      alice <# "bob> >> hi"
      alice <## "    + 👍"
      bob ##> "+1 alice hi"
      bob <## "bad chat command: reaction already added"
      bob ##> "+^ alice hi"
      bob <## "added 🚀"
      alice <# "bob> >> hi"
      alice <## "    + 🚀"
      alice ##> "/tail @bob 1"
      alice <# "@bob hi"
      alice <## "      👍 1 🚀 1"
      bob ##> "/tail @alice 1"
      bob <# "alice> hi"
      bob <## "      👍 1 🚀 1"
      alice ##> "+1 bob hi"
      alice <## "added 👍"
      bob <# "alice> > hi"
      bob <## "    + 👍"
      alice ##> "/tail @bob 1"
      alice <# "@bob hi"
      alice <## "      👍 2 🚀 1"
      bob ##> "/tail @alice 1"
      bob <# "alice> hi"
      bob <## "      👍 2 🚀 1"
      bob ##> "-1 alice hi"
      bob <## "removed 👍"
      alice <# "bob> >> hi"
      alice <## "    - 👍"
      bob ##> "-^ alice hi"
      bob <## "removed 🚀"
      alice <# "bob> >> hi"
      alice <## "    - 🚀"
      alice ##> "/tail @bob 1"
      alice <# "@bob hi"
      alice <## "      👍 1"
      bob ##> "/tail @alice 1"
      bob <# "alice> hi"
      bob <## "      👍 1"

testSendDeliveryReceipts :: HasCallStack => TestParams -> IO ()
testSendDeliveryReceipts ps =
  withNewTestChatCfg ps cfg "alice" aliceProfile $ \alice -> do
    withNewTestChatCfg ps cfg "bob" bobProfile $ \bob -> do
      connectUsers alice bob

      alice #> "@bob hi"
      bob <# "alice> hi"
      alice ⩗ "@bob hi"

      bob #> "@alice hey"
      alice <# "bob> hey"
      bob ⩗ "@alice hey"
  where
    cfg = testCfg {showReceipts = True}

testConfigureDeliveryReceipts :: HasCallStack => TestParams -> IO ()
testConfigureDeliveryReceipts ps =
  withNewTestChatCfg ps cfg "alice" aliceProfile $ \alice -> do
    withNewTestChatCfg ps cfg "bob" bobProfile $ \bob -> do
      withNewTestChatCfg ps cfg "cath" cathProfile $ \cath -> do
        connectUsers alice bob
        connectUsers alice cath

        -- for new users receipts are enabled by default
        receipt bob alice "1"
        receipt cath alice "2"

        -- configure receipts in all chats
        alice ##> "/set receipts all off"
        alice <## "ok"
        noReceipt bob alice "3"
        noReceipt cath alice "4"

        -- configure receipts for user contacts
        alice ##> "/_set receipts contacts 1 on"
        alice <## "ok"
        receipt bob alice "5"
        receipt cath alice "6"

        -- configure receipts for user contacts (terminal api)
        alice ##> "/set receipts contacts off"
        alice <## "ok"
        noReceipt bob alice "7"
        noReceipt cath alice "8"

        -- configure receipts for contact
        alice ##> "/receipts @bob on"
        alice <## "ok"
        receipt bob alice "9"
        noReceipt cath alice "10"

        -- configure receipts for user contacts (don't clear overrides)
        alice ##> "/_set receipts contacts 1 off"
        alice <## "ok"
        receipt bob alice "11"
        noReceipt cath alice "12"

        alice ##> "/_set receipts contacts 1 off clear_overrides=off"
        alice <## "ok"
        receipt bob alice "13"
        noReceipt cath alice "14"

        -- configure receipts for user contacts (clear overrides)
        alice ##> "/set receipts contacts off clear_overrides=on"
        alice <## "ok"
        noReceipt bob alice "15"
        noReceipt cath alice "16"

        -- configure receipts for contact, reset to default
        alice ##> "/receipts @bob on"
        alice <## "ok"
        receipt bob alice "17"
        noReceipt cath alice "18"

        alice ##> "/receipts @bob default"
        alice <## "ok"
        noReceipt bob alice "19"
        noReceipt cath alice "20"
  where
    cfg = testCfg {showReceipts = True}
    receipt cc1 cc2 msg = do
      name1 <- userName cc1
      name2 <- userName cc2
      cc1 #> ("@" <> name2 <> " " <> msg)
      cc2 <# (name1 <> "> " <> msg)
      cc1 ⩗ ("@" <> name2 <> " " <> msg)
    noReceipt cc1 cc2 msg = do
      name1 <- userName cc1
      name2 <- userName cc2
      cc1 #> ("@" <> name2 <> " " <> msg)
      cc2 <# (name1 <> "> " <> msg)
      cc1 <// 50000

testClearReceiptOverridesOfProfile :: HasCallStack => TestParams -> IO ()
testClearReceiptOverridesOfProfile =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
      createGroup2 "team" alice bob
      alice ##> "/receipts @bob on"
      alice <## "ok"
      alice ##> "/receipts #team on"
      alice <## "ok"
      alice ##> "/create user alisa"
      showActiveUser alice "alisa"
      createGroup2 "club" alice cath
      alice ##> "/receipts @cath on"
      alice <## "ok"
      alice ##> "/receipts #club on"
      alice <## "ok"
      alice ##> "/_set receipts contacts 1 on clear_overrides=on"
      alice <## "ok"
      alice ##> "/_set receipts groups 1 on clear_overrides=on"
      alice <## "ok"
      overrideUserIds alice `shouldReturn` ([[2]], [[2]])
  where
    overrideUserIds :: TestCC -> IO ([[Int]], [[Int]])
    overrideUserIds cc =
      withCCTransaction cc $ \db ->
        (,)
          <$> DB.query_ db "SELECT user_id FROM contacts WHERE send_rcpts IS NOT NULL"
          <*> DB.query_ db "SELECT user_id FROM groups WHERE send_rcpts IS NOT NULL"

testConnInvChatVRange :: HasCallStack => VersionRangeChat -> VersionRangeChat -> TestParams -> IO ()
testConnInvChatVRange ct1VRange ct2VRange ps =
  withNewTestChatCfg ps testCfg {chatVRange = ct1VRange} "alice" aliceProfile $ \alice -> do
    withNewTestChatCfg ps testCfg {chatVRange = ct2VRange} "bob" bobProfile $ \bob -> do
      connectUsers alice bob

      alice ##> "/i bob"
      contactInfoChatVRange alice ct2VRange

      bob ##> "/i alice"
      contactInfoChatVRange bob ct1VRange

testConnReqChatVRange :: HasCallStack => VersionRangeChat -> VersionRangeChat -> TestParams -> IO ()
testConnReqChatVRange ct1VRange ct2VRange ps =
  withNewTestChatCfg ps testCfg {chatVRange = ct1VRange} "alice" aliceProfile $ \alice -> do
    withNewTestChatCfg ps testCfg {chatVRange = ct2VRange} "bob" bobProfile $ \bob -> do
      alice ##> "/ad"
      cLink <- getContactLink alice True
      bob ##> ("/c " <> cLink)
      alice <#? bob
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob): contact is connected")

      alice ##> "/i bob"
      contactInfoChatVRange alice ct2VRange

      bob ##> "/i alice"
      contactInfoChatVRange bob ct1VRange

testUpdatePeerChatVRange :: HasCallStack => TestParams -> IO ()
testUpdatePeerChatVRange ps =
  withNewTestChat ps "alice" aliceProfile $ \alice -> do
    withNewTestChatCfg ps cfg11 "bob" bobProfile $ \bob -> do
      connectUsers alice bob

      alice ##> "/i bob"
      contactInfoChatVRange alice vr11

      bob ##> "/i alice"
      contactInfoChatVRange bob supportedChatVRange

    withTestChat ps "bob" $ \bob -> do
      bob <## "subscribed 1 connections on server localhost"

      bob #> "@alice hello 1"
      alice <# "bob> hello 1"

      alice ##> "/i bob"
      contactInfoChatVRange alice supportedChatVRange

      bob ##> "/i alice"
      contactInfoChatVRange bob supportedChatVRange

    withTestChatCfg ps cfg11 "bob" $ \bob -> do
      bob <## "subscribed 1 connections on server localhost"

      bob #> "@alice hello 2"
      alice <# "bob> hello 2"

      alice ##> "/i bob"
      contactInfoChatVRange alice vr11

      bob ##> "/i alice"
      contactInfoChatVRange bob supportedChatVRange
  where
    cfg11 = testCfg {chatVRange = vr11} :: ChatConfig

vr11 :: VersionRangeChat
vr11 = mkVersionRange (VersionChat 9) (VersionChat 9)

contactInfoChatVRange :: TestCC -> VersionRangeChat -> IO ()
contactInfoChatVRange cc vr = do
  cc <## "contact ID: 2"
  cc <## "receiving messages via: localhost"
  cc <## "sending messages via: localhost"
  cc <## "you've shared main profile with this contact"
  cc <## "connection not verified, use /code command to see security code"
  cc <## "quantum resistant end-to-end encryption"
  cc <## ("peer chat protocol version range: " <> vRangeStr vr)

testLinkContentFilter :: HasCallStack => TestParams -> IO ()
testLinkContentFilter =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob

      alice ##> "/c"
      simplexLink <- getInvitation alice

      let linkPreview = "{\"msgContent\": {\"type\": \"link\", \"text\": \"https://simplex.chat\", \"preview\": {\"uri\": \"https://simplex.chat\", \"title\": \"SimpleX Chat\", \"description\": \"SimpleX Chat\", \"image\": \"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\"}}}"
      alice ##> ("/_send @2 json [" <> linkPreview <> "]")
      alice <# "@bob https://simplex.chat"
      bob <# "alice> https://simplex.chat"

      alice #> "@bob check out https://example.com"
      bob <# "alice> check out https://example.com"

      bob #> "@alice visit http://test.org"
      alice <# "bob> visit http://test.org"

      alice #> ("@bob " <> simplexLink)
      bob <#. "alice> https://simplex.chat/invitation#"

      bob #> "@alice [click here](https://link.example.com)"
      alice <# "bob> [click here](https://link.example.com)"

      alice #> "@bob visit example.com for info"
      bob <# "alice> visit example.com for info"

      bob #> "@alice donate bc1q2gy6f02nn6vvcxs0pnu29tpnpyz0qf66505d4u"
      alice <# "bob> donate bc1q2gy6f02nn6vvcxs0pnu29tpnpyz0qf66505d4u"

      alice #> "@bob hello, no links here"
      bob <# "alice> hello, no links here"

      alice ##> "/_get content types @2"
      alice <## "Chat content types: link, text"
      alice #$> ("/_get chat @2 content=link count=100", chat, [(1, "https://simplex.chat"), (1, "check out https://example.com"), (0, "visit http://test.org"), (1, simplexLink), (0, "[click here](https://link.example.com)"), (1, "visit example.com for info")])

      bob ##> "/_get content types @2"
      bob <## "Chat content types: link, text"
      bob #$> ("/_get chat @2 content=link count=100", chat, [(0, "https://simplex.chat"), (0, "check out https://example.com"), (1, "visit http://test.org"), (0, simplexLink), (1, "[click here](https://link.example.com)"), (0, "visit example.com for info")])
