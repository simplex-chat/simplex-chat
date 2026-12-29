{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

module ChatTests.ChatRelays where

import ChatClient
import ChatTests.DBUtils
import ChatTests.Groups (memberJoinChannel, memberJoinChannel', prepareChannel, prepareChannel', prepareChannel1Relay, prepareChannel2Relays, sendRelaysEvent, setupRelay)
import ChatTests.Profiles (addTestBadge, futureDate, issueTestBadge, testBadgeKeys)
import ChatTests.Utils
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (atomically, modifyTVar', newEmptyTMVarIO, newTQueueIO, newTVarIO, readTVarIO)
import Control.Exception (evaluate)
import Control.Monad (forM, forM_)
import Control.Monad.Except (runExceptT)
import Control.Monad.Reader (runReaderT)
import qualified Data.Aeson as J
import qualified Data.Aeson.KeyMap as JM
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.Int (Int64)
import Data.List (find, intercalate, isInfixOf, isPrefixOf, sort)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import qualified Options.Applicative as O
import ProtocolTests (testGroupProfile)
import Simplex.Chat.Controller (ChatCommand (APIGroupInfo, APIReportPublicGroup, APIUpdateGroupProfile), ChatConfig (..), ChatError (ChatError), ChatErrorType (CECommandError), ChatEvent (CEvtCustomChatEvent, CEvtGroupRelayUpdated, CEvtPublicGroupReportUpdated), ChatHooks (..), ChatResponse (CRGroupInfo, CRGroupUpdated), defaultChatHooks, withStore)
import Simplex.Chat.Core (relayChatHooks, runRelayOperatorsCommands, runRelayOperatorsGroupOption, sendChatCmd)
import Simplex.Chat.Library.Internal (chatStoreCxt, sendRelayNotice)
import Simplex.Chat.Markdown (Format (Command), FormattedText (FormattedText), parseMaybeMarkdownList)
import Simplex.Chat.Options (ChatOpts (coreOptions, markRead), CoreChatOpts (relayOperatorsGroup), RelayOperatorsGroupOption (..), chatOptsP)
import Simplex.Chat.Protocol (ChatMsgEvent (XGrpRelayReport), ChatRelayNotice (CRNUnknown), LinkOwnerSig, MsgChatLink (..), MsgContent (..), ReportReason (..))
import Simplex.Chat.Store.Shared (getGroupInfoKeys)
import Simplex.Chat.Types (B64UrlByteString (..), ConnLinkContact, GroupInfo (GroupInfo, groupProfile), GroupMemberAdmission (..), GroupProfile (..), MemberCriteria (..), Profile, ShortLinkContact)
import Simplex.Chat.Types.Preferences (ChatBotCommand (CBCCommand), commands_)
import Simplex.Chat.Types.Shared (GroupMemberRole (..))
import Simplex.Chat.Controller (CorsOrigin (..))
import Simplex.Chat.Web (WebChannelPreview (..), WebMessage (..), extractOrigin, publicGroupIdFileName, removeStaleFiles, writeCorsConfig)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.BBS (bbsKeyGen)
import Simplex.Messaging.Encoding.String (StrEncoding (..))
import Simplex.Messaging.Util (decodeJSON)
import qualified Data.Set as S
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory)
import System.FilePath (takeExtension, (</>))
import Test.Hspec hiding (it)

chatRelayTests :: SpecWith TestParams
chatRelayTests = do
  describe "configure chat relays" $ do
    it "get and set chat relays" testGetSetChatRelays
    it "re-add soft-deleted relay by same address" testReAddRelaySameAddress
    it "re-add soft-deleted relay by same name" testReAddRelaySameName
    it "test chat relay" testChatRelayTest
    it "relay profile updated in address" testRelayProfileUpdateInAddress
  describe "relay capabilities" $ do
    it "relay sends webDomain in capabilities" testRelayWebCapabilities
  describe "web preview" $ do
    it "render messages and members" testWebPreviewRender
    it "incremental render adds new messages" testWebPreviewIncremental
    it "edited and deleted messages" testWebPreviewEditedDeleted
    it "reactions in rendered messages" testWebPreviewReactions
    it "non-public group produces no file" testWebPreviewNonPublic
    it "multiple channels produce multiple files" testWebPreviewMultipleChannels
    it "channel deletion removes preview file" testWebPreviewChannelDeleted
    it "removeStaleFiles preserves non-base64url files" testWebPreviewStaleCleanup
    it "generate CORS config" testWebPreviewCors
    it "extractOrigin strips path from URL" testExtractOrigin
  describe "share channel card" $ do
    it "share channel card in direct chat" testShareChannelDirect
    it "share channel card in group" testShareChannelGroup
    it "share channel card in channel" testShareChannelChannel
  describe "channel badges" $ do
    it "subscriber and owner see each other's badges forwarded by the relay" testChannelMemberBadges
  describe "public group reports" $ do
    it "report recorded by each relay, with statuses" testReportToRelays
    it "report again after the interval without a receipt" testReportAgain
    it "relay accepts one report from a member in the interval" testRelayReportInterval
    it "commands in report fields are replaced, report text has up to 8 lines" testReportFields
    it "public group report recorded for the apps" testPublicGroupReportFixture
    it "report posted to the operators' group once per reason, with every field" testReportPosted
    it "relays of one operators' group post a report once, in their order" testReportPostedInOrder
    it "relay pending review or removed with a notice records a report and does not post it" testReportNotPosted
  describe "relay operators group" $ do
    it "operators' group options require --relay" testOperatorsGroupOptions
    it "first member via the link becomes owner, later members wait for review" testOperatorsGroupFirstOwner
    it "owner's change of the command menu and of member review is restored" testOperatorsGroupProfileRestored
    it "member via another group link gets the role of that link" testOperatorsGroupOtherLink
    it "relay keeps its group, joins it, and deletes it as member and as owner" testOperatorsGroupJoinDelete
    it "relay given a channel link joins no operators' group" testOperatorsGroupJoinChannelLink
    it "relay removed from its group joins another, then deletes it" testOperatorsGroupAfterRemoval
    it "commands reach the relays of the channel, with the link in each form" testOperatorsCommands
    it "suspended delivery: owners get notices, posts and history are not delivered" testOperatorsSuspendDelivery
    it "suspended delivery: an owner of the previous version gets the notice after an update, at the next post" testOperatorsSuspendOwnerUpdated
    it "suspended delivery: posts received while suspended are left out of history, later edits and the web page; edits while suspended are not applied" testOperatorsSuspendedPostsNotInHistory
    it "suspended delivery: owners' deletions are delivered, except of posts received while suspended; edits and profile changes are held" testOperatorsSuspendedDeletions
    it "leave, allow and delete a channel" testOperatorsLeaveDelete
    it "invitations refused after leave and accepted after allow" testOperatorsLeaveAllow
    it "relay notices recorded for the apps" testRelayNoticesFixture

-- A channel owner and a subscriber each hold a supporter badge; their member profiles only reach
-- each other forwarded by the relay. Both sides should still see the other's active badge.
testChannelMemberBadges :: HasCallStack => TestParams -> IO ()
testChannelMemberBadges ps = do
  Right (pk, sk) <- bbsKeyGen
  let cfg = testCfg {badgePublicKeys = testBadgeKeys pk}
  withNewTestChatCfgOpts ps cfg testOpts "alice" aliceProfile $ \alice ->
    withNewTestChatCfgOpts ps cfg relayTestOpts "bob" bobProfile $ \bob ->
      withNewTestChatCfgOpts ps cfg testOpts "cath" cathProfile $ \cath -> do
        addTestBadge alice =<< issueTestBadge sk futureDate
        addTestBadge cath =<< issueTestBadge sk futureDate
        (shortLink, fullLink) <- prepareChannel1Relay "team" alice bob
        memberJoinChannel "team" [bob] [alice] shortLink fullLink cath
        -- a channel message lets the relay-forwarded member profiles settle on both sides
        alice #> "#team hi"
        bob <# "#team> hi"
        cath <# "#team> hi [>>]"
        threadDelay 1000000
        -- owner and subscriber are connected only via the relay, so /i shows the badge then "member not connected" for both
        alice ##> "/i #team cath"
        alice <## "group ID: 1"
        alice <##. "member ID: "
        alice <## "supporter badge - active"
        alice <## "expires 2100-01-01"
        alice <## "member not connected"
        cath ##> "/i #team alice"
        cath <## "group ID: 1"
        cath <##. "member ID: "
        cath <## "supporter badge - active"
        cath <## "expires 2100-01-01"
        cath <## "member not connected"

testReportToRelays :: HasCallStack => TestParams -> IO ()
testReportToRelays ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps relayTestOpts "bob" bobProfile $ \bob ->
      withNewTestChatOpts ps relayTestOpts "cath" cathProfile $ \cath ->
        withNewTestChat ps "dan" danProfile $ \dan -> do
          (shortLink, fullLink) <- prepareChannel2Relays "news" alice bob cath
          memberJoinChannel "news" [bob, cath] [alice] shortLink fullLink dan
          mapM_ createCCNoteFolder [bob, cath]
          bob ##> "/set receipts groups off"
          bob <## "ok"
          dan ##> ("/_report public group #1 spam " <> replicate 301 'a')
          dan <## "bad chat command: report text is longer than 300 characters"
          sendChatCmd (chatController dan) (APIReportPublicGroup 1 RRSpam $ T.intercalate "\n" $ replicate 9 "line") >>= \case
            Left (ChatError (CECommandError e)) -> e `shouldBe` "report text has more than 8 lines"
            r -> expectationFailure $ "unexpected response: " <> show r
          dan ##> "/_report public group #1 profile test report"
          dan <## "bad chat command: unsupported report reason"
          alice ##> "/_report public group #1 spam test report"
          alice <## "bad chat command: only channel subscribers can report a channel"
          dan ##> "/_get public group report #1"
          dan <## "#news: no report"
          dan ##> "/_report public group #1 spam test report"
          dan <## "#news: report spam: test report"
          dan <## "relays: new, new"
          concurrentlyN_
            [ relayRecordsReport bob shortLink "Spam: test report" "spam: test report" "dan",
              relayRecordsReport cath shortLink "Spam: test report" "spam: test report" "dan"
            ]
          reportStatuses dan `shouldEventuallyReturn` [["snd_rcvd ok complete"], ["snd_rcvd ok complete"]]
          dan ##> "/_get public group report #1"
          dan <## "#news: report spam: test report"
          dan <## "relays: received, received"
          dan ##> "/_report public group #1 other again"
          dan <## "bad chat command: already reported"
          notesCount bob `shouldReturn` [[1]]
          notesCount cath `shouldReturn` [[1]]
          alice #> "#news hi"
          [bob, cath] *<# "#news> hi"
          dan <# "#news> hi [>>]"
          postReceipts alice `shouldEventuallyReturn` [("bob", "snd_sent"), ("cath", "snd_rcvd ok")]
          threadDelay 1000000
          postReceipts alice `shouldReturn` [("bob", "snd_sent"), ("cath", "snd_rcvd ok")]

testReportAgain :: HasCallStack => TestParams -> IO ()
testReportAgain ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatCfg ps testCfg {reportAgainInterval = 3} "dan" danProfile $ \dan -> do
      shortLink <- withNewTestChatOpts ps relayTestOpts "bob" bobProfile $ \bob -> do
        (shortLink, fullLink) <- prepareChannel1Relay "news" alice bob
        memberJoinChannel "news" [bob] [alice] shortLink fullLink dan
        createCCNoteFolder bob
        pure shortLink
      dan ##> "/_report public group #1 spam test report"
      dan <## "#news: report spam: test report"
      dan <## "relays: new"
      dan ##> "/_report public group #1 spam test report"
      dan <## "bad chat command: already reported"
      reportStatuses dan `shouldEventuallyReturn` [["snd_sent complete"]]
      threadDelay 3000000
      dan ##> "/_get public group report #1"
      dan <## "#news: report spam: test report"
      dan <## "relays: sent, can report again"
      dan ##> "/_report public group #1 content another report"
      dan <## "#news: report content: another report"
      dan <## "relays: new"
      withTestChatOpts ps relayTestOpts "bob" $ \bob -> do
        bob
          <### ( StartsWith "subscribed "
                   : WithTime "* <- #news"
                   : map ConsoleString (relayReportLines shortLink "Spam: test report" "spam: test report" "dan")
               )
        reportStatuses dan `shouldEventuallyReturn` [["snd_rcvd ok complete"]]
        notesCount bob `shouldReturn` [[1]]
      dan ##> "/_get public group report #1"
      dan <## "#news: report content: another report"
      dan <## "relays: received"
      threadDelay 3000000
      dan ##> "/_report public group #1 other again"
      dan <## "bad chat command: already reported"

testRelayReportInterval :: HasCallStack => TestParams -> IO ()
testRelayReportInterval ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatCfgOpts ps testCfg {relayReportInterval = 5} relayTestOpts "bob" bobProfile $ \bob ->
      withNewTestChat ps "dan" danProfile $ \dan -> do
        (shortLink, fullLink) <- prepareChannel1Relay "news" alice bob
        memberJoinChannel "news" [bob] [alice] shortLink fullLink dan
        createCCNoteFolder bob
        dan ##> "/_report public group #1 spam test report"
        dan <## "#news: report spam: test report"
        dan <## "relays: new"
        relayRecordsReport bob shortLink "Spam: test report" "spam: test report" "dan"
        sendRelaysEvent dan 1 (XGrpRelayReport RRSpam "again")
        reportReceipts dan `shouldEventuallyReturn` [["snd_rcvd ok"], ["snd_rcvd ok"]]
        notesCount bob `shouldReturn` [[1]]
        threadDelay 5000000
        sendRelaysEvent dan 1 (XGrpRelayReport RROther "later")
        relayRecordsReport bob shortLink "Other: later" "other: later" "dan"
        reportReceipts dan `shouldEventuallyReturn` [["snd_rcvd ok"], ["snd_rcvd ok"], ["snd_rcvd ok"]]
        notesCount bob `shouldReturn` [[2]]

testReportFields :: HasCallStack => TestParams -> IO ()
testReportFields ps = do
  printed <- newTVarIO []
  let hook _ evt = do
        case evt of
          Right (CEvtCustomChatEvent _ line) -> atomically $ modifyTVar' printed (<> [line])
          _ -> pure ()
        pure evt
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatCfgOpts ps testCfg {relayReportInterval = 1, chatHooks = defaultChatHooks {eventHook = Just hook}} relayTestOpts "bob" bobProfile $ \bob ->
      withNewTestChat ps "dan" danProfile $ \dan -> do
        (shortLink, fullLink) <- prepareChannel1Relay "news" alice bob
        memberJoinChannel "news" [bob] [alice] shortLink fullLink dan
        createCCNoteFolder bob
        setReportFieldsWithCommands bob
        sendRelaysEvent dan 1 (XGrpRelayReport RRSpam $ T.intercalate "\n" $ "text /c5" : map (("line " <>) . T.pack . show) [2 .. 10 :: Int])
        notesCount bob `shouldEventuallyReturn` [[1]]
        [[notesText]] <- notesTexts bob
        let fts = fromMaybe [] $ parseMaybeMarkdownList $ T.pack notesText
        [T.take 10 s | FormattedText (Just Command {}) s <- fts] `shouldBe` ["/'suspend "]
        [s | FormattedText (Just _) s <- fts, "<user" `T.isPrefixOf` s] `shouldBe` []
        T.count "<user command removed>" (T.pack notesText) `shouldBe` 8
        lines notesText `shouldContain` (["", "Spam: text <user command removed>"] <> map (("line " <>) . show) [2 .. 7 :: Int] <> ["line 8 line 9 line 10"])
        (length <$> readTVarIO printed) `shouldEventuallyReturn` 1
        [line] <- readTVarIO printed
        T.any (== '\n') line `shouldBe` False
        ("spam: text /c5 line 2 line 3 line 4 line 5 line 6 line 7 line 8 line 9 line 10 from " `T.isInfixOf` line) `shouldBe` True
        forM_ (zip [2 :: Int ..] [("Welcome\n```", "text"), ("Welcome", "text\n```\n/c9\nline 4")]) $ \(n, (welcome, rText)) -> do
          threadDelay 1000000
          withCCTransaction bob $ \db ->
            DB.execute db "UPDATE group_profiles SET short_descr = ?, description = ? WHERE group_profile_id IN (SELECT group_profile_id FROM groups WHERE local_display_name = 'news')" ("Daily" :: String, welcome :: String)
          sendRelaysEvent dan 1 (XGrpRelayReport RRSpam rText)
          notesCount bob `shouldEventuallyReturn` [[n]]
          [[noteText]] <- drop (n - 1) <$> notesTexts bob
          [T.take 10 s | FormattedText (Just Command {}) s <- fromMaybe [] $ parseMaybeMarkdownList $ T.pack noteText] `shouldBe` ["/'suspend "]
          drop (length (lines noteText) - 3) (lines noteText) `shouldBe` ["```", "", "/'suspend " <> shortLink <> "'edit"]
        dropOutputs [alice, bob, dan]

setReportFieldsWithCommands :: TestCC -> IO ()
setReportFieldsWithCommands cc =
  withCCTransaction cc $ \db -> do
    DB.execute
      db
      "UPDATE group_profiles SET display_name = ?, full_name = ?, short_descr = ?, description = ? WHERE group_profile_id IN (SELECT group_profile_id FROM groups WHERE local_display_name = 'news')"
      ("news* /c1 *x" :: String, "News /c2" :: String, "Daily /c3 `" :: String, "x`/c8 y /c4\nsecond line" :: String)
    DB.execute db "UPDATE contact_profiles SET display_name = ?, full_name = ? WHERE display_name = 'dan'" ("dan* /c6 *x" :: String, "Daniel /c7" :: String)

testPublicGroupReportFixture :: HasCallStack => TestParams -> IO ()
testPublicGroupReportFixture ps = do
  events <- newTVarIO []
  let hook _ evt = do
        case evt of
          Right CEvtPublicGroupReportUpdated {} -> recordEvent events evt
          _ -> pure ()
        pure evt
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps relayTestOpts "bob" bobProfile $ \bob ->
      withNewTestChatCfg ps testCfg {chatHooks = defaultChatHooks {eventHook = Just hook}} "dan" danProfile $ \dan -> do
        (shortLink, fullLink) <- prepareChannel1Relay "news" alice bob
        memberJoinChannel "news" [bob] [alice] shortLink fullLink dan
        createCCNoteFolder bob
        eventsFixture "public-group-reports/report-updated" events $ do
          apiFixture "public-group-reports/report" dan [] FixtureRequests {frMarkdown = [], frUris = [], frCommands = ["/_get public group report #1", "/_report public group #1 spam test report"]}
          relayRecordsReport bob shortLink "Spam: test report" "spam: test report" "dan"
          reportStatuses dan `shouldEventuallyReturn` [["snd_rcvd ok complete"]]
        apiFixture "public-group-reports/received" dan [] FixtureRequests {frMarkdown = [], frUris = [], frCommands = ["/_get public group report #1"]}

testReportPosted :: HasCallStack => TestParams -> IO ()
testReportPosted ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withOperatorsRelayCfg ps testCfg {relayReportInterval = 2, reportSendDelay = 1} "bob" bobProfile $ \bob ->
      withNewTestChat ps "cath" cathProfile $ \cath ->
        withNewTestChat ps "dan" danProfile $ \dan -> do
          gLink <- createOperatorsGroup bob
          joinFirstOwner cath gLink
          dropOutputs [bob, cath]
          (shortLink, fullLink) <- prepareChannel1Relay "news" alice bob
          memberJoinChannel "news" [bob] [alice] shortLink fullLink dan
          createCCNoteFolder bob
          withCCTransaction bob $ \db -> DB.execute_ db "UPDATE contact_profiles SET full_name = 'Daniel' WHERE display_name = 'dan'"
          dan ##> "/_report public group #1 spam test report"
          dan <## "#news: report spam: test report"
          dan <## "relays: new"
          relayRecordsReport bob shortLink "Spam: test report" "spam: test report" "dan (Daniel)"
          let post1 = reportPostText ["*news*", shortLink] "Spam: test report" "*dan* (Daniel)" shortLink
          receivedPosts cath `shouldEventuallyReturn` [("bob", post1)]
          dropOutputs [alice, bob, cath, dan]
          dan ##> "/ad"
          (danAddress, _) <- getContactLinks dan True
          setMemberContactLink bob "dan" danAddress
          withCCTransaction bob $ \db -> DB.execute_ db "UPDATE contact_profiles SET full_name = '' WHERE display_name = 'dan'"
          updateChannelProfile alice
          channelFullName bob `shouldEventuallyReturn` [["News Daily"]]
          dropOutputs [alice, bob, cath, dan]
          let fields = ["*news* (News Daily)", "Daily news", "Welcome!", shortLink]
              reporter = "*dan* " <> danAddress
              post2 = reportPostText fields ("Other: " <> replicate 300 'a') reporter shortLink
              post3 = reportPostText fields "Spam" reporter shortLink
              post4 = reportPostText fields "Content" reporter shortLink
          sendRelaysEvent dan 1 (XGrpRelayReport RROther $ T.replicate 400 "a")
          receivedPosts cath `shouldEventuallyReturn` [("bob", post1), ("bob", post2)]
          threadDelay 2000000
          sendRelaysEvent dan 1 (XGrpRelayReport RRSpam "")
          notesTexts bob `shouldEventuallyReturn` [[post1], [post2], [post3]]
          dropOutputs [alice, bob, cath, dan]
          receivedPosts cath `shouldReturn` [("bob", post1), ("bob", post2)]
          cath ##> "/rm 'Relay operators' bob"
          memberState (operatorsMembers bob) "bob" `shouldEventuallyReturn` Just ("owner", "removed")
          dropOutputs [bob, cath]
          sendRelaysEvent dan 1 (XGrpRelayReport RRContent "")
          notesTexts bob `shouldEventuallyReturn` [[post1], [post2], [post3], [post4]]
          threadDelay 2000000
          sentPosts bob `shouldReturn` [[post1], [post2]]
          dropOutputs [alice, bob, cath, dan]

testReportPostedInOrder :: HasCallStack => TestParams -> IO ()
testReportPostedInOrder ps = do
  let cfg = testCfg {relayChecksInterval = 1, reportSendDelay = 3}
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withOperatorsRelayCfg ps cfg "bob" bobProfile $ \bob ->
      withOperatorsRelayCfg ps cfg "cath" cathProfile $ \cath ->
        withOperatorsRelayCfg ps cfg "dan" danProfile $ \dan ->
          withNewTestChat ps "eve" eveProfile $ \eve ->
            withNewTestChat ps "frank" frankProfile $ \frank -> do
              aLink <- createOperatorsGroup bob
              joinFirstOwner eve aLink
              dropOutputs [bob, eve]
              eve ##> "/create link #'Relay operators'"
              (eveLink, _) <- getGroupLinks eve "'Relay operators'" GRMember True
              operatorsGroupOption cath $ ROGJoin $ shortLinkContact eveLink
              acceptOperator eve "cath"
              memberState (operatorsMembers cath) "cath" `shouldEventuallyReturn` Just ("member", "current")
              bLink <- createOperatorsGroup dan
              joinFirstOwner alice bLink
              dropOutputs [alice, bob, cath, dan, eve]
              (shortLink, fullLink) <- prepareChannelRelays "news" alice [bob, cath, dan]
              memberJoinChannel "news" [bob, cath, dan] [alice] shortLink fullLink frank
              orders <- mapM reportSendOrder [bob, cath, dan]
              sort orders `shouldBe` [0, 1, 2]
              let firstInA = case orders of
                    bobOrder : cathOrder : _ | cathOrder < bobOrder -> "cath"
                    _ -> "bob"
              mapM_ createCCNoteFolder [bob, cath, dan]
              dropOutputs [alice, bob, cath, dan, eve, frank]
              frank ##> "/_report public group #1 spam test report"
              frank <## "#news: report spam: test report"
              frank <## "relays: new, new, new"
              let post = reportPostText ["*news*", shortLink] "Spam: test report" "*frank*" shortLink
              forM_ [bob, cath, dan] $ \relay -> notesTexts relay `shouldEventuallyReturn` [[post]]
              receivedPosts eve `shouldEventuallyReturn` [(firstInA, post)]
              receivedPosts alice `shouldEventuallyReturn` [("dan", post)]
              threadDelay 8000000
              receivedPosts eve `shouldReturn` [(firstInA, post)]
              receivedPosts alice `shouldReturn` [("dan", post)]
              mapM sentPosts [bob, cath] `shouldReturn` map (\r -> [[post] | r == firstInA]) ["bob", "cath"]
              dropOutputs [alice, bob, cath, dan, eve, frank]

testReportNotPosted :: HasCallStack => TestParams -> IO ()
testReportNotPosted ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withOperatorsRelay ps "bob" bobProfile $ \bob ->
      withOperatorsRelayCfg ps testCfg {relayReportInterval = 1, reportSendDelay = 1} "cath" cathProfile $ \cath ->
        withNewTestChat ps "dan" danProfile $ \dan ->
          withNewTestChat ps "eve" eveProfile $ \eve -> do
            gLink <- createOperatorsGroup bob
            joinFirstOwner alice gLink
            dropOutputs [alice, bob]
            alice ##> "/create link #'Relay operators'"
            (aLink, _) <- getGroupLinks alice "'Relay operators'" GRMember True
            operatorsGroupOption cath $ ROGJoin $ shortLinkContact aLink
            memberState (operatorsMembers cath) "cath" `shouldEventuallyReturn` Just ("member", "pending_review")
            dropOutputs [alice, bob, cath]
            (shortLink, fullLink) <- prepareChannel1Relay "news" eve cath
            memberJoinChannel "news" [cath] [eve] shortLink fullLink dan
            createCCNoteFolder cath
            dan ##> "/_report public group #1 spam test report"
            dan <## "#news: report spam: test report"
            dan <## "relays: new"
            relayRecordsReport cath shortLink "Spam: test report" "spam: test report" "dan"
            threadDelay 2000000
            sentPosts cath `shouldReturn` []
            acceptOperator alice "cath"
            memberState (operatorsMembers cath) "cath" `shouldEventuallyReturn` Just ("member", "current")
            dropOutputs [alice, bob, cath, dan, eve]
            let post = reportPostText ["*news*", shortLink] "Other" "*dan*" shortLink
            sendRelaysEvent dan 1 (XGrpRelayReport RROther "")
            receivedPosts alice `shouldEventuallyReturn` [("cath", post)]
            dropOutputs [alice, bob, cath, dan, eve]
            alice ##> "/rm 'Relay operators' cath notice={\"ttl\":86400}"
            operatorsGroupSilentlyRemoved cath `shouldEventuallyReturn` [[1]]
            dropOutputs [alice, bob, cath, dan, eve]
            sendRelaysEvent dan 1 (XGrpRelayReport RRContent "")
            notesCount cath `shouldEventuallyReturn` [[3]]
            threadDelay 2000000
            sentPosts cath `shouldReturn` [[post]]
            dropOutputs [alice, bob, cath, dan, eve]

prepareChannelRelays :: HasCallStack => String -> TestCC -> [TestCC] -> IO (String, String)
prepareChannelRelays gName owner relays = do
  relayLinks <- forM relays $ \relay -> do
    relay ##> "/ad"
    fst <$> getContactLinks relay True
  relayNames <- mapM userName relays
  owner ##> ("/relays " <> unwords (zipWith (\n l -> "name=" <> n <> " " <> l) relayNames relayLinks))
  owner <## "ok"
  owner ##> ("/public group relays=" <> intercalate "," (map show [1 .. length relays]) <> " #" <> gName)
  owner <## ("group #" <> gName <> " is created")
  owner <## "wait for selected relay(s) to join, then you can invite members via group link"
  concurrentlyN_ $ map (<## ("#" <> gName <> ": you joined the group as relay")) relays
  withCCTransaction owner (\db -> DB.query_ db "SELECT relay_status FROM group_relays") `shouldEventuallyReturn` replicate (length relays) ["active" :: String]
  dropOutputs (owner : relays)
  owner ##> ("/show link #" <> gName)
  getGroupLinks owner gName GRObserver False

reportSendOrder :: HasCallStack => TestCC -> IO Int
reportSendOrder cc = go (100 :: Int)
  where
    go n =
      withCCTransaction cc (\db -> DB.query_ db "SELECT relay_report_send_order FROM groups WHERE relay_report_send_order IS NOT NULL") >>= \case
        [[sendOrder]] -> pure sendOrder
        _
          | n > 0 -> threadDelay 100000 >> go (n - 1)
          | otherwise -> error "no report send order"

reportPostText :: [String] -> String -> String -> String -> String
reportPostText channelLines reasonLine reporter shortLink =
  intercalate "\n" $ channelLines <> ["", reasonLine, reporter, "", "/'suspend " <> shortLink <> "'edit"]

receivedPosts :: TestCC -> IO [(String, String)]
receivedPosts cc =
  withCCTransaction cc $ \db ->
    DB.query_ db "SELECT m.local_display_name, i.item_text FROM chat_items i JOIN groups g ON g.group_id = i.group_id JOIN group_members m ON m.group_member_id = i.group_member_id WHERE g.local_display_name = 'Relay operators' AND i.item_content_tag = 'rcvMsgContent' ORDER BY i.chat_item_id"

sentPosts :: TestCC -> IO [[String]]
sentPosts cc =
  withCCTransaction cc $ \db ->
    DB.query_ db "SELECT i.item_text FROM chat_items i JOIN users u ON u.relay_operators_group_id = i.group_id WHERE u.active_user = 1 AND i.item_content_tag = 'sndMsgContent' ORDER BY i.chat_item_id"

notesTexts :: TestCC -> IO [[String]]
notesTexts cc = withCCTransaction cc $ \db -> DB.query_ db "SELECT item_text FROM chat_items WHERE note_folder_id IS NOT NULL ORDER BY chat_item_id"

setMemberContactLink :: TestCC -> String -> String -> IO ()
setMemberContactLink cc n link =
  withCCTransaction cc $ \db ->
    DB.execute db "UPDATE contact_profiles SET contact_link = ? WHERE display_name = ?" (either error id (strDecode $ B.pack link) :: ConnLinkContact, n)

updateChannelProfile :: HasCallStack => TestCC -> IO ()
updateChannelProfile cc =
  sendChatCmd (chatController cc) (APIGroupInfo 1) >>= \case
    Right (CRGroupInfo _ GroupInfo {groupProfile = GroupProfile n _ _ _ img pg prefs admission layout}) ->
      sendChatCmd (chatController cc) (APIUpdateGroupProfile 1 $ GroupProfile n "News Daily" (Just "Daily news") (Just "Welcome!") img pg prefs admission layout) >>= \case
        Right CRGroupUpdated {} -> pure ()
        r -> error $ "unexpected response: " <> show r
    r -> error $ "unexpected response: " <> show r

channelFullName :: TestCC -> IO [[String]]
channelFullName cc =
  withCCTransaction cc $ \db ->
    DB.query_ db "SELECT p.full_name FROM group_profiles p JOIN groups g ON g.group_profile_id = p.group_profile_id WHERE g.local_display_name = 'news'"

relayRecordsReport :: HasCallStack => TestCC -> String -> String -> String -> String -> IO ()
relayRecordsReport relay shortLink reasonLine reportPart reporter = do
  relay <# "* <- #news"
  mapM_ (relay <##) $ relayReportLines shortLink reasonLine reportPart reporter

relayReportLines :: String -> String -> String -> String -> [String]
relayReportLines shortLink reasonLine reportPart reporter =
  [ "      news",
    shortLink,
    "",
    reasonLine,
    reporter,
    "",
    "/'suspend " <> shortLink <> "'edit",
    "Report: news " <> shortLink <> " " <> reportPart <> " from " <> reporter
  ]

reportStatuses :: TestCC -> IO [[String]]
reportStatuses cc = withCCTransaction cc $ \db -> DB.query_ db "SELECT report_status FROM public_group_report_relays ORDER BY group_member_id"

reportReceipts :: TestCC -> IO [[String]]
reportReceipts cc =
  withCCTransaction cc $ \db ->
    DB.query_ db "SELECT d.delivery_status FROM msg_deliveries d JOIN messages m ON m.message_id = d.message_id WHERE m.chat_msg_event = 'x.grp.relay.report' ORDER BY d.msg_delivery_id"

postReceipts :: TestCC -> IO [(String, String)]
postReceipts cc =
  withCCTransaction cc $ \db ->
    DB.query_ db "SELECT gm.local_display_name, d.delivery_status FROM msg_deliveries d JOIN messages m ON m.message_id = d.message_id JOIN connections c ON c.connection_id = d.connection_id JOIN group_members gm ON gm.group_member_id = c.group_member_id WHERE m.msg_sent = 1 AND m.chat_msg_event = 'x.msg.new' ORDER BY gm.local_display_name"

notesCount :: TestCC -> IO [[Int]]
notesCount cc = withCCTransaction cc $ \db -> DB.query_ db "SELECT count(1) FROM chat_items WHERE note_folder_id IS NOT NULL"

testOperatorsGroupOptions :: HasCallStack => TestParams -> IO ()
testOperatorsGroupOptions _ = do
  evaluate (operatorsGroupOpt ["--relay-operators-group-create"])
    `shouldThrow` errorCall "--relay-operators-group-create, --relay-operators-group-join and --relay-operators-group-delete options require --relay option"
  isJust (operatorsGroupOpt ["--relay", "--relay-operators-group-create"]) `shouldBe` True
  isJust (operatorsGroupOpt ["--relay"]) `shouldBe` False
  where
    operatorsGroupOpt args =
      maybe (error "options not parsed") (relayOperatorsGroup . coreOptions) $
        O.getParseResult $ O.execParserPure O.defaultPrefs (O.info (chatOptsP "." "test") mempty) args

testOperatorsGroupFirstOwner :: HasCallStack => TestParams -> IO ()
testOperatorsGroupFirstOwner ps = do
  gLink <- withOperatorsRelay ps "bob" bobProfile $ \bob ->
    withNewTestChat ps "alice" aliceProfile $ \alice ->
      withNewTestChat ps "cath" cathProfile $ \cath -> do
        gLink <- createOperatorsGroup bob
        operatorsGroupRow bob `shouldReturn` [(Just 1, 0)]
        joinFirstOwner alice gLink
        memberState (operatorsMembers bob) "alice" `shouldEventuallyReturn` Just ("owner", "current")
        operatorsGroupRow bob `shouldReturn` [(Just 1, 1)]
        groupLinksCount bob `shouldReturn` [[1]]
        operatorsProfile alice `shouldEventuallyReturn` (Just expectedOperatorsCommands, Just reviewAll)
        dropOutputs [bob, alice]
        cath ##> ("/c " <> gLink)
        cath <## "connection request sent!"
        waitForLines alice ["#'Relay operators': new member cath is connected"]
        memberState (operatorsMembers bob) "cath" `shouldEventuallyReturn` Just ("member", "pending_review")
        dropOutputs [bob, alice, cath]
        alice ##> "/accept member #'Relay operators' cath"
        memberState (operatorsMembers bob) "cath" `shouldEventuallyReturn` Just ("member", "current")
        dropOutputs [bob, alice, cath]
        pure gLink
  withOperatorsRelayRestart ps "bob" $ \bob ->
    withNewTestChat ps "dan" danProfile $ \dan -> do
      dropOutputs [bob]
      groupLinksCount bob `shouldReturn` [[1]]
      dan ##> ("/c " <> gLink)
      dan <## "connection request sent!"
      memberState (operatorsMembers bob) "dan" `shouldEventuallyReturn` Just ("member", "pending_review")
      dropOutputs [bob, dan]

testOperatorsGroupProfileRestored :: HasCallStack => TestParams -> IO ()
testOperatorsGroupProfileRestored ps =
  withOperatorsRelay ps "bob" bobProfile $ \bob ->
    withNewTestChat ps "alice" aliceProfile $ \alice -> do
      gLink <- createOperatorsGroup bob
      joinFirstOwner alice gLink
      dropOutputs [bob, alice]
      alice ##> "/_group_profile #1 {\"displayName\": \"Relay operators\", \"fullName\": \"\"}"
      waitForLines alice ["bob updated group #'Relay operators':"]
      operatorsProfile alice `shouldEventuallyReturn` (Just expectedOperatorsCommands, Just reviewAll)
      dropOutputs [bob, alice]

testOperatorsGroupOtherLink :: HasCallStack => TestParams -> IO ()
testOperatorsGroupOtherLink ps =
  withOperatorsRelay ps "bob" bobProfile $ \bob ->
    withNewTestChat ps "alice" aliceProfile $ \alice ->
      withNewTestChat ps "dan" danProfile $ \dan -> do
        gLink <- createOperatorsGroup bob
        joinFirstOwner alice gLink
        dropOutputs [bob, alice]
        bob ##> "/g team"
        bob <## "group #team is created"
        bob <## "to add members use /a team <name> or /create link #team"
        bob ##> "/create link #team observer"
        teamLink <- getGroupLink bob "team" GRObserver True
        dan ##> ("/c " <> teamLink)
        dan <## "connection request sent!"
        bob <## "dan (Daniel): accepting request to join group #team..."
        concurrentlyN_
          [ bob <## "#team: dan joined the group",
            do
              dan <## "#team: joining the group..."
              dan <## "#team: you joined the group"
          ]
        bob ##> "/ms team"
        bob
          <### [ "bob (Bob): owner, you, created group",
                 "dan (Daniel): observer, invited, connected"
               ]

testOperatorsGroupJoinDelete :: HasCallStack => TestParams -> IO ()
testOperatorsGroupJoinDelete ps =
  withOperatorsRelay ps "bob" bobProfile $ \bob ->
    withNewTestChat ps "alice" aliceProfile $ \alice ->
      withOperatorsRelay ps "dan" danProfile $ \dan -> do
        gLink <- createOperatorsGroup bob
        joinFirstOwner alice gLink
        dropOutputs [bob, alice]
        alice ##> "/create link #'Relay operators'"
        (sLink, _) <- getGroupLinks alice "'Relay operators'" GRMember True
        operatorsGroupOption bob ROGCreate
        operatorsGroupOption bob $ ROGJoin $ shortLinkContact sLink
        operatorsGroupRow bob `shouldReturn` [(Just 1, 1)]
        groupsCount bob `shouldReturn` [[1]]
        operatorsGroupOption dan $ ROGJoin $ shortLinkContact sLink
        operatorsGroupRow dan `shouldReturn` [(Just 1, 1)]
        acceptOperator alice "dan"
        memberState (operatorsMembers bob) "dan" `shouldEventuallyReturn` Just ("member", "current")
        dropOutputs [bob, alice, dan]
        operatorsGroupOption dan ROGDelete
        operatorsGroupRow dan `shouldReturn` [(Nothing, 1)]
        groupsCount dan `shouldReturn` [[0]]
        memberState (operatorsMembers bob) "dan" `shouldEventuallyReturn` Just ("member", "left")
        memberState (namedOperatorsMembers alice) "dan" `shouldEventuallyReturn` Just ("member", "left")
        dropOutputs [bob, alice, dan]
        operatorsGroupOption bob ROGDelete
        operatorsGroupRow bob `shouldReturn` [(Nothing, 1)]
        groupsCount bob `shouldReturn` [[0]]
        memberState (namedOperatorsMembers alice) "bob" `shouldEventuallyReturn` Just ("owner", "left")
        memberState (namedOperatorsMembers alice) "alice" `shouldReturn` Just ("owner", "current")
        dropOutputs [bob, alice, dan]

testOperatorsGroupJoinChannelLink :: HasCallStack => TestParams -> IO ()
testOperatorsGroupJoinChannelLink ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withOperatorsRelay ps "bob" bobProfile $ \bob ->
      withOperatorsRelay ps "dan" danProfile $ \dan -> do
        (shortLink, _) <- prepareChannel1Relay "news" alice bob
        operatorsGroupOption dan $ ROGJoin $ shortLinkContact shortLink
        operatorsGroupRow dan `shouldReturn` [(Nothing, 0)]
        groupsCount dan `shouldReturn` [[0]]
        dropOutputs [alice, bob, dan]

testOperatorsGroupAfterRemoval :: HasCallStack => TestParams -> IO ()
testOperatorsGroupAfterRemoval ps =
  withOperatorsRelay ps "bob" bobProfile $ \bob ->
    withNewTestChat ps "alice" aliceProfile $ \alice ->
      withNewTestChat ps "cath" cathProfile $ \cath ->
        withOperatorsRelay ps "dan" danProfile $ \dan -> do
          gLink <- createOperatorsGroup bob
          joinFirstOwner alice gLink
          dropOutputs [bob, alice]
          alice ##> "/rm 'Relay operators' bob"
          memberState (operatorsMembers bob) "bob" `shouldEventuallyReturn` Just ("owner", "removed")
          dropOutputs [bob, alice]
          dLink <- createOperatorsGroup dan
          joinFirstOwner cath dLink
          dropOutputs [dan, cath]
          cath ##> "/create link #'Relay operators'"
          (sLink, _) <- getGroupLinks cath "'Relay operators'" GRMember True
          operatorsGroupOption bob $ ROGJoin $ shortLinkContact sLink
          operatorsGroupRow bob `shouldReturn` [(Just 2, 1)]
          groupsCount bob `shouldReturn` [[2]]
          acceptOperator cath "bob"
          memberState (operatorsMembers bob) "dan" `shouldEventuallyReturn` Just ("owner", "current")
          dropOutputs [bob, cath, dan]
          operatorsGroupOption bob ROGDelete
          operatorsGroupRow bob `shouldReturn` [(Nothing, 1)]
          groupsCount bob `shouldReturn` [[1]]
          memberState (operatorsMembers dan) "bob" `shouldEventuallyReturn` Just ("member", "left")
          dropOutputs [bob, alice, cath, dan]

testOperatorsCommands :: HasCallStack => TestParams -> IO ()
testOperatorsCommands ps =
  withNewTestChatOpts ps testOpts {markRead = False} "alice" aliceProfile $ \alice ->
    withOperatorsRelay ps "bob" bobProfile $ \bob ->
      withOperatorsRelay ps "cath" cathProfile $ \cath ->
        withOperatorsRelay ps "dan" danProfile $ \dan ->
          withNewTestChat ps "eve" eveProfile $ \eve ->
            withNewTestChat ps "frank" frankProfile $ \frank -> do
              setupOperatorsGroup bob eve [cath, dan] [frank]
              (shortLink, _) <- prepareChannel2Relays "news" alice bob cath
              let (simplexLink, serverLink) = channelLinkForms ps shortLink
                  fromBoth r = [("bob", r), ("cath", r)]
                  suspendedReply l = "Delivery suspended: news\n\n/'resume " <> l <> "'edit"
                  resumedReply l = "Delivery resumed: news\n\n/'suspend " <> l <> "'edit"
                  replies1 = fromBoth (suspendedReply shortLink)
                  replies2 = replies1 <> fromBoth (resumedReply simplexLink)
                  replies3 = replies2 <> fromBoth (suspendedReply serverLink)
                  replies4 = replies3 <> fromBoth "Notice sent: news"
                  notices1 = fromBoth ("Delivery suspended", "rcv_new")
                  notices2 = notices1 <> fromBoth ("Delivery resumed", "rcv_new")
                  notices3 = notices2 <> fromBoth ("Delivery suspended", "rcv_new")
                  notices4 = notices3 <> fromBoth ("Notice: Test *notice*", "rcv_new")
              operatorsCommand eve ("/suspend " <> shortLink)
              relayReplies eve `shouldEventuallyReturn` sort replies1
              mapM relayDeliveryFlags [bob, cath, dan] `shouldReturn` [[[1]], [[1]], []]
              relayNotices alice `shouldEventuallyReturn` sort (map flatten notices1)
              ownerRelayFlags alice `shouldReturn` [[1], [1]]
              operatorsCommand eve ("/resume " <> simplexLink)
              relayReplies eve `shouldEventuallyReturn` sort replies2
              mapM relayDeliveryFlags [bob, cath] `shouldReturn` [[[0]], [[0]]]
              relayNotices alice `shouldEventuallyReturn` sort (map flatten notices2)
              ownerRelayFlags alice `shouldReturn` [[0], [0]]
              operatorsCommand eve ("/suspend " <> serverLink)
              relayReplies eve `shouldEventuallyReturn` sort replies3
              mapM relayDeliveryFlags [bob, cath] `shouldReturn` [[[1]], [[1]]]
              relayNotices alice `shouldEventuallyReturn` sort (map flatten notices3)
              operatorsCommand frank ("/resume " <> shortLink)
              operatorsCommand dan ("/resume " <> shortLink)
              operatorsCommand eve ("see /resume " <> shortLink)
              forM_ [bob, cath] $ \relay -> do
                messagesFrom relay "frank" `shouldEventuallyReturn` ["/resume " <> shortLink]
                messagesFrom relay "dan" `shouldEventuallyReturn` ["/resume " <> shortLink]
                messagesFrom relay "eve" `shouldEventuallyReturn` ["/suspend " <> shortLink, "/resume " <> simplexLink, "/suspend " <> serverLink, "see /resume " <> shortLink]
              threadDelay 2000000
              relayReplies eve `shouldReturn` sort replies3
              mapM relayDeliveryFlags [bob, cath] `shouldReturn` [[[1]], [[1]]]
              operatorsCommand eve ("/notice " <> shortLink <> " Test *notice*")
              relayReplies eve `shouldEventuallyReturn` sort replies4
              relayNotices alice `shouldEventuallyReturn` sort (map flatten notices4)
              forM_ [bob, cath] $ \relay ->
                withCCTransaction relay $ \db ->
                  DB.execute_ db "UPDATE group_profiles SET display_name = 'news #x /resume' WHERE group_profile_id IN (SELECT group_profile_id FROM groups WHERE local_display_name = 'news')"
              let nameReply = "Delivery resumed: news #x <user command removed>\n\n/'suspend " <> shortLink <> "'edit"
              operatorsCommand eve ("/resume " <> shortLink)
              relayReplies eve `shouldEventuallyReturn` sort (replies4 <> fromBoth nameReply)
              [s | FormattedText (Just Command {}) s <- fromMaybe [] $ parseMaybeMarkdownList $ T.pack nameReply] `shouldBe` [T.pack $ "/'suspend " <> shortLink <> "'edit"]
              dropOutputs [alice, bob, cath, dan, eve, frank]
  where
    flatten (n, (t, s)) = (n, t, s)

testOperatorsSuspendDelivery :: HasCallStack => TestParams -> IO ()
testOperatorsSuspendDelivery ps =
  withNewTestChatOpts ps testOpts {markRead = False} "alice" aliceProfile $ \alice ->
    withOperatorsRelay ps "bob" bobProfile $ \bob ->
      withOperatorsRelay ps "cath" cathProfile $ \cath ->
        withNewTestChat ps "dan" danProfile $ \dan ->
          withNewTestChat ps "eve" eveProfile $ \eve ->
            withNewTestChat ps "frank" frankProfile $ \frank -> do
              setupOperatorsGroup bob eve [cath] []
              (shortLink, fullLink) <- prepareChannel2Relays "news" alice bob cath
              memberJoinChannel "news" [bob, cath] [alice] shortLink fullLink dan
              alice #> "#news hi"
              channelPosts dan `shouldEventuallyReturn` [["hi"]]
              chatTs0 <- channelChatTs alice
              dropOutputs [alice, bob, cath, dan, eve]
              operatorsCommand eve ("/suspend " <> shortLink)
              relayNotices alice `shouldEventuallyReturn` [("bob", "Delivery suspended", "rcv_new"), ("cath", "Delivery suspended", "rcv_new")]
              ownerRelayFlags alice `shouldReturn` [[1], [1]]
              chatTs1 <- channelChatTs alice
              (chatTs1 > chatTs0) `shouldBe` True
              relayNotices dan `shouldReturn` []
              mapM relayOwnStatuses [bob, cath] `shouldReturn` [[["acknowledged_roster"]], [["acknowledged_roster"]]]
              noticeMessages alice `shouldReturn` [[2]]
              dropOutputs [alice, bob, cath, dan, eve]
              alice #> "#news while suspended"
              noticeMessages alice `shouldEventuallyReturn` [[4]]
              relayNotices alice `shouldReturn` [("bob", "Delivery suspended", "rcv_new"), ("cath", "Delivery suspended", "rcv_new")]
              dropOutputs [alice, bob, cath, dan, eve]
              memberJoinChannel "news" [bob, cath] [alice] shortLink fullLink frank
              threadDelay 2000000
              channelPosts frank `shouldReturn` []
              channelPosts dan `shouldReturn` [["hi"]]
              dropOutputs [alice, bob, cath, dan, eve, frank]
              operatorsCommand eve ("/resume " <> shortLink)
              relayNotices alice
                `shouldEventuallyReturn` [ ("bob", "Delivery resumed", "rcv_new"),
                                           ("bob", "Delivery suspended", "rcv_new"),
                                           ("cath", "Delivery resumed", "rcv_new"),
                                           ("cath", "Delivery suspended", "rcv_new")
                                         ]
              ownerRelayFlags alice `shouldReturn` [[0], [0]]
              dropOutputs [alice, bob, cath, dan, eve, frank]
              alice #> "#news after resume"
              channelPosts dan `shouldEventuallyReturn` [["hi"], ["after resume"]]
              channelPosts frank `shouldEventuallyReturn` [["after resume"]]
              noticeMessages alice `shouldReturn` [[6]]
              dropOutputs [alice, bob, cath, dan, eve, frank]

testOperatorsSuspendOwnerUpdated :: HasCallStack => TestParams -> IO ()
testOperatorsSuspendOwnerUpdated ps =
  withOperatorsRelay ps "bob" bobProfile $ \bob ->
    withNewTestChat ps "dan" danProfile $ \dan ->
      withNewTestChat ps "eve" eveProfile $ \eve -> do
        setupOperatorsGroup bob eve [] []
        withNewTestChatCfgOpts ps testCfg {chatVRange = prevRange $ chatVRange testCfg} testOpts {markRead = False} "alice" aliceProfile $ \alice -> do
          (shortLink, fullLink) <- prepareChannel1Relay "news" alice bob
          memberJoinChannel "news" [bob] [alice] shortLink fullLink dan
          dropOutputs [alice, bob, dan, eve]
          operatorsCommand eve ("/suspend " <> shortLink)
          relayDeliveryFlags bob `shouldEventuallyReturn` [[1]]
          threadDelay 1000000
          noticeMessages bob `shouldReturn` [[0]]
          dropOutputs [alice, bob, dan, eve]
        withTestChatOpts ps testOpts {markRead = False} "alice" $ \alice -> do
          dropOutputs [alice, bob, dan, eve]
          alice #> "#news after update"
          relayNotices alice `shouldEventuallyReturn` [("bob", "Delivery suspended", "rcv_new")]
          threadDelay 1000000
          channelPosts dan `shouldReturn` []
          dropOutputs [alice, bob, dan, eve]

testOperatorsSuspendedPostsNotInHistory :: HasCallStack => TestParams -> IO ()
testOperatorsSuspendedPostsNotInHistory ps = do
  let webDir = tmpPath ps </> "web_news"
  withNewTestChatOpts ps testOpts {markRead = False} "alice" aliceProfile $ \alice ->
    withOperatorsRelayCfgOpts ps testCfg (relayWebTestOpts "relay.example.com" webDir Nothing) "bob" bobProfile $ \bob ->
      withNewTestChat ps "dan" danProfile $ \dan ->
        withNewTestChat ps "eve" eveProfile $ \eve -> do
          setupOperatorsGroup bob eve [] []
          _ <- setupRelay alice bob
          createChannelWithRelayWeb "news" alice bob
          alice ##> "/show link #news"
          (shortLink, fullLink) <- getGroupLinks alice "news" GRObserver False
          alice #> "#news before"
          bob <# "#news> before"
          beforeId <- lastItemId alice
          operatorsCommand eve ("/suspend " <> shortLink)
          relayNotices alice `shouldEventuallyReturn` [("bob", "Delivery suspended", "rcv_new")]
          dropOutputs [alice, bob, eve]
          alice #> "#news while suspended"
          bob <# "#news> while suspended"
          suspendedId <- lastItemId alice
          alice ##> ("/_update item #1 " <> beforeId <> " text before edited")
          alice <# "#news [edited] before edited"
          noticeMessages alice `shouldEventuallyReturn` [[3]]
          operatorsCommand eve ("/resume " <> shortLink)
          relayNotices alice `shouldEventuallyReturn` [("bob", "Delivery resumed", "rcv_new"), ("bob", "Delivery suspended", "rcv_new")]
          dropOutputs [alice, bob, eve]
          memberJoinChannel "news" [bob] [alice] shortLink fullLink dan
          alice ##> ("/_update item #1 " <> suspendedId <> " text while suspended edited")
          alice <# "#news [edited] while suspended edited"
          bob <# "#news> [edited] while suspended edited"
          alice #> "#news after resume"
          (sort <$> channelPosts dan) `shouldEventuallyReturn` [["after resume"], ["before"]]
          channelPosts bob `shouldReturn` [["before"], ["while suspended edited"], ["after resume"]]
          p <- waitPreviewWith webDir (any ((== MCText "after resume") . content) . messages)
          map content (messages p) `shouldBe` [MCText "before", MCText "after resume"]
          dropOutputs [alice, bob, dan, eve]

testOperatorsSuspendedDeletions :: HasCallStack => TestParams -> IO ()
testOperatorsSuspendedDeletions ps =
  withNewTestChatOpts ps testOpts {markRead = False} "alice" aliceProfile $ \alice ->
    withOperatorsRelay ps "bob" bobProfile $ \bob ->
      withNewTestChat ps "dan" danProfile $ \dan ->
        withNewTestChat ps "eve" eveProfile $ \eve -> do
          setupOperatorsGroup bob eve [] []
          (shortLink, fullLink) <- prepareChannel1Relay "news" alice bob
          memberJoinChannel "news" [bob] [alice] shortLink fullLink dan
          let post t = do
                alice #> ("#news " <> t)
                bob <# ("#news> " <> t)
                dan <# ("#news> " <> t <> " [>>]")
                lastItemId alice
          firstId <- post "first"
          secondId <- post "second"
          thirdId <- post "third"
          operatorsCommand eve ("/suspend " <> shortLink)
          relayNotices alice `shouldEventuallyReturn` [("bob", "Delivery suspended", "rcv_new")]
          dropOutputs [alice, bob, eve]
          let heldPost t = do
                alice #> ("#news " <> t)
                bob <# ("#news> " <> t)
                lastItemId alice
          heldOneId <- heldPost "held one"
          heldTwoId <- heldPost "held two"
          alice #$> ("/_delete item #1 " <> secondId <> " broadcast", id, "message marked deleted")
          bob <# "#news> [marked deleted] second"
          dan <# "#news> [marked deleted] second"
          alice #$> ("/_delete item #1 " <> heldOneId <> " broadcast", id, "message marked deleted")
          bob <# "#news> [marked deleted] held one"
          alice ##> ("/_update item #1 " <> firstId <> " text first edited")
          alice <# "#news [edited] first edited"
          updateChannelProfile alice
          channelFullName bob `shouldEventuallyReturn` [["News Daily"]]
          dropOutputs [alice, bob]
          alice #$> ("/_delete item #1 " <> thirdId <> " broadcast", id, "message marked deleted")
          bob <# "#news> [marked deleted] third"
          dan <# "#news> [marked deleted] third"
          channelPosts dan `shouldReturn` [["first"], ["second"], ["third"]]
          channelFullName dan `shouldReturn` [[""]]
          noticeMessages alice `shouldEventuallyReturn` [[5]]
          threadDelay 1000000
          noticeMessages alice `shouldReturn` [[5]]
          operatorsCommand eve ("/resume " <> shortLink)
          relayNotices alice `shouldEventuallyReturn` [("bob", "Delivery resumed", "rcv_new"), ("bob", "Delivery suspended", "rcv_new")]
          dropOutputs [alice, bob, eve]
          alice #$> ("/_delete item #1 " <> heldTwoId <> " broadcast", id, "message marked deleted")
          bob <# "#news> [marked deleted] held two"
          alice #> "#news after resume"
          bob <# "#news> after resume"
          dan <# "#news> after resume [>>]"
          dropOutputs [alice, bob, dan, eve]

testOperatorsLeaveDelete :: HasCallStack => TestParams -> IO ()
testOperatorsLeaveDelete ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withOperatorsRelay ps "bob" bobProfile $ \bob ->
      withNewTestChat ps "cath" cathProfile $ \cath ->
        withNewTestChat ps "eve" eveProfile $ \eve ->
          withNewTestChat ps "frank" frankProfile $ \frank -> do
            setupOperatorsGroup bob eve [] [frank]
            eve ##> "/mr 'Relay operators' frank admin"
            memberState (operatorsMembers bob) "frank" `shouldEventuallyReturn` Just ("admin", "current")
            dropOutputs [bob, eve, frank]
            (shortLink, fullLink) <- prepareChannel1Relay "news" alice bob
            memberJoinChannel "news" [bob] [alice] shortLink fullLink cath
            let replies1 = ["Leave the channel first: /'leave " <> shortLink <> "'edit"]
                replies2 = replies1 <> ["Only owners of the operators' group can delete a channel."]
                replies3 = replies2 <> ["Left: news. Invitations to it will be refused.\n\n/'allow " <> shortLink <> "'edit"]
                replies4 = replies3 <> ["Allowed: news. Invitations to it will be accepted."]
                replies5 = replies4 <> ["Still leaving news, try again later."]
                replies6 = replies5 <> ["Left and deleted: news. The owner can add this relay again while the channel link works."]
            operatorsCommand eve ("/delete " <> shortLink)
            messagesFrom eve "bob" `shouldEventuallyReturn` replies1
            operatorsCommand frank ("/delete " <> shortLink)
            messagesFrom eve "bob" `shouldEventuallyReturn` replies2
            relayOwnStatuses bob `shouldReturn` [["acknowledged_roster"]]
            operatorsCommand eve ("/leave " <> shortLink)
            messagesFrom eve "bob" `shouldEventuallyReturn` replies3
            relayOwnStatuses bob `shouldReturn` [["rejected"]]
            subscriberRelayStatuses cath `shouldEventuallyReturn` [["left"]]
            operatorsCommand eve ("/allow " <> shortLink)
            messagesFrom eve "bob" `shouldEventuallyReturn` replies4
            relayOwnStatuses bob `shouldReturn` [["inactive"]]
            pendingJobs bob `shouldEventuallyReturn` [[0]]
            addPendingRelayRemovedJob bob
            operatorsCommand eve ("/delete " <> shortLink)
            messagesFrom eve "bob" `shouldEventuallyReturn` replies5
            relayOwnStatuses bob `shouldReturn` [["inactive"]]
            removePendingJobs bob
            operatorsCommand eve ("/delete " <> shortLink)
            messagesFrom eve "bob" `shouldEventuallyReturn` replies6
            relayOwnStatuses bob `shouldReturn` []
            dropOutputs [alice, bob, cath, eve, frank]
            alice ##> "/rm #news bob"
            alice <## "#news: you removed bob from the group (signed)"
            alice ##> "/_add relays #1 1"
            groupRelayStatuses alice `shouldEventuallyReturn` [["active"]]
            relayOwnStatuses bob `shouldEventuallyReturn` [["acknowledged_roster"]]
            dropOutputs [alice, bob, cath, eve, frank]

testOperatorsLeaveAllow :: HasCallStack => TestParams -> IO ()
testOperatorsLeaveAllow ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withOperatorsRelay ps "bob" bobProfile $ \bob ->
      withNewTestChat ps "eve" eveProfile $ \eve -> do
        setupOperatorsGroup bob eve [] []
        (shortLink, _) <- prepareChannel1Relay "news" alice bob
        operatorsCommand eve ("/leave " <> shortLink)
        subscriberRelayStatuses alice `shouldEventuallyReturn` [["left"]]
        reAddRelay alice
        groupRelayStatuses alice `shouldEventuallyReturn` [["rejected"]]
        relayOwnStatuses bob `shouldEventuallyReturn` [["rejected"]]
        operatorsCommand eve ("/allow " <> shortLink)
        relayOwnStatuses bob `shouldEventuallyReturn` [["inactive"]]
        reAddRelay alice
        groupRelayStatuses alice `shouldEventuallyReturn` [["active"]]
        relayOwnStatuses bob `shouldEventuallyReturn` [["inactive"], ["acknowledged_roster"]]
        dropOutputs [alice, bob, eve]
  where
    reAddRelay alice = do
      [[gmId]] <- withCCTransaction alice $ \db -> DB.query_ db "SELECT max(group_member_id) FROM group_members WHERE member_role = 'relay'"
      alice `send` ("/_remove #1 " <> show (gmId :: Int64))
      groupRelayStatuses alice `shouldEventuallyReturn` []
      alice `send` "/_add relays #1 1"

testRelayNoticesFixture :: HasCallStack => TestParams -> IO ()
testRelayNoticesFixture ps = do
  events <- newTVarIO []
  let hook _ evt = do
        case evt of
          Right CEvtGroupRelayUpdated {} -> recordEvent events evt
          _ -> recordItemEvent events evt
        pure evt
  withNewTestChatCfgOpts ps testCfg {chatHooks = defaultChatHooks {eventHook = Just hook}} testOpts {markRead = False} "alice" aliceProfile $ \alice ->
    withOperatorsRelay ps "bob" bobProfile $ \bob ->
      withNewTestChat ps "eve" eveProfile $ \eve -> do
        setupOperatorsGroup bob eve [] []
        (shortLink, _) <- prepareChannel1Relay "news" alice bob
        dropOutputs [alice, bob, eve]
        eventsFixture "public-group-reports/relay-notices" events $ do
          operatorsCommand eve ("/suspend " <> shortLink)
          relayNotices alice `shouldEventuallyReturn` [("bob", "Delivery suspended", "rcv_new")]
          operatorsCommand eve ("/resume " <> shortLink)
          relayNotices alice `shouldEventuallyReturn` [("bob", "Delivery resumed", "rcv_new"), ("bob", "Delivery suspended", "rcv_new")]
          operatorsCommand eve ("/notice " <> shortLink <> " Test *notice*")
          relayNotices alice `shouldEventuallyReturn` [("bob", "Delivery resumed", "rcv_new"), ("bob", "Delivery suspended", "rcv_new"), ("bob", "Notice: Test *notice*", "rcv_new")]
          sendOwnersNotice bob $ CRNUnknown "later" $ fromMaybe (error "not JSON") $ J.decodeStrict' "{\"type\":\"later\",\"days\":2}"
          relayNotices alice `shouldEventuallyReturn` [("bob", "Delivery resumed", "rcv_new"), ("bob", "Delivery suspended", "rcv_new"), ("bob", "Notice: Test *notice*", "rcv_new"), ("bob", "Relay notice", "rcv_new")]
          atomically $ modifyTVar' events $ map withoutRelayAddress
        dropOutputs [alice, bob, eve]
  where
    withoutRelayAddress = \case
      J.Object o -> J.Object $ JM.mapWithKey (\k v -> if k == "address" then J.String "address" else withoutRelayAddress v) o
      J.Array a -> J.Array $ fmap withoutRelayAddress a
      v -> v

sendOwnersNotice :: HasCallStack => TestCC -> ChatRelayNotice -> IO ()
sendOwnersNotice cc notice = do
  gIds <- withCCTransaction cc $ \db -> DB.query_ db "SELECT group_id FROM groups WHERE relay_own_status IS NOT NULL"
  withCCUser cc $ \user -> forM_ (concat (gIds :: [[Int64]])) $ \gId ->
    runExceptT (chatStoreCxt >>= \cxt -> withStore (\db -> getGroupInfoKeys db cxt user gId) >>= \g -> sendRelayNotice user g Nothing notice) `runReaderT` chatController cc >>= either (fail . show) pure

setupOperatorsGroup :: HasCallStack => TestCC -> TestCC -> [TestCC] -> [TestCC] -> IO ()
setupOperatorsGroup relay owner relayClients memberClients = do
  gLink <- createOperatorsGroup relay
  joinFirstOwner owner gLink
  dropOutputs [relay, owner]
  owner ##> "/create link #'Relay operators'"
  (ownerLink, _) <- getGroupLinks owner "'Relay operators'" GRMember True
  forM_ relayClients $ \cc -> do
    operatorsGroupOption cc $ ROGJoin $ shortLinkContact ownerLink
    userName cc >>= acceptOperator owner
  forM_ memberClients $ \cc -> do
    cc ##> ("/c " <> ownerLink)
    cc <## "connection request sent!"
    userName cc >>= acceptOperator owner
  forM_ (relayClients <> memberClients) $ \cc ->
    userName cc >>= \n -> memberState (operatorsMembers relay) n `shouldEventuallyReturn` Just ("member", "current")
  dropOutputs (relay : owner : relayClients <> memberClients)

operatorsCommand :: TestCC -> String -> IO ()
operatorsCommand cc cmd = cc `send` ("#'Relay operators' " <> cmd)

channelLinkForms :: TestParams -> String -> (String, String)
channelLinkForms ps sLink =
  let (basePart, keyPart) = break (== '#') sLink
      linkType = reverse $ takeWhile (/= '/') $ reverse basePart
   in ( "simplex:/" <> linkType <> keyPart <> "?h=localhost",
        sLink <> "?p=" <> smpTestPort ps <> "&c=" <> filter (/= '=') testServerKeyHash
      )

relayReplies :: TestCC -> IO [(String, String)]
relayReplies cc = sort . filter (not . ("/" `isPrefixOf`) . snd) <$> receivedPosts cc

messagesFrom :: TestCC -> String -> IO [String]
messagesFrom cc n = map snd . filter ((== n) . fst) <$> receivedPosts cc

relayNotices :: TestCC -> IO [(String, String, String)]
relayNotices cc =
  fmap sort $ withCCTransaction cc $ \db ->
    DB.query_ db "SELECT m.local_display_name, i.item_text, i.item_status FROM chat_items i JOIN group_members m ON m.group_member_id = i.group_member_id WHERE i.item_content_tag = 'rcvGroupEvent' AND i.item_content LIKE '%relayNotice%'"

noticeMessages :: TestCC -> IO [[Int]]
noticeMessages cc = withCCTransaction cc $ \db -> DB.query_ db "SELECT count(1) FROM messages WHERE chat_msg_event = 'x.grp.relay.notice'"

relayDeliveryFlags :: TestCC -> IO [[Int]]
relayDeliveryFlags cc = withCCTransaction cc $ \db -> DB.query_ db "SELECT relay_delivery_suspended FROM groups WHERE relay_own_status IS NOT NULL ORDER BY group_id"

ownerRelayFlags :: TestCC -> IO [[Int]]
ownerRelayFlags cc = withCCTransaction cc $ \db -> DB.query_ db "SELECT delivery_suspended FROM group_relays ORDER BY group_relay_id"

relayOwnStatuses :: TestCC -> IO [[String]]
relayOwnStatuses cc = withCCTransaction cc $ \db -> DB.query_ db "SELECT relay_own_status FROM groups WHERE relay_own_status IS NOT NULL ORDER BY group_id"

groupRelayStatuses :: TestCC -> IO [[String]]
groupRelayStatuses cc = withCCTransaction cc $ \db -> DB.query_ db "SELECT relay_status FROM group_relays ORDER BY group_relay_id"

subscriberRelayStatuses :: TestCC -> IO [[String]]
subscriberRelayStatuses cc = withCCTransaction cc $ \db -> DB.query_ db "SELECT member_status FROM group_members WHERE member_role = 'relay'"

channelPosts :: TestCC -> IO [[String]]
channelPosts cc =
  withCCTransaction cc $ \db ->
    DB.query_ db "SELECT i.item_text FROM chat_items i JOIN groups g ON g.group_id = i.group_id WHERE g.local_display_name = 'news' AND i.item_content_tag = 'rcvMsgContent' ORDER BY i.chat_item_id"

channelChatTs :: TestCC -> IO [[UTCTime]]
channelChatTs cc = withCCTransaction cc $ \db -> DB.query_ db "SELECT chat_ts FROM groups WHERE local_display_name = 'news'"

pendingJobs :: TestCC -> IO [[Int]]
pendingJobs cc = withCCTransaction cc $ \db -> DB.query_ db "SELECT count(1) FROM delivery_jobs WHERE job_status = 'pending'"

addPendingRelayRemovedJob :: TestCC -> IO ()
addPendingRelayRemovedJob cc =
  withCCTransaction cc $ \db ->
    DB.execute_ db "INSERT INTO delivery_jobs (group_id, worker_scope, job_scope_spec_tag, job_status) SELECT group_id, 'group', 'relay_removed', 'pending' FROM groups WHERE relay_own_status IS NOT NULL"

removePendingJobs :: TestCC -> IO ()
removePendingJobs cc = withCCTransaction cc $ \db -> DB.execute_ db "DELETE FROM delivery_jobs WHERE job_status = 'pending'"

withOperatorsRelay :: HasCallStack => TestParams -> String -> Profile -> (HasCallStack => TestCC -> IO a) -> IO a
withOperatorsRelay ps = withOperatorsRelayCfg ps testCfg

withOperatorsRelayCfg :: HasCallStack => TestParams -> ChatConfig -> String -> Profile -> (HasCallStack => TestCC -> IO a) -> IO a
withOperatorsRelayCfg ps cfg = withOperatorsRelayCfgOpts ps cfg relayTestOpts

withOperatorsRelayCfgOpts :: HasCallStack => TestParams -> ChatConfig -> ChatOpts -> String -> Profile -> (HasCallStack => TestCC -> IO a) -> IO a
withOperatorsRelayCfgOpts ps cfg opts dbPrefix p runTest = do
  ccVar <- newEmptyTMVarIO
  q <- newTQueueIO
  withNewTestChatCfgOpts ps cfg {chatHooks = relayChatHooks ccVar q (chatHooks cfg)} opts dbPrefix p $ \cc ->
    withAsync (runRelayOperatorsCommands ccVar q) $ \_ -> runTest cc

withOperatorsRelayRestart :: HasCallStack => TestParams -> String -> (HasCallStack => TestCC -> IO a) -> IO a
withOperatorsRelayRestart ps dbPrefix runTest = do
  ccVar <- newEmptyTMVarIO
  q <- newTQueueIO
  withTestChatCfgOpts ps testCfg {chatHooks = relayChatHooks ccVar q (chatHooks testCfg)} relayTestOpts dbPrefix $ \cc ->
    withAsync (runRelayOperatorsCommands ccVar q) $ \_ -> runTest cc

operatorsGroupOption :: TestCC -> RelayOperatorsGroupOption -> IO ()
operatorsGroupOption cc opt = withCCUser cc $ \u -> runRelayOperatorsGroupOption (chatController cc) u opt

createOperatorsGroup :: HasCallStack => TestCC -> IO String
createOperatorsGroup relay = do
  operatorsGroupOption relay ROGCreate
  relay ##> "/show link #'Relay operators'"
  fst <$> getGroupLinks relay "'Relay operators'" GRMember False

joinFirstOwner :: HasCallStack => TestCC -> String -> IO ()
joinFirstOwner cc gLink = do
  cc ##> ("/c " <> gLink)
  cc <## "connection request sent!"
  waitForLines cc ["changed your role from member to owner", "changed member admission rules"]

acceptOperator :: HasCallStack => TestCC -> String -> IO ()
acceptOperator owner n = do
  memberState (namedOperatorsMembers owner) n `shouldEventuallyReturn` Just ("member", "pending_review")
  dropOutputs [owner]
  owner ##> ("/accept member #'Relay operators' " <> n)

waitForLines :: HasCallStack => TestCC -> [String] -> IO ()
waitForLines _ [] = pure ()
waitForLines cc markers = do
  l <- getTermLine cc
  waitForLines cc $ filter (not . (`isInfixOf` l)) markers

shortLinkContact :: String -> ShortLinkContact
shortLinkContact = either error id . strDecode . B.pack

operatorsGroupRow :: TestCC -> IO [(Maybe Int64, Int)]
operatorsGroupRow cc = withCCTransaction cc $ \db -> DB.query_ db "SELECT relay_operators_group_id, relay_owner_set FROM users WHERE active_user = 1"

groupsCount :: TestCC -> IO [[Int]]
groupsCount cc = withCCTransaction cc $ \db -> DB.query_ db "SELECT count(1) FROM groups"

operatorsGroupSilentlyRemoved :: TestCC -> IO [[Int]]
operatorsGroupSilentlyRemoved cc =
  withCCTransaction cc $ \db ->
    DB.query_ db "SELECT g.silently_removed FROM groups g JOIN users u ON u.relay_operators_group_id = g.group_id WHERE u.active_user = 1"

groupLinksCount :: TestCC -> IO [[Int]]
groupLinksCount cc = withCCTransaction cc $ \db -> DB.query_ db "SELECT count(1) FROM user_contact_links WHERE group_id IS NOT NULL"

operatorsMembers :: TestCC -> IO [(String, String, String)]
operatorsMembers cc =
  withCCTransaction cc $ \db ->
    DB.query_ db "SELECT m.local_display_name, m.member_role, m.member_status FROM group_members m JOIN users u ON u.relay_operators_group_id = m.group_id WHERE u.active_user = 1"

namedOperatorsMembers :: TestCC -> IO [(String, String, String)]
namedOperatorsMembers cc =
  withCCTransaction cc $ \db ->
    DB.query_ db "SELECT m.local_display_name, m.member_role, m.member_status FROM group_members m JOIN groups g ON g.group_id = m.group_id WHERE g.local_display_name = 'Relay operators'"

memberState :: IO [(String, String, String)] -> String -> IO (Maybe (String, String))
memberState readMembers n = fmap (\(_, r, s) -> (r, current s)) . find (\(n', _, _) -> n' == n) <$> readMembers
  where
    current s
      | s `elem` ["connected", "complete", "creator"] = "current"
      | otherwise = s

operatorsProfile :: HasCallStack => TestCC -> IO (Maybe [ChatBotCommand], Maybe GroupMemberAdmission)
operatorsProfile cc =
  sendChatCmd (chatController cc) (APIGroupInfo 1) >>= \case
    Right (CRGroupInfo _ GroupInfo {groupProfile = GroupProfile {groupPreferences = prefs, memberAdmission = admission}}) -> pure (prefs >>= commands_, admission)
    r -> error $ "unexpected response: " <> show r

reviewAll :: GroupMemberAdmission
reviewAll = GroupMemberAdmission {review = Just MCAll}

expectedOperatorsCommands :: [ChatBotCommand]
expectedOperatorsCommands =
  [ CBCCommand "suspend" "Suspend delivery" (Just "link"),
    CBCCommand "resume" "Resume delivery" (Just "link"),
    CBCCommand "leave" "Leave channel" (Just "link"),
    CBCCommand "allow" "Allow invitations" (Just "link"),
    CBCCommand "delete" "Delete channel" (Just "link"),
    CBCCommand "notice" "Send notice" (Just "link text")
  ]

testGetSetChatRelays :: HasCallStack => TestParams -> IO ()
testGetSetChatRelays ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps relayTestOpts "bob" bobProfile $ \bob -> do
      withNewTestChatOpts ps relayTestOpts "cath" cathProfile $ \cath -> do
        bob ##> "/ad"
        (bobSLink, _cLink) <- getContactLinks bob True

        cath ##> "/ad"
        (cathSLink, _cLink) <- getContactLinks cath True

        alice ##> ("/relays name=bob_relay " <> bobSLink)
        alice <## "ok"

        alice ##> "/relays"
        alice <## "Your servers"
        alice <## "  Chat relays"
        alice <## ("    bob_relay: " <> bobSLink)

        alice ##> ("/relays name=cath_relay " <> cathSLink)
        alice <## "ok"

        alice ##> "/relays"
        alice <## "Your servers"
        alice <## "  Chat relays"
        alice <## ("    cath_relay: " <> cathSLink)

        alice ##> ("/relays name=bob_relay " <> bobSLink <> " name=cath_relay " <> cathSLink)
        alice <## "ok"

        alice ##> "/relays"
        alice <## "Your servers"
        alice <## "  Chat relays"
        alice
          <### [ ConsoleString $ "    bob_relay: " <> bobSLink,
                 ConsoleString $ "    cath_relay: " <> cathSLink
               ]

-- Relay used by a channel is soft-deleted (referenced in group_relays).
-- Re-adding with same address should un-delete it.
testReAddRelaySameAddress :: HasCallStack => TestParams -> IO ()
testReAddRelaySameAddress ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps relayTestOpts "bob" bobProfile $ \bob ->
      withNewTestChatOpts ps relayTestOpts "cath" cathProfile $ \cath -> do
        bob ##> "/ad"
        (bobSLink, _cLink) <- getContactLinks bob True
        cath ##> "/ad"
        (cathSLink, _cLink) <- getContactLinks cath True

        -- Configure bob as relay and create channel (creates group_relays reference)
        alice ##> ("/relays name=bob_relay " <> bobSLink)
        alice <## "ok"
        createChannelWithRelay "team" alice bob

        -- Replace bob_relay with cath_relay (bob_relay is soft-deleted, referenced in group_relays)
        alice ##> ("/relays name=cath_relay " <> cathSLink)
        alice <## "ok"

        alice ##> "/relays"
        alice <## "Your servers"
        alice <## "  Chat relays"
        alice <## ("    cath_relay: " <> cathSLink)

        -- Re-add with same address but different name - should succeed (un-deletes soft-deleted row by address)
        alice ##> ("/relays name=bob_relay2 " <> bobSLink)
        alice <## "ok"

        alice ##> "/relays"
        alice <## "Your servers"
        alice <## "  Chat relays"
        alice <## ("    bob_relay2: " <> bobSLink)

-- Relay used by a channel is soft-deleted (referenced in group_relays).
-- Re-adding with same name and same address should un-delete it.
testReAddRelaySameName :: HasCallStack => TestParams -> IO ()
testReAddRelaySameName ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps relayTestOpts "bob" bobProfile $ \bob ->
      withNewTestChatOpts ps relayTestOpts "cath" cathProfile $ \cath -> do
        bob ##> "/ad"
        (bobSLink, _cLink) <- getContactLinks bob True
        cath ##> "/ad"
        (cathSLink, _cLink) <- getContactLinks cath True

        -- Configure bob as relay named "my_relay" and create channel
        alice ##> ("/relays name=my_relay " <> bobSLink)
        alice <## "ok"
        createChannelWithRelay "team" alice bob

        -- Replace with cath_relay (my_relay is soft-deleted)
        alice ##> ("/relays name=cath_relay " <> cathSLink)
        alice <## "ok"

        -- Re-add with same name and same address - should succeed (un-deletes by address match)
        alice ##> ("/relays name=my_relay " <> bobSLink)
        alice <## "ok"

        alice ##> "/relays"
        alice <## "Your servers"
        alice <## "  Chat relays"
        alice <## ("    my_relay: " <> bobSLink)

testChatRelayTest :: HasCallStack => TestParams -> IO ()
testChatRelayTest ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps relayTestOpts "bob" bobProfile $ \bob ->
      withNewTestChat ps "cath" cathProfile $ \cath -> do
        -- Setup: bob (relay) creates address
        bob ##> "/ad"
        (bobSLink, _cLink) <- getContactLinks bob True

        -- Setup: cath (normal user) creates address
        cath ##> "/ad"
        (cathSLink, _cLink) <- getContactLinks cath True

        -- Scenario 1: Happy path - test relay address succeeds
        alice ##> ("/relay test " <> bobSLink)
        alice <## "relay test passed, profile: bob (Bob)"

        -- Scenario 2: Non-relay address - cath is not a relay user,
        -- her address has ContactShortLinkData, not RelayAddressLinkData
        alice ##> ("/relay test " <> cathSLink)
        alice <##. "relay test failed at RTSDecodeLink, error: "

        -- Scenario 3: Deleted address - bob deletes his address
        bob ##> "/da"
        bob <## "Your chat address is deleted - accepted contacts will remain connected."
        bob <## "To create a new chat address use /ad"
        alice ##> ("/relay test " <> bobSLink)
        alice <##.. ["relay test failed at RTSGetLink, error: ", "relay test failed at RTSConnect, error: "]

testRelayProfileUpdateInAddress :: HasCallStack => TestParams -> IO ()
testRelayProfileUpdateInAddress ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps relayTestOpts "bob" bobProfile $ \bob -> do
      bob ##> "/ad"
      (bobSLink, _cLink) <- getContactLinks bob True

      alice ##> ("/relay test " <> bobSLink)
      alice <## "relay test passed, profile: bob (Bob)"

      bob ##> "/p bob2 Bob relay"
      bob <## "user profile is changed to bob2 (Bob relay) (your 0 contacts are notified)"

      threadDelay 100000

      alice ##> ("/relay test " <> bobSLink)
      alice <## "relay test passed, profile: bob2 (Bob relay)"

testShareChannelDirect :: HasCallStack => TestParams -> IO ()
testShareChannelDirect ps =
  testChat3 aliceProfile bobProfile cathProfile test ps
  where
    test alice bob cath = withRelay ps $ \relay -> do
      (shortLink, fullLink) <- prepareChannel1Relay "news" alice relay
      connectUsers alice bob
      -- alice gets ownerSig from share content API (for validation later)
      alice ##> "/_share chat content #1 @2"
      alice <## "link to join channel #news (signed):"
      (_, apiOwnerSig) <- getTermLine2 alice
      -- alice sends the card to bob
      alice ##> "/share chat #news @bob"
      alice <# "@bob link to join channel #news (signed):"
      _ <- getTermLine2 alice -- alice's testView ownerSig
      bob <# "alice> link to join channel #news (signed):"
      -- bob captures the received ownerSig from message view (testView)
      (sLink, cSig) <- getTermLine2 bob
      sLink `shouldBe` shortLink
      cSig `shouldBe` apiOwnerSig
      -- bob verifies owner signature via connect plan
      bob ##> ("/_connect plan 1 " <> shortLink <> " sig=" <> cSig)
      bob <## "group link: ok to connect via relays"
      bob <## "owner signature: verified"
      _ <- getTermLine bob -- group link data
      -- bob joins
      memberJoinChannel' "news" 1 0 1 0 [relay] [alice] shortLink fullLink bob
      connectUsers bob cath
      -- bob (subscriber) shares unsigned - not owner
      bob ##> "/share chat #news @cath"
      bob <# "@cath link to join channel #news:"
      _ <- getTermLine bob
      cath <# "bob> link to join channel #news:"
      _ <- getTermLine cath
      -- bob tries to replay alice's signed card to cath - binding mismatch, sig stripped at receive
      let sig = fromMaybe (error "bad sig") (decodeJSON (T.pack cSig) :: Maybe LinkOwnerSig)
          cLink = either error id $ strDecode (B.pack sLink)
          mc = MCChat (T.pack sLink) (MCLGroup cLink (testGroupProfile {displayName = "news"} :: GroupProfile)) (Just sig)
          cm = "{\"msgContent\":" <> LB.unpack (J.encode mc) <> "}"
      bob ##> ("/_send @3 json [" <> cm <> "]")
      bob <# "@cath link to join group #news (signed):"
      _ <- getTermLine2 bob -- bob's testView ownerSig (his sent has the sig data)
      -- cath sees it without signature - binding was for alice->bob, not bob->cath, sig stripped
      cath <# "bob> link to join group #news:"
      _ <- getTermLine cath
      -- cath joins anyway
      memberJoinChannel "news" [relay] [alice] shortLink fullLink cath
      alice #> "#news hello"
      relay <# "#news> hello"
      [bob, cath] *<# "#news> hello [>>]"

testShareChannelGroup :: HasCallStack => TestParams -> IO ()
testShareChannelGroup ps =
  testChat3 aliceProfile bobProfile cathProfile test ps
  where
    test alice bob cath = withRelay ps $ \relay -> do
      (shortLink, fullLink) <- prepareChannel1Relay "news" alice relay
      createGroup2 "team" alice bob
      alice ##> "/share chat #news #team"
      alice <# "#team link to join channel #news:"
      _ <- getTermLine alice
      bob <# "#team alice> link to join channel #news:"
      sLink <- getTermLine bob
      sLink `shouldBe` shortLink
      memberJoinChannel' "news" 2 0 1 0 [relay] [alice] sLink fullLink bob
      createGroup2 "work" bob cath
      bob ##> "/share chat #news #work"
      bob <# "#work link to join channel #news:"
      _ <- getTermLine bob
      cath <# "#work bob> link to join channel #news:"
      _ <- getTermLine cath
      memberJoinChannel' "news" 2 0 0 0 [relay] [alice] shortLink fullLink cath
      alice #> "#news hello"
      relay <# "#news> hello"
      [bob, cath] *<# "#news> hello [>>]"

testShareChannelChannel :: HasCallStack => TestParams -> IO ()
testShareChannelChannel ps =
  testChat3 aliceProfile bobProfile cathProfile test ps
  where
    test alice bob cath = withRelay ps $ \relay -> do
      relaySLink <- setupRelay alice relay
      (sLink1, fLink1) <- prepareChannel "news" alice relay
      (sLink2, fLink2) <- prepareChannel' 2 "updates" alice relay
      -- bob joins "updates" first (relay doesn't know bob yet, no suffix)
      memberJoinChannel "updates" [relay] [alice] sLink2 fLink2 bob
      -- alice (owner) shares "news" to "updates" - signed
      alice ##> "/_share chat content #1 #2(as_group=on)"
      alice <## "link to join channel #news (signed):"
      (apiLink, apiOwnerSig) <- getTermLine2 alice
      apiLink `shouldBe` sLink1
      alice ##> "/share chat #news #updates"
      alice <# "#updates link to join channel #news (signed):"
      _ <- getTermLine2 alice -- link, ownerSig
      relay <# "#updates> link to join channel #news (signed):"
      _ <- getTermLine2 relay -- link, ownerSig
      bob <# "#updates> link to join channel #news (signed): [>>]"
      (cLink, cSig) <- getTermLine2 bob
      cLink `shouldBe` (sLink1 <> " [>>]")
      cSig `shouldBe` apiOwnerSig
      -- bob verifies alice's signature via connect plan
      bob ##> ("/_connect plan 1 " <> sLink1 <> " sig=" <> cSig)
      bob <## "group link: ok to connect via relays"
      bob <## "owner signature: verified"
      _ <- getTermLine bob -- group link data
      -- bob joins "news" (group #2 for bob, relay knows bob from "updates" so sfx=1)
      memberJoinChannel' "news" 2 1 1 1 [relay] [alice] sLink1 fLink1 bob
      -- bob creates channel "bob_ch" for delivery to cath
      bob ##> ("/relays name=relay " <> relaySLink)
      bob <## "ok"
      (sLink3, fLink3) <- prepareChannel "bob_ch" bob relay
      memberJoinChannel "bob_ch" [relay] [bob] sLink3 fLink3 cath
      -- bob (subscriber) shares "news" to "bob_ch" - unsigned (not owner)
      bob ##> "/share chat #news #bob_ch"
      bob <# "#bob_ch link to join channel #news:"
      _ <- getTermLine bob
      relay <# "#bob_ch> link to join channel #news:"
      _ <- getTermLine relay
      cath <# "#bob_ch> link to join channel #news: [>>]"
      _ <- getTermLine cath
      -- bob tries to replay alice's signed card to bob_ch - binding mismatch, sig stripped at receive
      let sig = fromMaybe (error "bad sig") (decodeJSON (T.pack cSig) :: Maybe LinkOwnerSig)
          cLink' = either error id $ strDecode (B.pack sLink1)
          mc = MCChat (T.pack sLink1) (MCLGroup cLink' (testGroupProfile {displayName = "news"} :: GroupProfile)) (Just sig)
          cm = "{\"msgContent\":" <> LB.unpack (J.encode mc) <> "}"
      bob ##> ("/_send #3 json [" <> cm <> "]")
      bob <# "#bob_ch link to join group #news (signed):"
      _ <- getTermLine2 bob -- bob's testView ownerSig (his sent has the sig data)
      relay <# "#bob_ch bob_2> link to join group #news:"
      _ <- getTermLine relay
      cath <# "#bob_ch bob> link to join group #news: [>>]"
      _ <- getTermLine cath
      -- cath joins "news" (group #2 for cath since "bob_ch" is #1)
      memberJoinChannel' "news" 2 1 0 1 [relay] [alice] sLink1 fLink1 cath
      -- alice sends message, both receive
      alice #> "#news hello"
      relay <# "#news> hello"
      [bob, cath] *<# "#news> hello [>>]"

getTermLine2 :: TestCC -> IO (String, String)
getTermLine2 c = (,) <$> getTermLine c <*> getTermLine c

testRelayWebCapabilities :: HasCallStack => TestParams -> IO ()
testRelayWebCapabilities ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps (relayWebTestOpts "relay.example.com" (tmpPath ps </> "web_cap") Nothing) "bob" bobProfile $ \relay -> do
      rName <- userName relay
      relay ##> "/ad"
      (relaySLink, _cLink) <- getContactLinks relay True
      alice ##> ("/relays name=" <> rName <> " " <> relaySLink)
      alice <## "ok"
      alice ##> "/public group relays=1 #news"
      alice <## "group #news is created"
      alice <## "wait for selected relay(s) to join, then you can invite members via group link"
      concurrentlyN_
        [ do
            alice <## "#news: group link relays updated, current relays:"
            alice <### [EndsWith ": active, web: relay.example.com"]
            alice <## "group link:"
            _ <- getTermLine alice
            pure (),
          relay <## "#news: you joined the group as relay"
        ]

-- Helper: set up relay with web config + channel
withWebChannel :: TestParams -> String -> (TestCC -> TestCC -> FilePath -> IO ()) -> IO ()
withWebChannel ps gName test = do
  let webDir = tmpPath ps </> "web_" <> gName
      corsFile = tmpPath ps </> "cors_" <> gName <> ".conf"
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps (relayWebTestOpts "relay.example.com" webDir (Just corsFile)) "bob" bobProfile $ \relay -> do
      _ <- setupRelay alice relay
      createChannelWithRelayWeb gName alice relay
      test alice relay webDir

createChannelWithRelayWeb :: HasCallStack => String -> TestCC -> TestCC -> IO ()
createChannelWithRelayWeb gName owner relay = do
  owner ##> ("/public group relays=1 #" <> gName)
  owner <## ("group #" <> gName <> " is created")
  owner <## "wait for selected relay(s) to join, then you can invite members via group link"
  concurrentlyN_
    [ do
        owner <## ("#" <> gName <> ": group link relays updated, current relays:")
        owner <### [EndsWith ": active, web: relay.example.com"]
        owner <## "group link:"
        _ <- getTermLine owner
        pure (),
      relay <## ("#" <> gName <> ": you joined the group as relay")
    ]

-- Poll for a JSON preview file written by the worker that satisfies predicate, with timeout
waitPreviewWith :: HasCallStack => FilePath -> (WebChannelPreview -> Bool) -> IO WebChannelPreview
waitPreviewWith webDir check = go 50
  where
    go :: Int -> IO WebChannelPreview
    go 0 = error "waitPreview: timed out waiting for matching JSON file"
    go n = do
      files <- filter (\f -> takeExtension f == ".json") <$> listDirectory webDir
      case files of
        [f] -> do
          jsonBytes <- LB.readFile (webDir </> f)
          case J.eitherDecode jsonBytes of
            Right p | check p -> pure p
            _ -> threadDelay 100000 >> go (n - 1)
        _ -> threadDelay 100000 >> go (n - 1)

waitPreview :: HasCallStack => FilePath -> IO WebChannelPreview
waitPreview webDir = waitPreviewWith webDir (const True)

testWebPreviewRender :: HasCallStack => TestParams -> IO ()
testWebPreviewRender ps =
  withWebChannel ps "news" $ \alice relay webDir -> do
    alice #> "#news hello from the channel"
    relay <# "#news> hello from the channel"
    alice #> "#news second message"
    relay <# "#news> second message"
    wPreview <- waitPreviewWith webDir (\p -> length (messages p) >= 2)
    let GroupProfile {displayName = chName} = channel wPreview
    chName `shouldBe` "news"
    length (messages wPreview) `shouldBe` 2
    content (messages wPreview !! 0) `shouldBe` MCText "hello from the channel"
    content (messages wPreview !! 1) `shouldBe` MCText "second message"
    length (members wPreview) `shouldSatisfy` (>= 1)
    all (\m -> ts m > read "2020-01-01 00:00:00 UTC") (messages wPreview) `shouldBe` True
    jsonFiles <- filter (\f -> takeExtension f == ".json") <$> listDirectory webDir
    length jsonFiles `shouldBe` 1

testWebPreviewIncremental :: HasCallStack => TestParams -> IO ()
testWebPreviewIncremental ps =
  withWebChannel ps "inc" $ \alice relay webDir -> do
    alice #> "#inc first"
    relay <# "#inc> first"
    p1 <- waitPreviewWith webDir (\p -> length (messages p) >= 1)
    length (messages p1) `shouldBe` 1
    content (messages p1 !! 0) `shouldBe` MCText "first"
    alice #> "#inc second"
    relay <# "#inc> second"
    alice #> "#inc third"
    relay <# "#inc> third"
    p2 <- waitPreviewWith webDir (\p -> length (messages p) >= 3)
    length (messages p2) `shouldBe` 3
    content (messages p2 !! 0) `shouldBe` MCText "first"
    content (messages p2 !! 1) `shouldBe` MCText "second"
    content (messages p2 !! 2) `shouldBe` MCText "third"

testWebPreviewEditedDeleted :: HasCallStack => TestParams -> IO ()
testWebPreviewEditedDeleted ps =
  withWebChannel ps "ed" $ \alice relay webDir -> do
    alice #> "#ed msg one"
    relay <# "#ed> msg one"
    alice #> "#ed msg two"
    relay <# "#ed> msg two"
    msgId2 <- lastItemId alice
    alice #> "#ed msg three"
    relay <# "#ed> msg three"
    msgId3 <- lastItemId alice
    alice ##> ("/_update item #1 " <> msgId2 <> " text msg two edited")
    alice <# "#ed [edited] msg two edited"
    relay <# "#ed> [edited] msg two edited"
    alice #$> ("/_delete item #1 " <> msgId3 <> " broadcast", id, "message marked deleted")
    relay <# "#ed> [marked deleted] msg three"
    p <- waitPreviewWith webDir (\p -> length (messages p) == 2 && any edited (messages p))
    length (messages p) `shouldBe` 2
    content (messages p !! 0) `shouldBe` MCText "msg one"
    content (messages p !! 1) `shouldBe` MCText "msg two edited"
    edited (messages p !! 0) `shouldBe` False
    edited (messages p !! 1) `shouldBe` True

testWebPreviewReactions :: HasCallStack => TestParams -> IO ()
testWebPreviewReactions ps =
  withWebChannel ps "react" $ \alice relay webDir -> do
    alice #> "#react hello"
    relay <# "#react> hello"
    alice ##> "+1 #react hello"
    alice <## "added 👍"
    relay <# "#react alice> > hello"
    relay <## "    + 👍"
    p <- waitPreviewWith webDir (\p -> case messages p of m : _ -> not (null (reactions m)); [] -> False)
    length (messages p) `shouldBe` 1
    length (reactions (messages p !! 0)) `shouldSatisfy` (>= 1)

testWebPreviewNonPublic :: HasCallStack => TestParams -> IO ()
testWebPreviewNonPublic ps = do
  let webDir = tmpPath ps </> "web_nonpub"
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps (relayWebTestOpts "relay.example.com" webDir Nothing) "bob" bobProfile $ \relay -> do
      _ <- setupRelay alice relay
      alice ##> "/g private"
      alice <## "group #private is created"
      alice <## "to add members use /a private <name> or /create link #private"
      alice #> "#private hello"
      threadDelay 2000000
      files <- filter (\f -> takeExtension f == ".json") <$> listDirectory webDir
      length files `shouldBe` 0

testWebPreviewMultipleChannels :: HasCallStack => TestParams -> IO ()
testWebPreviewMultipleChannels ps = do
  let webDir = tmpPath ps </> "web_multi"
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps (relayWebTestOpts "relay.example.com" webDir Nothing) "bob" bobProfile $ \relay -> do
      _ <- setupRelay alice relay
      createChannelWithRelayWeb "ch1" alice relay
      createChannelWithRelayWeb "ch2" alice relay
      alice #> "#ch1 msg in ch1"
      relay <# "#ch1> msg in ch1"
      alice #> "#ch2 msg in ch2"
      relay <# "#ch2> msg in ch2"
      (length . filter (\f -> takeExtension f == ".json") <$> listDirectory webDir) `shouldEventuallyReturn` 2

testWebPreviewChannelDeleted :: HasCallStack => TestParams -> IO ()
testWebPreviewChannelDeleted ps =
  withWebChannel ps "del" $ \alice relay webDir -> do
    alice #> "#del hello"
    relay <# "#del> hello"
    _ <- waitPreviewWith webDir (\p -> not (null (messages p)))
    [jsonFile] <- filter (\f -> takeExtension f == ".json") <$> listDirectory webDir
    let previewFile = webDir </> jsonFile
    alice ##> "/d #del"
    alice <## "#del: you deleted the group (signed)"
    relay <## "#del: alice deleted the group (signed)"
    relay <## "use /d #del to delete the local copy of the group"
    waitFileDeleted previewFile 50

testWebPreviewStaleCleanup :: HasCallStack => TestParams -> IO ()
testWebPreviewStaleCleanup ps = do
  let webDir = tmpPath ps </> "web_stale_unit"
      previewFileName s = publicGroupIdFileName (B64UrlByteString $ C.sha256Hash s) <> ".json"
      activeFile = previewFileName "active"
      staleFile = previewFileName "stale"
      safeFile = "my.config.json"
  createDirectoryIfMissing True webDir
  writeFile (webDir </> activeFile) "{}"
  writeFile (webDir </> staleFile) "{}"
  writeFile (webDir </> safeFile) "{}"
  removeStaleFiles webDir (S.singleton activeFile)
  doesFileExist (webDir </> staleFile) `shouldReturn` False
  doesFileExist (webDir </> safeFile) `shouldReturn` True
  doesFileExist (webDir </> activeFile) `shouldReturn` True

waitFileDeleted :: HasCallStack => FilePath -> Int -> IO ()
waitFileDeleted _ 0 = error "waitFileDeleted: timed out"
waitFileDeleted path n =
  doesFileExist path >>= \case
    False -> pure ()
    True -> threadDelay 100000 >> waitFileDeleted path (n - 1)

testWebPreviewCors :: HasCallStack => TestParams -> IO ()
testWebPreviewCors ps = do
  let corsFile = tmpPath ps </> "simplex-cors.conf"
      entries =
        [ ("abc123.json", CorsAny),
          ("def456.json", CorsOrigins ["https://owner-site.com"]),
          ("ghi789.json", CorsOrigins [])
        ]
  writeCorsConfig entries corsFile
  corsContent <- readFile corsFile
  corsContent `shouldContain` "/channel/abc123.json \"*\""
  corsContent `shouldContain` "/channel/def456.json \"https://owner-site.com\""
  corsContent `shouldContain` "# ghi789.json (no origin configured)"
  corsContent `shouldContain` "Access-Control-Allow-Origin"
  corsContent `shouldContain` "Access-Control-Allow-Methods"

testExtractOrigin :: HasCallStack => TestParams -> IO ()
testExtractOrigin _ps = do
  extractOrigin "https://owner.example.com/channel.html" `shouldBe` Just "https://owner.example.com"
  extractOrigin "https://owner.example.com/path/to/page?q=1#frag" `shouldBe` Just "https://owner.example.com"
  extractOrigin "https://owner.example.com:8443/page" `shouldBe` Just "https://owner.example.com:8443"
  extractOrigin "https://owner.example.com" `shouldBe` Just "https://owner.example.com"
  extractOrigin "http://localhost:3000/preview" `shouldBe` Just "http://localhost:3000"
  extractOrigin "ftp://example.com/file" `shouldBe` Nothing
  extractOrigin "not-a-url" `shouldBe` Nothing

-- Create a public group with relay=1, wait for relay to join
createChannelWithRelay :: HasCallStack => String -> TestCC -> TestCC -> IO ()
createChannelWithRelay gName owner relay = do
  owner ##> ("/public group relays=1 #" <> gName)
  owner <## ("group #" <> gName <> " is created")
  owner <## "wait for selected relay(s) to join, then you can invite members via group link"
  concurrentlyN_
    [ do
        owner <## ("#" <> gName <> ": group link relays updated, current relays:")
        owner <## "  - relay id 1: active"
        owner <## "group link:"
        _ <- getTermLine owner
        pure (),
      relay <## ("#" <> gName <> ": you joined the group as relay")
    ]
