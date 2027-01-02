{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}

module ChatTests.ChatList where

import ChatClient
import ChatTests.DBUtils
import ChatTests.Groups (chatListRowsEqualChats, prepareChannel, setupRelay)
import ChatTests.Profiles (connectBusinessCustomer)
import ChatTests.Utils
import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (newTVarIO)
import Control.Monad.Except (runExceptT)
import qualified Data.ByteString.Char8 as B
import qualified Data.Text as T
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Simplex.Chat.Controller (ChatConfig (chatHooks), ChatHooks (eventHook), ChatResponse (CRApiChat, CRApiChats), defaultChatHooks, storeCxt)
import Simplex.Chat.Core (sendChatCmdStr)
import Simplex.Chat.Messages (AChat (..), Chat (..), ChatStats (..))
import Simplex.Chat.Options (ChatOpts (..), CoreChatOpts (..))
import Simplex.Chat.Store.Shared (createContact)
import Simplex.Chat.Types (IntDef (..), Profile (contactLink, fullName))
import Simplex.Chat.Types.Shared (GroupMemberRole (..))
import Simplex.Messaging.Encoding.String (strDecode)
import Test.Hspec hiding (it)

chatListTests :: SpecWith TestParams
chatListTests = do
  it "get last chats" testPaginationLast
  it "get last chats with max chats option" testMaxChats
  it "get chats before/after timestamp" testPaginationTs
  it "filter by search query" testFilterSearch
  it "filter favorite" testFilterFavorite
  it "filter unread" testFilterUnread
  it "filter unread without chats with only silent unread items" testFilterUnreadSilent
  it "profile totals leave out silent items in mode All" testUsersUnreadSilent
  it "counts of a member support scope with silent items" testSupportScopeUnreadSilent
  it "filter favorite or unread" testFilterFavoriteOrUnread
  it "sort and filter chats of all types" testPaginationAllChatTypes
  it "rows with reactions, mentions and tags equal the chats" testRowsReactionsMentionsTags
  it "chat list recorded for the apps" testChatListRecordings

testPaginationLast :: HasCallStack => TestParams -> IO ()
testPaginationLast =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
      connectUsers alice bob
      alice <##> bob
      connectUsers alice cath
      cath <##> alice

      alice ##> "/chats 0"
      alice ##> "/chats 1"
      alice <# "@cath hey"
      alice ##> "/chats 2"
      alice <# "bob> hey"
      alice <# "@cath hey"

testMaxChats :: HasCallStack => TestParams -> IO ()
testMaxChats =
  testChatOpts3 testOpts {coreOptions = testCoreOpts {maxChats = 1}} aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
      connectUsers alice bob
      alice <##> bob
      connectUsers alice cath
      cath <##> alice

      alice ##> "/chats all"
      alice <# "@cath hey"
      alice ##> "/chats 2"
      alice <# "bob> hey"
      alice <# "@cath hey"
      alice #$> ("/_get chats 1 pcc=on", chats, [("@cath", "hey")])
      getChats_ alice "count=2" [("@cath", "hey"), ("@bob", "hey")]

testPaginationTs :: HasCallStack => TestParams -> IO ()
testPaginationTs =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
      tsStart <- iso8601Show <$> getCurrentTime
      connectUsers alice bob
      alice <##> bob
      tsAliceBob <- iso8601Show <$> getCurrentTime
      connectUsers alice cath
      cath <##> alice
      tsFinish <- iso8601Show <$> getCurrentTime
      -- syntax smoke check
      getChats_ alice "count=0" []
      getChats_ alice ("after=" <> tsFinish <> " count=2") []
      getChats_ alice ("before=" <> tsFinish <> " count=0") []
      -- limited reads
      getChats_ alice "count=1" [("@cath", "hey")]
      getChats_ alice ("after=" <> tsStart <> " count=1") [("@bob", "hey")]
      getChats_ alice ("before=" <> tsFinish <> " count=1") [("@cath", "hey")]
      -- interval bounds
      getChats_ alice ("after=" <> tsAliceBob <> " count=10") [("@cath", "hey")]
      getChats_ alice ("before=" <> tsAliceBob <> " count=10") [("@bob", "hey")]

getChats_ :: HasCallStack => TestCC -> String -> [(String, String)] -> Expectation
getChats_ cc query expected = do
  cc #$> ("/_get chats 1 pcc=on " <> query, chats, expected)

testFilterSearch :: HasCallStack => TestParams -> IO ()
testFilterSearch =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
      connectUsers alice bob
      alice <##> bob
      connectUsers alice cath
      cath <##> alice

      let query s = "count=1 {\"type\": \"search\", \"search\": \"" <> s <> "\"}"

      getChats_ alice (query "abc") []
      getChats_ alice (query "alice") []
      getChats_ alice (query "bob") [("@bob", "hey")]
      getChats_ alice (query "Bob") [("@bob", "hey")]

testFilterFavorite :: HasCallStack => TestParams -> IO ()
testFilterFavorite =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
      connectUsers alice bob
      alice <##> bob
      connectUsers alice cath
      cath <##> alice

      let query = "{\"type\": \"filters\", \"favorite\": true, \"unread\": false}"

      -- no favorite chats
      getChats_ alice query []

      -- 1 favorite chat
      alice ##> "/_settings @2 {\"enableNtfs\":\"all\",\"favorite\":true}"
      alice <## "ok"
      getChats_ alice query [("@bob", "hey")]

      -- 1 favorite chat, unread chat not included
      alice ##> "/_unread chat @3 on"
      alice <## "ok"
      getChats_ alice query [("@bob", "hey")]

testFilterUnread :: HasCallStack => TestParams -> IO ()
testFilterUnread =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
      connectUsers alice bob
      alice <##> bob
      connectUsers alice cath
      cath <##> alice

      let query = "{\"type\": \"filters\", \"favorite\": false, \"unread\": true}"

      -- no unread chats
      getChats_ alice query []

      -- 1 unread chat
      alice ##> "/_unread chat @2 on"
      alice <## "ok"
      getChats_ alice query [("@bob", "hey")]

      -- 1 unread chat, favorite chat not included
      alice ##> "/_settings @3 {\"enableNtfs\":\"all\",\"favorite\":true}"
      alice <## "ok"
      getChats_ alice query [("@bob", "hey")]

testFilterUnreadSilent :: HasCallStack => TestParams -> IO ()
testFilterUnreadSilent =
  testChatOpts2 testOpts {markRead = False} aliceProfile bobProfile $
    \alice bob -> do
      createGroup2 "team" alice bob
      let query = "{\"type\": \"filters\", \"favorite\": false, \"unread\": true}"

      bob ##> "/_send @2 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"working\"}, \"priority\": -1}]"
      bob <# "@alice working"
      alice <# "bob> working"
      bob ##> "/_send #1 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"working\"}, \"priority\": -1}]"
      bob <# "#team working"
      alice <# "#team bob> working"
      getChats_ alice query []
      unreadCounts alice `shouldReturn` [(1, 1), (1, 1)]
      chatUnreadCounts alice "#1" `shouldReturn` (1, 1)
      chatUnreadCounts alice "@2" `shouldReturn` (1, 1)

      bob #> "#team done"
      alice <# "#team bob> done"
      getChats_ alice query [("#team", "done")]
      unreadCounts alice `shouldReturn` [(2, 1), (1, 1)]
      chatUnreadCounts alice "#1" `shouldReturn` (2, 1)

      doneId <- lastItemId alice
      alice #$> ("/_read chat items #1 " <> doneId, id, "items read for chat")
      getChats_ alice query []
      unreadCounts alice `shouldReturn` [(1, 1), (1, 1)]
      alice #$> ("/_read chat @2", id, "ok")
      unreadCounts alice `shouldReturn` [(1, 1), (0, 0)]

testUsersUnreadSilent :: HasCallStack => TestParams -> IO ()
testUsersUnreadSilent =
  testChatOpts2 testOpts {markRead = False} aliceProfile bobProfile $
    \alice bob -> do
      createGroup2 "team" alice bob

      bob ##> "/_send @2 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"working\"}, \"priority\": -1}]"
      bob <# "@alice working"
      alice <# "bob> working"
      alice ##> "/users"
      alice <## "alice (Alice) (active)"

      bob #> "@alice done"
      alice <# "bob> done"
      alice ##> "/users"
      alice <## "alice (Alice) (active, unread: 1)"

      alice ##> "/_settings #1 {\"enableNtfs\":\"mentions\",\"favorite\":false}"
      alice <## "ok"
      bob ##> "/_send #1 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"working\"}, \"priority\": -1}]"
      bob <# "#team working"
      alice <# "#team bob> working <muted>"
      bob ##> "/_send #1 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"@alice check\"}, \"mentions\": {\"alice\": 1}, \"priority\": -1}]"
      bob <# "#team @alice check"
      alice <# "#team bob!> @alice check"
      alice ##> "/users"
      alice <## "alice (Alice) (active, unread: 2)"

testSupportScopeUnreadSilent :: HasCallStack => TestParams -> IO ()
testSupportScopeUnreadSilent =
  testChatOpts2 testOpts {markRead = False} aliceProfile bobProfile $
    \alice bob -> do
      createGroup2 "team" alice bob

      bob ##> "/_send #1(_support) json [{\"msgContent\": {\"type\": \"text\", \"text\": \"working\"}, \"priority\": -1}]"
      bob <# "#team (support) working"
      alice <# "#team (support: bob) bob> working"
      chatUnreadCounts alice "#1(_support:2)" `shouldReturn` (1, 1)

      bob ##> "/_send #1(_support) text done"
      bob <# "#team (support) done"
      alice <# "#team (support: bob) bob> done"
      chatUnreadCounts alice "#1(_support:2)" `shouldReturn` (2, 1)
      chatUnreadCounts alice "#1" `shouldReturn` (0, 0)

unreadCounts :: TestCC -> IO [(Int, Int)]
unreadCounts TestCC {chatController = cc} =
  sendChatCmdStr cc "/_get chats 1" >>= \case
    Right (CRApiChats _ cs) -> pure [(unreadCount, n) | AChat _ Chat {chatStats = ChatStats {unreadCount, unreadSilent = IntDef n}} <- cs]
    r -> fail $ show r

chatUnreadCounts :: TestCC -> String -> IO (Int, Int)
chatUnreadCounts TestCC {chatController = cc} chatRef =
  sendChatCmdStr cc ("/_get chat " <> chatRef <> " initial=10") >>= \case
    Right (CRApiChat _ (AChat _ Chat {chatStats = ChatStats {unreadCount, unreadSilent = IntDef n}}) _) -> pure (unreadCount, n)
    r -> fail $ show r

testFilterFavoriteOrUnread :: HasCallStack => TestParams -> IO ()
testFilterFavoriteOrUnread =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
      connectUsers alice bob
      alice <##> bob
      connectUsers alice cath
      cath <##> alice

      let query = "{\"type\": \"filters\", \"favorite\": true, \"unread\": true}"

      -- no favorite or unread chats
      getChats_ alice query []

      -- 1 unread chat
      alice ##> "/_unread chat @2 on"
      alice <## "ok"
      getChats_ alice query [("@bob", "hey")]

      -- 1 favorite chat
      alice ##> "/_unread chat @2 off"
      alice <## "ok"
      alice ##> "/_settings @3 {\"enableNtfs\":\"all\",\"favorite\":true}"
      alice <## "ok"
      getChats_ alice query [("@cath", "hey")]

      -- 1 unread chat, 1 favorite chat
      alice ##> "/_unread chat @2 on"
      alice <## "ok"
      getChats_ alice query [("@cath", "hey"), ("@bob", "hey")]

testPaginationAllChatTypes :: HasCallStack => TestParams -> IO ()
testPaginationAllChatTypes =
  testChat4 aliceProfile bobProfile cathProfile danProfile $
    \alice bob cath dan -> do
      ts1 <- iso8601Show <$> getCurrentTime

      -- @bob
      connectUsers alice bob
      alice <##> bob

      ts2 <- iso8601Show <$> getCurrentTime

      -- <@cath
      alice ##> "/ad"
      cLink <- getContactLink alice True
      cath ##> ("/c " <> cLink)
      alice <#? cath

      ts3 <- iso8601Show <$> getCurrentTime

      -- :3
      alice ##> "/c"
      _ <- getInvitation alice

      ts4 <- iso8601Show <$> getCurrentTime

      -- #team
      alice ##> "/g team"
      alice <## "group #team is created"
      alice <## "to add members use /a team <name> or /create link #team"

      ts5 <- iso8601Show <$> getCurrentTime

      -- @dan
      connectUsers alice dan
      alice <##> dan

      _ts6 <- iso8601Show <$> getCurrentTime

      -- \* (notes)
      createCCNoteFolder alice
      alice >* "psst"

      ts7 <- iso8601Show <$> getCurrentTime

      getChats_ alice "count=10" [("*", "psst"), ("@dan", "hey"), ("#team", "Chat with admins: on"), (":3", ""), ("@cath", "Audio/video calls: enabled"), ("@bob", "hey")]
      getChats_ alice "count=3" [("*", "psst"), ("@dan", "hey"), ("#team", "Chat with admins: on")]
      getChats_ alice ("after=" <> ts2 <> " count=2") [(":3", ""), ("@cath", "Audio/video calls: enabled")]
      getChats_ alice ("before=" <> ts5 <> " count=2") [("#team", "Chat with admins: on"), (":3", "")]
      getChats_ alice ("after=" <> ts3 <> " count=10") [("*", "psst"), ("@dan", "hey"), ("#team", "Chat with admins: on"), (":3", "")]
      getChats_ alice ("before=" <> ts4 <> " count=10") [(":3", ""), ("@cath", "Audio/video calls: enabled"), ("@bob", "hey")]
      getChats_ alice ("after=" <> ts1 <> " count=10") [("*", "psst"), ("@dan", "hey"), ("#team", "Chat with admins: on"), (":3", ""), ("@cath", "Audio/video calls: enabled"), ("@bob", "hey")]
      getChats_ alice ("before=" <> ts7 <> " count=10") [("*", "psst"), ("@dan", "hey"), ("#team", "Chat with admins: on"), (":3", ""), ("@cath", "Audio/video calls: enabled"), ("@bob", "hey")]
      getChats_ alice ("after=" <> ts7 <> " count=10") []
      getChats_ alice ("before=" <> ts1 <> " count=10") []

      let queryFavorite = "{\"type\": \"filters\", \"favorite\": true, \"unread\": false}"
      getChats_ alice queryFavorite []

      alice ##> "/_settings @2 {\"enableNtfs\":\"all\",\"favorite\":true}"
      alice <## "ok"
      alice ##> "/_settings #1 {\"enableNtfs\":\"all\",\"favorite\":true}"
      alice <## "ok"

      getChats_ alice queryFavorite [("#team", "Chat with admins: on"), ("@bob", "hey")]
      getChats_ alice ("before=" <> ts4 <> " count=1 " <> queryFavorite) [("@bob", "hey")]
      getChats_ alice ("before=" <> ts5 <> " count=1 " <> queryFavorite) [("#team", "Chat with admins: on")]
      getChats_ alice ("after=" <> ts1 <> " count=1 " <> queryFavorite) [("@bob", "hey")]
      getChats_ alice ("after=" <> ts4 <> " count=1 " <> queryFavorite) [("#team", "Chat with admins: on")]

      let queryUnread = "{\"type\": \"filters\", \"favorite\": false, \"unread\": true}"

      getChats_ alice queryUnread []
      getChats_ alice ("before=" <> ts2 <> " count=10 " <> queryUnread) []
      getChats_ alice ("after=" <> ts2 <> " count=10 " <> queryUnread) []

testRowsReactionsMentionsTags :: HasCallStack => TestParams -> IO ()
testRowsReactionsMentionsTags =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
      createGroup3 "team" alice bob cath
      threadDelay 1000000
      bob ##> "/_create tag {\"text\":\"work\"}"
      bob <## "[{\"chatTagId\":1,\"chatTagText\":\"work\"}]"
      bob ##> "/_create tag {\"text\":\"family\"}"
      bob <## "[{\"chatTagId\":1,\"chatTagText\":\"work\"},{\"chatTagId\":2,\"chatTagText\":\"family\"}]"
      bob ##> "/_tags @2 2,1"
      bob <## "chat tags updated"
      bob ##> "/_tags #1 2,1"
      bob <## "chat tags updated"

      alice #> "@bob hi"
      bob <# "alice> hi"
      bob ##> "+^ alice hi"
      bob <## "added 🚀"
      alice <# "bob> >> hi"
      alice <## "    + 🚀"
      bob ##> "+1 alice hi"
      bob <## "added 👍"
      alice <# "bob> >> hi"
      alice <## "    + 👍"

      alice #> "#team hello @bob"
      bob <# "#team alice!> hello @bob"
      cath <# "#team alice> hello @bob"
      cath ##> "+^ #team hello"
      cath <## "added 🚀"
      alice <# "#team cath> > alice hello @bob"
      alice <## "    + 🚀"
      bob <# "#team cath> > alice hello @bob"
      bob <## "    + 🚀"
      bob ##> "+1 #team hello"
      bob <## "added 👍"
      alice <# "#team bob> > alice hello @bob"
      alice <## "    + 👍"
      cath <# "#team bob> > alice hello @bob"
      cath <## "    + 👍"

      chatListRowsEqualChats bob
      chatListRowsEqualChats cath

testChatListRecordings :: HasCallStack => TestParams -> IO ()
testChatListRecordings ps = do
  events <- newTVarIO []
  withNewTestChatCfgOpts ps testCfg {chatHooks = defaultChatHooks {eventHook = Just $ \_ evt -> evt <$ recordItemEvent events evt}} testOpts {markRead = False} "alice" aliceProfile $ \alice ->
    withNewTestChat ps "bob" bobProfile $ \bob ->
      withNewTestChat ps "cath" cathProfile {fullName = T.pack "Catherine Smith"} $ \cath ->
        withNewTestChat ps "dan" danProfile $ \dan ->
          withNewTestChat ps "eve" eveProfile $ \eve ->
            withNewTestChat ps "biz" businessProfile $ \biz ->
              withRelay ps $ \relay -> do
                alice ##> "/c"
                _ <- getInvitation alice
                alice ##> "/_set alias :1 grace"
                alice <## "connection 1 alias updated: grace"
                connectUsers alice bob
                connectUsers alice cath
                connectUsers alice dan
                bobName <- showName bob
                cathName <- showName cath
                createGroup2' "team" alice (bob, GRAdmin) False
                addMember "team" alice cath GRAdmin
                cath ##> "/j team"
                concurrentlyN_
                  [ alice <## "#team: cath joined the group",
                    do
                      cath <## "#team: you joined the group"
                      cath <## ("#team: member " <> bobName <> " is connected"),
                    do
                      bob <## ("#team: alice added " <> cathName <> " to the group (connecting...)")
                      bob <## "#team: new member cath is connected"
                  ]
                createGroup2' "club" alice (bob, GRAdmin) False
                alice ##> "/_group 1 {\"displayName\": \"ops\", \"fullName\": \"Operations\"}"
                alice <## "group #ops (Operations) is created"
                alice <## "to add members use /a ops <name> or /create link #ops"
                fullAddMember "ops" "Operations" alice cath GRAdmin
                cath ##> "/j ops"
                concurrentlyN_
                  [ alice <## "#ops: cath joined the group",
                    cath <## "#ops: you joined the group"
                  ]
                biz ##> "/ad"
                bizLink <- getContactLink biz True
                biz ##> "/auto_accept on business"
                biz <## "auto_accept on, business"
                connectBusinessCustomer biz alice bizLink "alice" "Alice"
                relayLink <- setupRelay alice relay
                _ <- prepareChannel "news" alice relay
                alice ##> "/ad"
                aliceLink <- getContactLink alice True
                eve ##> ("/c " <> aliceLink)
                alice <#? eve
                withCCUser alice $ \user -> withCCTransaction alice $ \db ->
                  runExceptT (createContact db (storeCxt $ chatController alice) user frankProfile {contactLink = either error Just $ strDecode $ B.pack relayLink})
                    >>= either (fail . show) pure
                createCCNoteFolder alice
                alice >* "buy milk"
                alice ##> "/_settings @2 {\"enableNtfs\":\"all\",\"favorite\":true}"
                alice <## "ok"
                alice ##> "/_settings @3 {\"enableNtfs\":\"none\",\"favorite\":false}"
                alice <## "ok"
                alice ##> "/_settings #1 {\"enableNtfs\":\"mentions\",\"favorite\":false}"
                alice <## "ok"
                alice ##> "/_settings #3 {\"enableNtfs\":\"mentions\",\"favorite\":false}"
                alice <## "ok"
                alice ##> "/_set alias @3 kitty"
                alice <## "contact cath alias updated: kitty"
                alice ##> "/_set alias #3 night shift"
                alice <## "group #ops alias updated: night shift"
                alice ##> "/_create tag {\"text\":\"work\"}"
                alice <## "[{\"chatTagId\":1,\"chatTagText\":\"work\"}]"
                alice ##> "/_create tag {\"text\":\"friends\"}"
                alice <##. "[{\"chatTagId\":"
                alice ##> "/_tags @2 1"
                alice <## "chat tags updated"
                alice ##> "/_tags #1 1"
                alice <## "chat tags updated"
                alice ##> "/_tags #3 1"
                alice <## "chat tags updated"
                alice ##> "/_tags #2 2"
                alice <## "chat tags updated"
                dan #> "@alice bye"
                alice <# "dan> bye"
                alice ##> "/_delete @4 archive"
                alice <## "dan: contact is deleted"
                cath ##> "/_send #2 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"deploy\"}, \"priority\": 1}]"
                cath <# "#ops !! deploy"
                alice <# "#ops cath!!> deploy"
                bob ##> "/_send #2 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"working\"}, \"priority\": -1}]"
                bob <# "#club working"
                alice <# "#club bob> working"
                cath #> "@alice ping"
                alice <# "cath> ping <muted>"
                cath #> "#team morning"
                morningId <- lastItemId cath
                alice <# "#team cath> morning <muted>"
                bob <# "#team cath> morning"
                bob #> "#team @alice please review"
                alice <# "#team bob!> @alice please review"
                cath <# "#team bob> @alice please review"
                bob #> "@alice hi alice"
                alice <# "bob> hi alice"
                bob #> "@alice are you there?"
                alice <# "bob> are you there?"
                alice ##> "/_unread chat *1 on"
                alice <## "ok"
                alice ##> "/create user alisa"
                showActiveUser alice "alisa"
                connectUsers alice dan
                dan #> "@alisa hi alisa"
                alice <# "dan> hi alisa"
                alice ##> "/hide user my_password"
                alice <## "current user alisa:"
                alice <## "messages are hidden (use /tail to view)"
                alice <## "profile is hidden"
                alice ##> "/user alice"
                showActiveUser alice "alice (Alice)"
                apiFixture "chat-list/chats" alice [] FixtureRequests {frMarkdown = [], frUris = [], frCommands = ["/_get chats 1 pcc=on", "/users", "/_get tags 1"]}
                eventsFixture "chat-list/events" events $ do
                  bob #> "#club lunch?"
                  alice <# "#club bob> lunch?"
                  cath #> "@alice call me"
                  alice <# "cath> call me <muted>"
                  cath #> "#ops deploy done"
                  alice <# "#ops cath> deploy done <muted>"
                  cath ##> ("/_update item #1 " <> morningId <> " as_new=on json {\"msgContent\": {\"type\": \"text\", \"text\": \"morning again\"}, \"mentions\": {}, \"priority\": 0}")
                  cath <# "#team [edited] morning again"
                  alice <# "#team cath> [edited] morning again <muted>"
                  bob <# "#team cath> [edited] morning again"
                apiFixture "chat-list/sent" alice [] FixtureRequests {frMarkdown = [], frUris = [], frCommands = ["/_send @3 text call you later"]}
                cath <# "alice> call you later"
                dropOutputs [alice, bob, cath, dan, eve, biz, relay]
