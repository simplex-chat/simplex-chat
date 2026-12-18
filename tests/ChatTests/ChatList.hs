{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TupleSections #-}

module ChatTests.ChatList where

import ChatClient
import ChatTests.DBUtils
import ChatTests.Groups (chatListRowsEqualChats)
import ChatTests.Utils
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently_)
import Control.Concurrent.STM (atomically, readTVarIO, swapTVar)
import Control.Monad.Except (runExceptT)
import Control.Monad.Reader (runReaderT)
import qualified Data.Aeson as J
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.List (isInfixOf, isPrefixOf, nub, sort, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import qualified Data.Set as S
import Data.String (fromString)
import Data.Time.Clock (addUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Simplex.Chat.Controller (ChatConfig (..), ChatController (..), ChatError (ChatError), ChatErrorType (CEWindowNotFound), ChatResponse (CRApiChat, CRApiChats), Window (..))
import Simplex.Chat.Core (sendChatCmdStr)
import Simplex.Chat.Library.Commands (windowChange)
import Simplex.Chat.Library.Internal (chatStoreCxt)
import Simplex.Chat.Messages (AChat (..), Chat (..), ChatStats (..), ChatType (..))
import Simplex.Chat.Options (ChatOpts (..), CoreChatOpts (..))
import Simplex.Chat.Types (IntDef (..))
import Simplex.Chat.Types.Shared (GroupMemberRole (..))
import Simplex.Chat.Window (ChatKey (ChatKey), Dirty (Dirty), Frame (Frame), Marked (..), RowState (RowState), WindowChange (WindowChange), WindowId (WindowId), WindowState (WindowState), WindowUpdate (WindowUpdate), chatInfoKey, emptyWindowState, firstRows, heldAfterRead, noDirty, rowOrder, updateWindow)
import Simplex.Messaging.Agent.Store.Common (withTransaction)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Test.Hspec hiding (it)
import Test.QuickCheck (Args (..), Gen, choose, elements, forAll, isSuccess, quickCheckWithResult, stdArgs, vectorOf)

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
  describe "chat list window" chatListWindowTests

chatListWindowTests :: SpecWith TestParams
chatListWindowTests = do
  it "open equals the chat list" testWindowOpen
  it "pull without changes" testWindowNoChanges
  it "a message moves a chat to the top" testWindowMessageMoves
  it "range" testWindowRange
  it "counts and read" testWindowCountsRead
  it "a mark without a change" testWindowMarkNoChange
  it "deleted chat" testWindowDeletedChat
  it "pending connection becomes a contact" testWindowPendingConnection
  it "contact request by address" testWindowContactRequest
  it "request by a business address" testWindowBusinessRequest
  it "unread filter" testWindowUnreadFilter
  it "search filter" testWindowSearchFilter
  it "another profile" testWindowAnotherProfile
  it "expiration" testWindowExpiration
  it "equal chat_ts at the boundary" testWindowEqualTs
  it "support scope" testWindowSupportScope
  it "a failed command marks its chat" testWindowFailedCommand
  it "two windows" testWindowTwoWindows
  it "closed window" testWindowClosed
  it "versions" testWindowVersions
  it "a contact's profile in a group row" testWindowContactProfileInGroup
  it "joining a group by link" testWindowGroupLink
  it "frames folded from states equal the last state" $ \_ -> testWindowOrderProperty
  it "a frame read empties the dirty set, a mark during a build leaves the window pending" testWindowBuildMarks
  it "the first move at once, later moves within 2 s in one order change, sent items at once" testWindowMoves
  it "a new chat and a deleted chat while a move is pending" testWindowNewDeletedWhileMovePending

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

windowOpts :: ChatOpts
windowOpts = testOpts {markRead = False}

windowContacts :: HasCallStack => TestCC -> TestCC -> TestCC -> IO ()
windowContacts alice bob cath = do
  connectUsers alice bob
  bob #> "@alice hi"
  alice <# "bob> hi"
  connectUsers alice cath
  cath #> "@alice hi"
  alice <# "cath> hi"

windowFourContacts :: HasCallStack => TestCC -> TestCC -> TestCC -> TestCC -> IO ()
windowFourContacts alice bob cath dan = do
  windowContacts alice bob cath
  connectUsers alice dan
  dan #> "@alice hi"
  alice <# "dan> hi"

apiCmd :: HasCallStack => TestCC -> String -> IO ()
apiCmd TestCC {chatController = cc} s = sendChatCmdStr cc s >>= either (fail . show) (\_ -> pure ())

windowCmd :: String -> WindowId -> String -> String
windowCmd c (WindowId wId) args = c <> show wId <> args

rowUnread :: [Frame] -> String -> Maybe Int
rowUnread fs key = case [unreadCount | Frame _ changes <- fs, WindowChange _ rs _ <- changes, AChat _ Chat {chatInfo, chatStats = ChatStats {unreadCount}} <- rs, (chatKeyStr <$> chatInfoKey chatInfo) == Just key] of
  [] -> Nothing
  counts -> Just $ last counts

testWindowOpen :: HasCallStack => TestParams -> IO ()
testWindowOpen =
  testChatOpts3 windowOpts aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    windowContacts alice bob cath
    (_, f) <- openWindow alice "1 pcc=on count=10"
    frameShows [f] `shouldBe` (["@2", "@3"], Just ["@3", "@2"])
    rowsMatch alice [f]

testWindowNoChanges :: HasCallStack => TestParams -> IO ()
testWindowNoChanges =
  testChatOpts3 windowOpts aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    windowContacts alice bob cath
    (wId, _) <- openWindow alice "1 pcc=on count=10"
    quietPull alice wId (10 :: Int) `shouldReturn` True
  where
    quietPull cc wId n = do
      fs <- pullSettled cc wId
      f <- pullFrame cc wId
      if frameShows [f] == ([], Nothing) && frameVersion [f] == frameVersion fs
        then pure True
        else if n <= 1 then pure False else threadDelay 300000 >> quietPull cc wId (n - 1)

testWindowMessageMoves :: HasCallStack => TestParams -> IO ()
testWindowMessageMoves =
  testChatOpts3 windowOpts aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    windowContacts alice bob cath
    (wId, _) <- openWindow alice "1 pcc=on count=10"
    bob #> "@alice hello"
    alice <# "bob> hello"
    fs <- pullSettled alice wId
    frameShows fs `shouldBe` (["@2"], Just ["@2", "@3"])
    rowsMatch alice fs

testWindowRange :: HasCallStack => TestParams -> IO ()
testWindowRange =
  testChatOpts3 windowOpts aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    windowContacts alice bob cath
    (wId, f) <- openWindow alice "1 pcc=on count=1"
    frameShows [f] `shouldBe` (["@3"], Just ["@3"])
    bob #> "@alice hello"
    alice <# "bob> hello"
    fs1 <- pullSettled alice wId
    frameShows fs1 `shouldBe` (["@2"], Just ["@2"])
    apiCmd alice $ windowCmd "/_window range " wId " count=2"
    fs2 <- pullSettled alice wId
    frameShows fs2 `shouldBe` (["@3"], Just ["@2", "@3"])
    rowsMatch alice fs2
    apiCmd alice $ windowCmd "/_window range " wId " count=1"
    fs3 <- pullSettled alice wId
    frameShows fs3 `shouldBe` ([], Just ["@2"])

testWindowCountsRead :: HasCallStack => TestParams -> IO ()
testWindowCountsRead =
  testChatOpts3 windowOpts aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    windowContacts alice bob cath
    apiCmd alice "/_read chat @2"
    (wId, _) <- openWindow alice "1 pcc=on count=10"
    bob #> "@alice 1"
    alice <# "bob> 1"
    bob #> "@alice 2"
    alice <# "bob> 2"
    fs1 <- pullSettled alice wId
    frameShows fs1 `shouldBe` (["@2"], Just ["@2", "@3"])
    rowUnread fs1 "@2" `shouldBe` Just 2
    rowsMatch alice fs1
    apiCmd alice "/_read chat @2"
    fs2 <- pullSettled alice wId
    frameShows fs2 `shouldBe` (["@2"], Nothing)
    rowUnread fs2 "@2" `shouldBe` Just 0
    rowsMatch alice fs2

testWindowMarkNoChange :: HasCallStack => TestParams -> IO ()
testWindowMarkNoChange =
  testChatOpts3 windowOpts aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    windowContacts alice bob cath
    (wId, _) <- openWindow alice "1 pcc=on count=10"
    fs0 <- pullSettled alice wId
    apiCmd alice "/_get code @2"
    fs <- pullSettled alice wId
    frameShows fs `shouldBe` ([], Nothing)
    (frameVersion fs > frameVersion fs0) `shouldBe` True

testWindowDeletedChat :: HasCallStack => TestParams -> IO ()
testWindowDeletedChat =
  testChatOpts3 windowOpts aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    windowContacts alice bob cath
    (wId, _) <- openWindow alice "1 pcc=on count=10"
    apiCmd alice "/_delete @3 full notify=off"
    fs <- pullSettled alice wId
    frameShows fs `shouldBe` ([], Just ["@2"])

testWindowPendingConnection :: HasCallStack => TestParams -> IO ()
testWindowPendingConnection =
  testChatOpts2 windowOpts aliceProfile bobProfile $ \alice bob -> do
    (wId, f) <- openWindow alice "1 pcc=on count=10"
    frameShows [f] `shouldBe` ([], Just [])
    alice ##> "/c"
    inv <- getInvitation alice
    fs1 <- pullSettled alice wId
    case frameShows fs1 of
      ([k], Just [k']) | k == k' && take 1 k == ":" -> pure ()
      r -> expectationFailure $ show r
    bob ##> ("/c " <> inv)
    bob <## "confirmation sent!"
    concurrently_
      (bob <## "alice (Alice): contact is connected")
      (alice <## "bob (Bob): contact is connected")
    fs2 <- pullSettled alice wId
    frameShows fs2 `shouldBe` (["@2"], Just ["@2"])
    rowsMatch alice fs2

testWindowContactRequest :: HasCallStack => TestParams -> IO ()
testWindowContactRequest =
  testChatOpts2 testOptsNoFullLinks {markRead = False} aliceProfile bobProfile $ \alice bob -> do
    alice ##> "/ad"
    cLink <- getContactLink_ alice True
    alice <// 100000
    (wId, _) <- openWindow alice "1 pcc=on count=10"
    bob ##> ("/c " <> cLink)
    alice <#? bob
    fs1 <- pullSettled alice wId
    frameShows fs1 `shouldBe` (["@2"], Just ["@2"])
    alice ##> "/ac bob"
    alice <## "bob (Bob): accepting contact request, you can send messages to contact"
    concurrently_
      (bob <## "alice (Alice): contact is connected")
      (alice <## "bob (Bob): contact is connected")
    fs2 <- pullSettled alice wId
    frameShows fs2 `shouldBe` (["@2"], Nothing)
    rowsMatch alice fs2

testWindowBusinessRequest :: HasCallStack => TestParams -> IO ()
testWindowBusinessRequest =
  testChatOpts2 windowOpts businessProfile bobProfile $ \biz bob -> do
    biz ##> "/ad"
    cLink <- getContactLink biz True
    biz ##> "/auto_accept on business"
    biz <## "auto_accept on, business"
    (wId, _) <- openWindow biz "1 pcc=on count=10"
    bob ##> ("/c " <> cLink)
    bob <## "connection request sent!"
    biz <## "#bob (Bob): accepting business address request..."
    fs1 <- pullSettled biz wId
    frameShows fs1 `shouldBe` (["#1"], Just ["#1"])
    bob <## "#biz: joining the group..."
    bob <## "#biz: you joined the group"
    biz <## "#bob: bob_1 joined the group"
    fs2 <- pullSettled biz wId
    frameShows (fs1 <> fs2) `shouldBe` (["#1"], Just ["#1"])
    rowsMatch biz (fs1 <> fs2)

testWindowUnreadFilter :: HasCallStack => TestParams -> IO ()
testWindowUnreadFilter =
  testChatOpts3 windowOpts aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    windowContacts alice bob cath
    apiCmd alice "/_read chat @2"
    apiCmd alice "/_read chat @3"
    (wId, f) <- openWindow alice "1 pcc=on count=10 {\"type\": \"filters\", \"favorite\": false, \"unread\": true}"
    frameShows [f] `shouldBe` ([], Just [])
    apiCmd alice "/_unread chat @2 on"
    fs1 <- pullSettled alice wId
    frameShows fs1 `shouldBe` (["@2"], Just ["@2"])
    apiCmd alice "/_unread chat @2 off"
    fs2 <- pullSettled alice wId
    frameShows fs2 `shouldBe` ([], Just [])

testWindowSearchFilter :: HasCallStack => TestParams -> IO ()
testWindowSearchFilter =
  testChatOpts3 windowOpts aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    windowContacts alice bob cath
    (wId, f) <- openWindow alice "1 pcc=on count=10 {\"type\": \"search\", \"search\": \"bobby\"}"
    frameShows [f] `shouldBe` ([], Just [])
    apiCmd alice "/_set alias @3 bobby"
    fs <- pullSettled alice wId
    frameShows fs `shouldBe` (["@3"], Just ["@3"])

testWindowAnotherProfile :: HasCallStack => TestParams -> IO ()
testWindowAnotherProfile =
  testChatOpts3 windowOpts aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    windowContacts alice bob cath
    (wId, _) <- openWindow alice "1 pcc=on count=10"
    _ <- pullSettled alice wId
    alice ##> "/create user alisa"
    showActiveUser alice "alisa"
    connectUsers alice bob
    bob #> "@alisa hello"
    alice <# "bob> hello"
    fs <- pullSettled alice wId
    frameShows fs `shouldBe` ([], Nothing)

testWindowExpiration :: HasCallStack => TestParams -> IO ()
testWindowExpiration =
  testChatCfgOpts2 testCfg {initialCleanupManagerDelay = 0, cleanupManagerStepDelay = 0, ciExpirationInterval = 500000} windowOpts aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    bob #> "@alice hi"
    alice <# "bob> hi"
    alice #$> ("/_ttl 1 86400", id, "ok")
    (wId, _) <- openWindow alice "1 pcc=on count=10"
    _ <- pullSettled alice wId
    let TestCC {chatController = cc} = alice
    past <- addUTCTime (-172800) <$> getCurrentTime
    withTransaction (chatStore cc) $ \db -> DB.execute db (fromString "UPDATE chat_items SET item_ts = ?, created_at = ? WHERE contact_id = 2") (past, past)
    row <- bobRow cc
    shouldEventuallyReturn ((/= row) <$> bobRow cc) True
    fs <- pullSettled alice wId
    frameShows fs `shouldBe` (["@2"], Nothing)
    rowsMatch alice fs
  where
    bobRow cc = (>>= lookup (ChatKey CTDirect 2)) <$> chatListRows cc

testWindowEqualTs :: HasCallStack => TestParams -> IO ()
testWindowEqualTs =
  testChatOpts4 windowOpts aliceProfile bobProfile cathProfile danProfile $ \alice bob cath dan -> do
    windowFourContacts alice bob cath dan
    withCCTransaction alice $ \db -> DB.execute_ db (fromString "UPDATE contacts SET chat_ts = (SELECT chat_ts FROM contacts WHERE contact_id = 4) WHERE contact_id IN (2, 3)")
    (wId, f) <- openWindow alice "1 pcc=on count=2"
    frameShows [f] `shouldBe` (["@3", "@4"], Just ["@4", "@3"])
    apiCmd alice "/_delete @4 full notify=off"
    fs <- pullSettled alice wId
    frameShows fs `shouldBe` (["@2"], Just ["@3", "@2"])

testWindowSupportScope :: HasCallStack => TestParams -> IO ()
testWindowSupportScope =
  testChatOpts2 windowOpts aliceProfile bobProfile $ \alice bob -> do
    createGroup2 "team" alice bob
    (wId, _) <- openWindow alice "1 pcc=on count=10"
    threadDelay 300000
    _ <- pullSettled alice wId
    bob ##> "/_send #1(_support) text hello"
    bob <# "#team (support) hello"
    alice <# "#team (support: bob) bob> hello"
    fs <- pullSettled alice wId
    fst (frameShows fs) `shouldBe` ["#1"]
    rowsMatch alice fs

testWindowFailedCommand :: HasCallStack => TestParams -> IO ()
testWindowFailedCommand =
  testChatOpts3 windowOpts aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    windowContacts alice bob cath
    alice ##> "/g team"
    alice <## "group #team is created"
    alice <## "to add members use /a team <name> or /create link #team"
    (wId, _) <- openWindow alice "1 pcc=on count=10"
    fs0 <- pullSettled alice wId
    let TestCC {chatController = cc} = alice
    sendChatCmdStr cc "/_delete #1 full notice={\"ttl\":86400}" >>= \case
      Left _ -> pure ()
      r -> expectationFailure $ show r
    fs <- pullSettled alice wId
    frameShows fs `shouldBe` ([], Nothing)
    (frameVersion fs > frameVersion fs0) `shouldBe` True

testWindowTwoWindows :: HasCallStack => TestParams -> IO ()
testWindowTwoWindows =
  testChatOpts3 windowOpts aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    windowContacts alice bob cath
    (w1, _) <- openWindow alice "1 pcc=on count=1"
    (w2, _) <- openWindow alice "1 pcc=on count=10"
    bob #> "@alice hello"
    alice <# "bob> hello"
    fs1 <- pullSettled alice w1
    frameShows fs1 `shouldBe` (["@2"], Just ["@2"])
    fs2 <- pullSettled alice w2
    frameShows fs2 `shouldBe` (["@2"], Just ["@2", "@3"])

testWindowClosed :: HasCallStack => TestParams -> IO ()
testWindowClosed =
  testChatOpts3 windowOpts aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    windowContacts alice bob cath
    (wId, _) <- openWindow alice "1 pcc=on count=10"
    apiCmd alice $ windowCmd "/_window close " wId ""
    let TestCC {chatController = cc} = alice
    sendChatCmdStr cc (windowCmd "/_frame " wId "") >>= \case
      Left (ChatError (CEWindowNotFound wId')) -> wId' `shouldBe` wId
      r -> expectationFailure $ show r

testWindowVersions :: HasCallStack => TestParams -> IO ()
testWindowVersions =
  testChatOpts3 windowOpts aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    windowContacts alice bob cath
    (wId, f) <- openWindow alice "1 pcc=on count=10"
    bob #> "@alice 1"
    alice <# "bob> 1"
    fs1 <- pullSettled alice wId
    apiCmd alice "/_get code @2"
    fs2 <- pullSettled alice wId
    apiCmd alice "/_read chat @2"
    fs3 <- pullSettled alice wId
    let vs = map (frameVersion . pure) (f : fs1 <> fs2 <> fs3)
    vs `shouldBe` sort vs

testWindowContactProfileInGroup :: HasCallStack => TestParams -> IO ()
testWindowContactProfileInGroup =
  testChatOpts2 windowOpts aliceProfile bobProfile $ \alice bob -> do
    createGroup2 "team" alice bob
    bob #> "#team hello"
    alice <# "#team bob> hello"
    (wId, _) <- openWindow alice "1 pcc=on count=10"
    threadDelay 300000
    _ <- pullSettled alice wId
    bob ##> "/p robert"
    bob <##. "user profile is changed to robert"
    alice <## "contact bob changed to robert"
    alice <## "use @robert <message> to send messages"
    fs <- pullSettled alice wId
    let (keys, _) = frameShows fs
    ("@2" `elem` keys, "#1" `elem` keys) `shouldBe` (True, True)
    rowsMatch alice fs
    fmap (isInfixOf "\"displayName\":\"robert\"" . LB.unpack . J.encode) (M.lookup (ChatKey CTGroup 1) $ frameRows fs) `shouldBe` Just True

testWindowGroupLink :: HasCallStack => TestParams -> IO ()
testWindowGroupLink =
  testChatOpts2 testOptsNoFullLinks {markRead = False} aliceProfile bobProfile $ \alice bob -> do
    alice ##> "/g team"
    alice <## "group #team is created"
    alice <## "to add members use /a team <name> or /create link #team"
    alice ##> "/set history #team off"
    alice <## "updated group preferences:"
    alice <## "Recent history: off"
    alice ##> "/create link #team"
    gLink <- getGroupLink_ alice "team" GRMember True
    alice <// 100000
    (wId, _) <- openWindow bob "1 pcc=on count=10"
    bob ##> ("/c " <> gLink)
    bob <## "connection request sent!"
    fs1 <- pullSettled bob wId
    alice <## "bob (Bob): accepting request to join group #team..."
    concurrentlyN_
      [ alice <## "#team: bob joined the group",
        do
          bob <## "#team: joining the group..."
          bob <## "#team: you joined the group"
      ]
    fs2 <- pullSettled bob wId
    snd (frameShows $ fs1 <> fs2) `shouldBe` Just ["#1"]
    rowsMatch bob fs2

testWindowOrderProperty :: IO ()
testWindowOrderProperty = do
  r <- quickCheckWithResult stdArgs {maxSuccess = 500, chatty = False} $ forAll genStates foldsToLastState
  isSuccess r `shouldBe` True
  where
    genStates :: Gen (Int, [M.Map ChatKey RowState])
    genStates = (,) <$> choose (1, 8) <*> (choose (2, 6) >>= (`vectorOf` genState))
    genState = do
      keys <- nub <$> (choose (0, 20) >>= (`vectorOf` genKey))
      M.fromList <$> mapM (\k -> (k,) <$> genRow) keys
    genKey = ChatKey <$> elements [CTDirect, CTGroup, CTLocal, CTContactRequest, CTContactConnection] <*> choose (1, 6)
    genRow = RowState <$> (posixSecondsToUTCTime . fromIntegral <$> choose (0 :: Int, 8)) <*> (B.pack . show <$> choose (0 :: Int, 2))

foldsToLastState :: (Int, [M.Map ChatKey RowState]) -> Bool
foldsToLastState (n, states) = case states of
  [] -> True
  s0 : ss ->
    let WindowUpdate changed0 order0 w0 = updateWindow t0 S.empty (firstRows n s0) emptyWindowState
     in go t0 w0 (applyChange (M.empty, []) (changedOf (firstRows n s0) changed0) order0) s0 ss
  where
    t0 = posixSecondsToUTCTime 1000
    go t w copy prev = \case
      [] ->
        let WindowState held _ _ _ = w
            WindowUpdate changedSelf orderSelf _ = updateWindow t S.empty held w
         in copyList copy == sortOn rowOrder (M.toList $ firstRows n prev) && null changedSelf && isNothing orderSelf
      next : rest ->
        let WindowState held _ _ _ = w
            marked = S.fromList [k | k <- S.toList (M.keysSet prev <> M.keysSet next), M.lookup k prev /= M.lookup k next]
            held' = fromMaybe (firstRows n next) $ heldAfterRead n marked held (M.restrictKeys next marked)
            t' = addUTCTime 3 t
            WindowUpdate changed order_ w' = updateWindow t' S.empty held' w
         in go t' w' (applyChange copy (changedOf held' changed) order_) next rest
    changedOf held = mapMaybe (\k -> (k,) <$> M.lookup k held)
    applyChange (m, ks) changed order_ =
      let m' = M.union (M.fromList changed) m
          ks' = fromMaybe ks order_
       in (M.restrictKeys m' (S.fromList ks'), ks')
    copyList (m, ks) = mapMaybe (\k -> (k,) <$> M.lookup k m) ks

testWindowBuildMarks :: HasCallStack => TestParams -> IO ()
testWindowBuildMarks =
  testChatOpts3 windowOpts aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    windowContacts alice bob cath
    let TestCC {chatController = cc} = alice
    (wId, _) <- openWindow alice "1 pcc=on count=10"
    Just w@Window {dirty} <- M.lookup wId <$> readTVarIO (windows cc)
    let dirtyKeys =
          readTVarIO dirty >>= \(Dirty marked _) -> pure $ case marked of
            MChats ks -> map chatKeyStr $ S.toList ks
            MRange -> ["range"]
        dirtyChats = filter (not . isPrefixOf ":") <$> dirtyKeys
    threadDelay 500000
    _ <- pullSettled alice wId
    bob #> "@alice 1"
    alice <# "bob> 1"
    threadDelay 500000
    dirtyChats `shouldReturn` ["@2"]
    _ <- pullFrame alice wId
    dirtyKeys `shouldReturn` []
    bob #> "@alice 2"
    alice <# "bob> 2"
    threadDelay 500000
    d <- atomically $ swapTVar dirty noDirty
    cath #> "@alice 3"
    alice <# "cath> 3"
    threadDelay 500000
    runReaderT (runExceptT $ chatStoreCxt >>= \cxt -> windowChange cxt wId w d) cc >>= \case
      Right (Just (WindowChange _ rs _)) -> map (fmap chatKeyStr . aChatKey) rs `shouldBe` [Just "@2"]
      r -> expectationFailure $ show r
    dirtyChats `shouldReturn` ["@3"]
    fs <- pullSettled alice wId
    fst (frameShows fs) `shouldBe` ["@3"]
  where
    aChatKey (AChat _ Chat {chatInfo}) = chatInfoKey chatInfo

testWindowMoves :: HasCallStack => TestParams -> IO ()
testWindowMoves =
  testChatOpts4 windowOpts aliceProfile bobProfile cathProfile danProfile $ \alice bob cath dan -> do
    windowFourContacts alice bob cath dan
    (wId, f) <- openWindow alice "1 pcc=on count=10"
    frameShows [f] `shouldBe` (["@2", "@3", "@4"], Just ["@4", "@3", "@2"])
    threadDelay 300000
    _ <- pullSettled alice wId
    bob #> "@alice 1"
    alice <# "bob> 1"
    fs1 <- pullSettled alice wId
    frameShows fs1 `shouldBe` (["@2"], Just ["@2", "@4", "@3"])
    cath #> "@alice 2"
    alice <# "cath> 2"
    dan #> "@alice 3"
    alice <# "dan> 3"
    fs2 <- pullSettled alice wId
    frameShows fs2 `shouldBe` (["@3", "@4"], Nothing)
    threadDelay 2100000
    fs3 <- pullSettled alice wId
    frameShows fs3 `shouldBe` ([], Just ["@4", "@3", "@2"])
    alice #> "@bob 4"
    bob <# "alice> 4"
    fs4 <- pullSettled alice wId
    frameShows fs4 `shouldBe` (["@2"], Just ["@2", "@4", "@3"])

testWindowNewDeletedWhileMovePending :: HasCallStack => TestParams -> IO ()
testWindowNewDeletedWhileMovePending =
  testChatOpts4 windowOpts aliceProfile bobProfile cathProfile danProfile $ \alice bob cath dan -> do
    windowFourContacts alice bob cath dan
    (wId, _) <- openWindow alice "1 pcc=on count=10"
    threadDelay 300000
    _ <- pullSettled alice wId
    bob #> "@alice 1"
    alice <# "bob> 1"
    fs1 <- pullSettled alice wId
    frameShows fs1 `shouldBe` (["@2"], Just ["@2", "@4", "@3"])
    cath #> "@alice 2"
    alice <# "cath> 2"
    apiCmd alice "/_delete @4 full notify=off"
    alice ##> "/c"
    _ <- getInvitation alice
    fs2 <- pullSettled alice wId
    pccKey <- case frameShows fs2 of
      (["@3", k], Just [k', "@2", "@3"]) | k == k' && take 1 k == ":" -> pure k
      r -> expectationFailure (show r) >> pure ""
    threadDelay 2100000
    fs3 <- pullSettled alice wId
    frameShows fs3 `shouldBe` ([], Just [pccKey, "@3", "@2"])
