{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# OPTIONS_GHC -fno-warn-ambiguous-fields #-}

module ProtocolTests where

import Control.Monad (forM_)
import qualified Data.Aeson as J
import Data.ByteString.Char8 (ByteString)
import qualified Data.ByteString.Char8 as B
import Data.List (isInfixOf)
import qualified Data.List.NonEmpty as L
import Data.Maybe (fromMaybe, isJust)
import Data.Time.Clock.System (SystemTime (..), systemToUTCTime)
import Simplex.Chat.Call
import Simplex.Chat.Library.Internal (decodeLinkUserData, encodeShortLinkData)
import Simplex.Chat.Protocol
import Simplex.Chat.Store.Groups (admittedMember)
import Simplex.Chat.Types
import Simplex.Chat.Types.Preferences
import Simplex.Chat.Types.Shared
import Simplex.Chat.Types.UITheme (ChatLayout (..))
import Simplex.Messaging.Agent.Protocol
import Simplex.Messaging.Compression (compress1)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.Ratchet
import Simplex.Messaging.Encoding (smpEncode)
import Simplex.Messaging.Encoding.String (strDecode)
import Simplex.Messaging.Protocol (EntityId (..), supportedSMPClientVRange)
import Simplex.Messaging.ServiceScheme
import Simplex.Messaging.Version
import Test.Hspec

protocolTests :: Spec
protocolTests = do
  decodeChatMessageTest
  shortLinkDataTests
  batchLimitTests
  forwardDepthTests
  preferencesJSONTests
  connectTargetTests
  groupEventPolicyTests
  groupEventAuthorTests
  memberTransitionTests

memberTransitionTests :: Spec
memberTransitionTests = describe "member status transitions" $ do
  forM_ rules $ \(t, from, to) ->
    it (show t) $ do
      memberTransitionRule t `shouldBe` MemberTransitionRule from to
      forM_ (L.toList every) $ \s -> memberTransitionAllowed t s `shouldBe` (s `elem` from)
  it "transitions that start also from their own status" $
    [t | (t, from, to) <- rules, to `elem` from] `shouldBe` repeatable
  it "admitted members have a current status" $
    forM_ (L.toList every) $ \s ->
      isJust (admittedMember (testMember GRMember GCInviteeMember) {memberStatus = s}) `shouldBe` memberCurrent' s
  where
    rules :: [(MemberTransition, L.NonEmpty GroupMemberStatus, GroupMemberStatus)]
    rules =
      [ (MTInvitationAccepted, [GSMemInvited, GSMemAccepted], GSMemAccepted),
        (MTJoinFailed, [GSMemAccepted], GSMemInvited),
        (MTLinkInvited GAAccepted, linkInvited, GSMemAccepted),
        (MTLinkInvited GAPendingApproval, linkInvited, GSMemPendingApproval),
        (MTLinkInvited GAPendingReview, linkInvited, GSMemPendingReview),
        (MTLinkRejected, [GSMemUnknown, GSMemRejected], GSMemRejected),
        (MTRejoined GAAccepted, rejoined, GSMemAccepted),
        (MTRejoined GAPendingApproval, rejoined, GSMemPendingApproval),
        (MTRejoined GAPendingReview, rejoined, GSMemPendingReview),
        (MTConnected, [GSMemAccepted, GSMemIntroInvited, GSMemAnnounced, GSMemConnected], GSMemConnected),
        (MTApproved, [GSMemPendingApproval], GSMemConnected),
        (MTReviewed, [GSMemPendingReview], GSMemConnected),
        (MTReviewedAnnounced, [GSMemPendingReview], GSMemAnnounced),
        (MTReviewRequested, [GSMemPendingApproval], GSMemPendingReview),
        (MTAccepted, every, GSMemConnected),
        (MTAcceptedAnnounced, every, GSMemAnnounced),
        (MTAdmitted, every, GSMemConnected),
        (MTAdmittedForReview, every, GSMemPendingReview),
        (MTAnnounced, [GSMemUnknown], GSMemAnnounced),
        (MTAnnouncedForReview, [GSMemUnknown], GSMemPendingReview),
        (MTIntroducedByRelay, [GSMemUnknown, GSMemIntroduced, GSMemAnnounced], GSMemIntroduced),
        (MTIntroInvited, [GSMemIntroduced, GSMemAnnounced, GSMemUnknown], GSMemIntroInvited),
        (MTRelayRejected, [GSMemInvited], GSMemLeft),
        (MTLeft, [GSMemUnknown, GSMemPendingApproval, GSMemPendingReview, GSMemIntroduced, GSMemIntroInvited, GSMemAccepted, GSMemAnnounced, GSMemConnected, GSMemComplete, GSMemCreator], GSMemLeft),
        (MTRemoved, [GSMemRejected, GSMemRemoved, GSMemLeft, GSMemUnknown, GSMemInvited, GSMemPendingApproval, GSMemPendingReview, GSMemIntroduced, GSMemIntroInvited, GSMemAccepted, GSMemAnnounced, GSMemConnected, GSMemComplete, GSMemCreator], GSMemRemoved),
        (MTGroupDeleted, [GSMemPendingApproval, GSMemPendingReview, GSMemConnected, GSMemComplete, GSMemCreator], GSMemGroupDeleted)
      ]
    linkInvited = [GSMemUnknown, GSMemAccepted, GSMemPendingApproval, GSMemPendingReview, GSMemRejected]
    rejoined = [GSMemUnknown, GSMemAccepted, GSMemConnected]
    every = [minBound .. maxBound]
    repeatable =
      [ MTInvitationAccepted,
        MTLinkInvited GAAccepted,
        MTLinkInvited GAPendingApproval,
        MTLinkInvited GAPendingReview,
        MTLinkRejected,
        MTRejoined GAAccepted,
        MTConnected,
        MTAccepted,
        MTAcceptedAnnounced,
        MTAdmitted,
        MTAdmittedForReview,
        MTIntroducedByRelay,
        MTRemoved
      ]

groupEventAuthorTests :: Spec
groupEventAuthorTests = describe "group event author" $
  forM_ allowedSenders $ \(author, allowed) ->
    it (show author) $
      map fst (filter (eventAuthorAllowed author . snd) senders) `shouldBe` allowed
  where
    allowedSenders :: [(EventAuthor, [String])]
    allowedSenders =
      [ (AuthorMember, ["owner", "admin", "member", "host", "invitee", "relay"]),
        (AuthorMemberOrChannel, ["owner", "admin", "member", "host", "invitee", "relay", "channel"]),
        (AuthorOwner, ["owner"]),
        (AuthorHost, ["host"]),
        (AuthorInvitee, ["invitee"]),
        (AuthorRelay, ["relay"]),
        (AuthorRole GRAdmin, ["owner", "admin"]),
        (AuthorRefused, [])
      ]
    senders :: [(String, Maybe GroupMember)]
    senders =
      [ ("owner", Just $ testMember GROwner GCPostMember),
        ("admin", Just $ testMember GRAdmin GCPostMember),
        ("member", Just $ testMember GRMember GCPostMember),
        ("host", Just $ testMember GRMember GCHostMember),
        ("invitee", Just $ testMember GRMember GCInviteeMember),
        ("relay", Just $ testMember GRRelay GCPostMember),
        ("channel", Nothing)
      ]

testMember :: GroupMemberRole -> GroupMemberCategory -> GroupMember
testMember r c =
  GroupMember
    { groupMemberId = 2,
      groupId = 1,
      indexInGroup = 1,
      memberId = MemberId "bob",
      memberRole = r,
      memberCategory = c,
      memberStatus = GSMemConnected,
      memberSettings = defaultMemberSettings,
      blockedByAdmin = False,
      invitedBy = IBUnknown,
      invitedByGroupMemberId = Nothing,
      localDisplayName = "bob",
      memberProfile = toLocalProfile 1 (profileFromName "bob") "" epoch Nothing Nothing,
      memberContactId = Nothing,
      memberContactProfileId = 1,
      activeConn = Nothing,
      memberChatVRange = supportedChatVRange,
      createdAt = epoch,
      updatedAt = epoch,
      supportChat = Nothing,
      memberPubKey = Nothing,
      relayLink = Nothing,
      memberVerifiedCode = Nothing,
      memberBadgeProof = NoJSON Nothing
    }
  where
    epoch = systemToUTCTime $ MkSystemTime 0 0

groupEventPolicyTests :: Spec
groupEventPolicyTests = describe "group event policy" $
  forM_ policies $ \(ACMEventTag _ t, peerPolicy, relaysPolicy) ->
    it (show t) $ do
      eventPolicy GKPeer t `shouldBe` peerPolicy
      eventPolicy GKRelays t `shouldBe` relaysPolicy
  where
    policies :: [(ACMEventTag, EventPolicy, EventPolicy)]
    policies =
      [ both XMsgNew_ $ EventPolicy AuthorMemberOrChannel RouteDirectOrForwarded SigSignable,
        both XMsgFileDescr_ $ EventPolicy AuthorMemberOrChannel RouteDirectOrForwarded SigNone,
        both XMsgUpdate_ $ EventPolicy AuthorMemberOrChannel RouteDirectOrForwarded SigSignable,
        both XMsgDel_ $ EventPolicy AuthorMemberOrChannel RouteDirectOrForwarded SigSignable,
        both XMsgDeleted_ refused,
        both XMsgReact_ $ EventPolicy AuthorMember RouteDirectOrForwarded SigNone,
        both XFile_ refused,
        both XFileAcpt_ refused,
        both XFileAcptInv_ $ directOnly AuthorMember,
        both XFileCancel_ $ EventPolicy AuthorMemberOrChannel RouteDirectOrForwarded SigNone,
        both XInfo_ $ EventPolicy AuthorMember RouteDirectOrForwarded SigRequiredKnownKey,
        both XContact_ refused,
        both XMember_ refused,
        both XDirectDel_ refused,
        (jsonTag XGrpInv_, directOnly AuthorMember, refused),
        both XGrpAcpt_ refused,
        both XGrpLinkInv_ refused,
        both XGrpLinkReject_ refused,
        both XGrpLinkMem_ $ EventPolicy AuthorMember RouteDirect SigRequired,
        both XGrpLinkAcpt_ $ directOnly AuthorMember,
        both XGrpRelayInv_ $ EventPolicy AuthorRefused RouteDirect SigRequired,
        both XGrpRelayAcpt_ refused,
        both XGrpRelayTest_ refused,
        both XGrpRelayNew_ $ EventPolicy AuthorOwner RouteDirectOrForwarded SigRequired,
        both XGrpRelayReject_ refused,
        both XGrpRelayCap_ $ directOnly AuthorRelay,
        both XGrpMemNew_ $ EventPolicy AuthorMember RouteDirectOrForwarded SigNone,
        both XGrpMemIntro_ $ directOnly AuthorHost,
        both XGrpMemInv_ $ directOnly AuthorInvitee,
        both XGrpMemFwd_ $ directOnly AuthorMember,
        both XGrpMemInfo_ refused,
        both XGrpMemRole_ $ EventPolicy AuthorMember RouteDirectOrForwarded SigRequired,
        both XGrpMemRestrict_ $ EventPolicy AuthorMember RouteDirectOrForwarded SigRequired,
        both XGrpMemCon_ $ directOnly AuthorMember,
        both XGrpMemConAll_ refused,
        both XGrpMemDel_ $ EventPolicy AuthorMember RouteDirectOrForwarded SigRequired,
        both XGrpLeave_ $ EventPolicy AuthorMember RouteDirectOrForwarded SigRequiredKnownKey,
        both XGrpDel_ $ EventPolicy AuthorOwner RouteDirectOrForwarded SigRequired,
        both XGrpInfo_ $ EventPolicy AuthorOwner RouteDirectOrForwarded SigRequired,
        both XGrpPrefs_ $ EventPolicy AuthorOwner RouteDirectOrForwarded SigRequired,
        both XGrpDirectInv_ $ directOnly AuthorMember,
        both XGrpRoster_ $ EventPolicy AuthorOwner RouteDirectOrForwarded SigRequired,
        both XGrpRosterAck_ $ directOnly AuthorMember,
        both XGrpRosterRequest_ $ directOnly AuthorMember,
        (jsonTag XGrpMsgForward_, directOnly $ AuthorRole GRAdmin, directOnly AuthorRelay),
        both XInfoProbe_ $ directOnly AuthorMember,
        both XInfoProbeCheck_ $ directOnly AuthorMember,
        both XInfoProbeOk_ $ directOnly AuthorMember,
        both XCallInv_ refused,
        both XCallOffer_ refused,
        both XCallAnswer_ refused,
        both XCallExtra_ refused,
        both XCallEnd_ refused,
        both XOk_ refused,
        both (XUnknown_ "x.test") refused,
        (ACMEventTag SBinary BFileChunk_, directOnly AuthorMember, directOnly AuthorMember)
      ]
    jsonTag = ACMEventTag SJson
    both t p = (jsonTag t, p, p)
    directOnly author = EventPolicy author RouteDirect SigNone
    refused = directOnly AuthorRefused

connectTargetTests :: Spec
connectTargetTests = describe "Connect target" $
  it "parses a name link without the slash after the scheme" $ do
    let target = ACTarget SCMContact $ CTShortContact $ CTName $ SimplexNameInfo NTPublicGroup $ SimplexDomain TLDSimplex "alice" []
    strDecode "simplex:/name#alice.simplex" `shouldBe` Right target
    strDecode "simplex:name#alice.simplex" `shouldBe` Right target

preferencesJSONTests :: Spec
preferencesJSONTests = describe "preferences JSON" $ do
  it "stores no JSON when preferences encode to what was received" $ do
    ps <- prefs "{\"voice\":{\"allow\":\"yes\"},\"calls\":{\"allow\":\"no\"}}"
    storedJSON ps `shouldBe` Nothing
  it "stores no JSON when group preferences encode to what was received" $ do
    ps <- groupPrefs "{\"voice\":{\"enable\":\"on\"},\"reactions\":{\"enable\":\"off\"}}"
    storedJSON ps `shouldBe` Nothing
  it "stores JSON with a preference that is not defined" $ do
    let s = "{\"voice\":{\"enable\":\"on\"},\"polls\":{\"enable\":\"on\"}}"
    ps <- groupPrefs s
    storedJSON ps `shouldBe` Just (object s)
    J.toJSON ps `shouldBe` object "{\"voice\":{\"enable\":\"on\"}}"
  it "stores JSON with a field that is not defined in a preference" $ do
    let s = "{\"voice\":{\"enable\":\"on\",\"exceptRole\":\"observer\"}}"
    ps <- groupPrefs s
    storedJSON ps `shouldBe` Just (object s)
  it "reads the received preferences from the stored JSON" $
    groupPrefsFromRow (Just "{\"voice\":{\"enable\":\"on\"}}") (Just "{\"voice\":{\"enable\":\"off\"}}")
      `shouldBe` groupPrefs_ "{\"voice\":{\"enable\":\"off\"}}"
  it "reads the stored preferences when the received JSON does not parse" $
    groupPrefsFromRow (Just "{\"voice\":{\"enable\":\"on\"}}") (Just "{\"voice\":{\"enable\":\"sometimes\"}}")
      `shouldBe` groupPrefs_ "{\"voice\":{\"enable\":\"on\"}}"
  it "encodes and decodes the message editing preference" $ do
    ps <- groupPrefs "{\"editing\":{\"enable\":\"on\",\"role\":\"owner\",\"duration\":3600}}"
    getGroupPreference SGFEditing ps `shouldBe` EditingGroupPreference {enable = FEOn, role = Just GROwner, duration = Just 3600}
    storedJSON ps `shouldBe` Nothing
  it "decodes group preferences without the message editing preference to its default" $ do
    ps <- groupPrefs "{\"voice\":{\"enable\":\"on\"}}"
    getGroupPreference SGFEditing ps `shouldBe` EditingGroupPreference {enable = FEOff, role = Nothing, duration = Nothing}
  where
    prefs :: ByteString -> IO Preferences
    prefs = either fail pure . J.eitherDecodeStrict'
    groupPrefs :: ByteString -> IO GroupPreferences
    groupPrefs = either fail pure . J.eitherDecodeStrict'
    groupPrefs_ :: ByteString -> Maybe GroupPreferences
    groupPrefs_ = J.decodeStrict'
    storedJSON ps = J.decodeStrictText =<< snd (prefsToRow $ Just ps) :: Maybe J.Value
    object :: ByteString -> J.Value
    object s = fromMaybe (error $ "not JSON: " <> B.unpack s) $ J.decodeStrict' s

batchLimitTests :: Spec
batchLimitTests = describe "Chat message batch limits" $ do
  it "parses a JSON batch at the element count limit" $
    length (parseChatMessages $ jsonBatch maxBatchElementCount) `shouldBe` maxBatchElementCount
  it "rejects a JSON batch above the element count limit" $
    batchError (jsonBatch $ maxBatchElementCount + 1) `shouldSatisfy` isInfixOf "too many messages in batch"
  it "rejects compressed blocks that together exceed the element count limit" $
    batchError (compressedBatch 2 maxBatchElementCount) `shouldSatisfy` isInfixOf "too many messages in batch"
  where
    jsonBatch n = "[" <> B.intercalate "," (replicate n "{}") <> "]"
    compressedBatch k n = markCompressedBatch . smpEncode . L.fromList $ replicate k (compress1 $ jsonBatch n)
    batchError s = case parseChatMessages s of
      [Left e] -> e
      rs -> "expected a single error, got " <> show (length rs) <> " results"

forwardDepthTests :: Spec
forwardDepthTests = describe "Chat message forward depth limit" $ do
  it "parses x.grp.msg.forward at the depth limit" $
    chatMsgToBody (nestedFwd maxFwdDepth) ==## nestedFwd maxFwdDepth
  it "rejects x.grp.msg.forward above the depth limit" $
    case parseChatMessages $ chatMsgToBody $ nestedFwd $ maxFwdDepth + 1 of
      [Left e] -> e `shouldSatisfy` isInfixOf "forward depth exceeds limit"
      _ -> expectationFailure "single parse error expected"
  where
    nestedFwd :: Int -> ChatMessage 'Json
    nestedFwd 0 = ChatMessage chatInitialVRange Nothing $ XMsgNew $ mcSimple $ MCText "hello"
    nestedFwd n = ChatMessage chatInitialVRange Nothing $ XGrpMsgForward (GrpMsgForward FwdChannel $ systemToUTCTime $ MkSystemTime 1 1) (nestedFwd $ n - 1)

srv :: SMPServer
srv = SMPServer "smp.simplex.im" "5223" (C.KeyHash "\215m\248\251")

queue :: SMPQueueUri
queue =
  SMPQueueUri
    supportedSMPClientVRange
    SMPQueueAddress
      { smpServer = srv,
        senderId = EntityId "\223\142z\251",
        dhPublicKey = "MCowBQYDK2VuAyEAjiswwI3O/NlS8Fk3HJUW870EY2bAwmttMBsvRB9eV3o=",
        queueMode = Nothing
      }

connReqData :: ConnReqUriData
connReqData =
  ConnReqUriData
    { crScheme = SSSimplex,
      crAgentVRange = mkVersionRange (VersionSMPA 1) (VersionSMPA 1),
      crSmpQueues = [queue],
      crClientData = Nothing
    }

testDhPubKey :: C.PublicKeyX448
testDhPubKey = "MEIwBQYDK2VvAzkAmKuSYeQ/m0SixPDS8Wq8VBaTS1cW+Lp0n0h4Diu+kUpR+qXx4SDJ32YGEFoGFGSbGPry5Ychr6U="

testE2ERatchetParams :: RcvE2ERatchetParamsUri 'C.X448
testE2ERatchetParams = E2ERatchetParamsUri supportedE2EEncryptVRange testDhPubKey testDhPubKey Nothing

testConnReq :: ConnectionRequestUri 'CMInvitation
testConnReq = CRInvitationUri connReqData testE2ERatchetParams

testForwardLink :: ForwardLink
testForwardLink =
  ForwardLink
    { displayName = "team",
      groupLink = CSLContact SLSSimplex CCTChannel srv (LinkKey "\1\2\3\4\5\6\7\8\1\2\3\4\5\6\7\8\1\2\3\4\5\6\7\8\1\2\3\4\5\6\7\8"),
      publicGroupId = B64UrlByteString "\1\2\3\4",
      memberId = Just $ MemberId "\1\2\3\4",
      msgId = SharedMsgId "\5\6\7\8"
    }

quotedMsg :: QuotedMsg
quotedMsg =
  QuotedMsg
    (MsgRef (Just $ SharedMsgId "\5\6\7\8") (systemToUTCTime $ MkSystemTime 1 1) True Nothing)
    $ MCText "hello there!"

(==##) :: MsgEncodingI e => ByteString -> ChatMessage e -> Expectation
s ==## msg = do
  case parseChatMessages s of
    [acMsg] -> case acMsg of
      Right (APMsg _ (ParsedMsg _ _ msg')) -> case checkEncoding msg' of
        Right msg'' -> msg'' `shouldBe` msg
        Left e -> expectationFailure $ "checkEncoding error: " <> show e
      Left e -> expectationFailure $ "parse error: " <> show e
    _ -> expectationFailure "exactly one message expected"

(##==) :: MsgEncodingI e => ByteString -> ChatMessage e -> Expectation
s ##== msg = do
  let r = encodeChatMessage maxEncodedMsgLength msg
  case r of
    ECMEncoded encodedBody ->
      J.eitherDecodeStrict' encodedBody
        `shouldBe` (J.eitherDecodeStrict' s :: Either String J.Value)
    ECMLarge -> expectationFailure "large message"

(##==##) :: MsgEncodingI e => ByteString -> ChatMessage e -> Expectation
s ##==## msg = do
  s ##== msg
  s ==## msg

(==#) :: MsgEncodingI e => ByteString -> ChatMsgEvent e -> Expectation
s ==# msg = s ==## ChatMessage chatInitialVRange Nothing msg

(#==) :: MsgEncodingI e => ByteString -> ChatMsgEvent e -> Expectation
s #== msg = s ##== ChatMessage chatInitialVRange Nothing msg

(#==#) :: MsgEncodingI e => ByteString -> ChatMsgEvent e -> Expectation
s #==# msg = do
  s #== msg
  s ==# msg

testChatPreferences :: Maybe Preferences
testChatPreferences = Just Preferences {voice = Just VoicePreference {allow = FAYes}, files = Nothing, fullDelete = Nothing, timedMessages = Nothing, calls = Nothing, reactions = Just ReactionsPreference {allow = FAYes}, sessions = Nothing, commands = Nothing, _json = NoJSON Nothing}

testGroupPreferences :: Maybe GroupPreferences
testGroupPreferences = Just GroupPreferences {timedMessages = Nothing, directMessages = Nothing, reactions = Just ReactionsGroupPreference {enable = FEOn}, voice = Just VoiceGroupPreference {enable = FEOn, role = Nothing}, files = Nothing, fullDelete = Nothing, simplexLinks = Nothing, history = Nothing, reports = Nothing, support = Nothing, sessions = Nothing, comments = Nothing, signMessages = Nothing, commands = Nothing, msgPriority = Nothing, editing = Nothing, _json = NoJSON Nothing}

testProfile :: Profile
testProfile = Profile {displayName = "alice", fullName = "Alice", shortDescr = Nothing, description = Nothing, image = Just (ImageData "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII="), peerType = Nothing, contactLink = Nothing, preferences = testChatPreferences, badge = Nothing, contactDomain = Nothing}

testGroupProfile :: GroupProfile
testGroupProfile = GroupProfile {displayName = "team", fullName = "Team", description = Nothing, shortDescr = Nothing, image = Nothing, publicGroup = Nothing, groupPreferences = testGroupPreferences, memberAdmission = Nothing, chatLayout = Nothing}

shortLinkDataTests :: Spec
shortLinkDataTests = describe "Short link data encoding/decoding" $ do
  it "decodes compressed short-link user data below the decompressed size limit" $ do
    let value = replicate 11000 'a'
    decodeLinkUserData (linkData value) `shouldReturn` Just value
  it "rejects compressed short-link user data above the decompressed size limit" $ do
    let value = replicate (maxDecompressedMsgLength + 1) 'a'
    decodeLinkUserData (linkData value) `shouldReturn` (Nothing :: Maybe String)
  where
    linkData value =
      ContactLinkData
        supportedSMPAgentVRange
        UserContactData
          { direct = True,
            owners = [],
            relays = [],
            userData = encodeShortLinkData (value :: String),
            ratchetKeys = Nothing
          }

decodeChatMessageTest :: Spec
decodeChatMessageTest = describe "Chat message encoding/decoding" $ do
  it "x.msg.new simple text" $
    "{\"v\":\"9\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello\",\"type\":\"text\"}}}"
      #==# XMsgNew (mcSimple (MCText "hello"))
  it "x.msg.new simple text - timed message TTL" $
    "{\"v\":\"9\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello\",\"type\":\"text\"},\"ttl\":3600}}"
      #==# XMsgNew ((mcSimple (MCText "hello")) {ttl = Just 3600})
  it "x.msg.new simple text - live message" $
    "{\"v\":\"9\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello\",\"type\":\"text\"},\"live\":true}}"
      #==# XMsgNew ((mcSimple (MCText "hello")) {live = Just True})
  it "x.msg.new simple text - silent message" $
    "{\"v\":\"9\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello\",\"type\":\"text\"},\"priority\":-1}}"
      #==# XMsgNew ((mcSimple (MCText "hello")) {priority = MPSilent})
  it "x.msg.new simple text - high priority message" $
    "{\"v\":\"9\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello\",\"type\":\"text\"},\"priority\":1}}"
      #==# XMsgNew ((mcSimple (MCText "hello")) {priority = MPHigh})
  it "x.msg.new priority is limited to low, normal and high" $ do
    let priorities = [MPSilent, MPNormal, MPHigh]
        msgNew p = XMsgNew ((mcSimple (MCText "hello")) {priority = p})
    map (J.fromJSON . J.Number) [-5, -1, 0, 1, 5] `shouldBe` map J.Success [MPSilent, MPSilent, MPNormal, MPHigh, MPHigh]
    map (eventHasNotification . msgNew) priorities `shouldBe` [False, True, True]
    map (allowedPriority False) priorities `shouldBe` [MPSilent, MPNormal, MPNormal]
    map (allowedPriority True) priorities `shouldBe` priorities
  it "x.msg.update priority sets no notification flag" $ do
    let msgUpdate p = XMsgUpdate (SharedMsgId "\1\2\3\4") (MCText "hello") [] Nothing Nothing Nothing Nothing p Nothing
    map (eventHasNotification . msgUpdate) [MPSilent, MPNormal, MPHigh] `shouldBe` [False, False, False]
  it "x.msg.new simple link" $
    "{\"v\":\"9\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"https://simplex.chat\",\"type\":\"link\",\"preview\":{\"description\":\"SimpleX Chat\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgA\",\"title\":\"SimpleX Chat\",\"uri\":\"https://simplex.chat\"}}}}"
      #==# XMsgNew (mcSimple (MCLink "https://simplex.chat" $ LinkPreview {uri = "https://simplex.chat", title = "SimpleX Chat", description = "SimpleX Chat", image = ImageData "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgA", content = Nothing}))
  it "x.msg.new simple image" $
    "{\"v\":\"9\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"\",\"type\":\"image\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\"}}}"
      #==# XMsgNew (mcSimple (MCImage "" $ ImageData "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII="))
  it "x.msg.new simple image with text" $
    "{\"v\":\"9\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"here's an image\",\"type\":\"image\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\"}}}"
      #==# XMsgNew (mcSimple (MCImage "here's an image" $ ImageData "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII="))
  it "x.msg.new chat message" $
    "{\"v\":\"9\",\"msgId\":\"AQIDBA==\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello\",\"type\":\"text\"}}}"
      ##==## ChatMessage chatInitialVRange (Just $ SharedMsgId "\1\2\3\4") (XMsgNew (mcSimple (MCText "hello")))
  it "x.msg.new chat message with chat version range" $
    "{\"v\":\"9-23\",\"msgId\":\"AQIDBA==\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello\",\"type\":\"text\"}}}"
      ##==## ChatMessage supportedChatVRange (Just $ SharedMsgId "\1\2\3\4") (XMsgNew (mcSimple (MCText "hello")))
  it "x.msg.new quote" $
    "{\"v\":\"9\",\"msgId\":\"AQIDBA==\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello to you too\",\"type\":\"text\"},\"quote\":{\"content\":{\"text\":\"hello there!\",\"type\":\"text\"},\"msgRef\":{\"msgId\":\"BQYHCA==\",\"sent\":true,\"sentAt\":\"1970-01-01T00:00:01.000000001Z\"}}}}"
      ##==## ChatMessage
        chatInitialVRange
        (Just $ SharedMsgId "\1\2\3\4")
        (XMsgNew (mcQuote quotedMsg (MCText "hello to you too")))
  it "x.msg.new quote - timed message TTL" $
    "{\"v\":\"9\",\"msgId\":\"AQIDBA==\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello to you too\",\"type\":\"text\"},\"quote\":{\"content\":{\"text\":\"hello there!\",\"type\":\"text\"},\"msgRef\":{\"msgId\":\"BQYHCA==\",\"sent\":true,\"sentAt\":\"1970-01-01T00:00:01.000000001Z\"}},\"ttl\":3600}}"
      ##==## ChatMessage
        chatInitialVRange
        (Just $ SharedMsgId "\1\2\3\4")
        (XMsgNew ((mcQuote quotedMsg (MCText "hello to you too")) {ttl = Just 3600}))
  it "x.msg.new quote - live message" $
    "{\"v\":\"9\",\"msgId\":\"AQIDBA==\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello to you too\",\"type\":\"text\"},\"quote\":{\"content\":{\"text\":\"hello there!\",\"type\":\"text\"},\"msgRef\":{\"msgId\":\"BQYHCA==\",\"sent\":true,\"sentAt\":\"1970-01-01T00:00:01.000000001Z\"}},\"live\":true}}"
      ##==## ChatMessage
        chatInitialVRange
        (Just $ SharedMsgId "\1\2\3\4")
        (XMsgNew ((mcQuote quotedMsg (MCText "hello to you too")) {live = Just True}))
  it "x.msg.new forward" $
    "{\"v\":\"9\",\"msgId\":\"AQIDBA==\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello\",\"type\":\"text\"},\"forward\":true}}"
      ##==## ChatMessage chatInitialVRange (Just $ SharedMsgId "\1\2\3\4") (XMsgNew $ mcForward Nothing (MCText "hello"))
  it "x.msg.new forward - timed message TTL" $
    "{\"v\":\"9\",\"msgId\":\"AQIDBA==\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello\",\"type\":\"text\"},\"forward\":true,\"ttl\":3600}}"
      ##==## ChatMessage chatInitialVRange (Just $ SharedMsgId "\1\2\3\4") (XMsgNew $ (mcForward Nothing (MCText "hello")) {ttl = Just 3600})
  it "x.msg.new forward - live message" $
    "{\"v\":\"9\",\"msgId\":\"AQIDBA==\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello\",\"type\":\"text\"},\"forward\":true,\"live\":true}}"
      ##==## ChatMessage chatInitialVRange (Just $ SharedMsgId "\1\2\3\4") (XMsgNew $ (mcForward Nothing (MCText "hello")) {live = Just True})
  it "x.msg.new forward with channel link" $
    "{\"v\":\"9\",\"msgId\":\"AQIDBA==\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello\",\"type\":\"text\"},\"forward\":true,\"forwardLink\":{\"displayName\":\"team\",\"groupLink\":\"simplex:/c#AQIDBAUGBwgBAgMEBQYHCAECAwQFBgcIAQIDBAUGBwg?h=smp.simplex.im&p=5223&c=1234-w\",\"publicGroupId\":\"AQIDBA==\",\"memberId\":\"AQIDBA==\",\"msgId\":\"BQYHCA==\"}}}"
      ##==## ChatMessage chatInitialVRange (Just $ SharedMsgId "\1\2\3\4") (XMsgNew $ mcForward (Just testForwardLink) (MCText "hello"))
  it "x.msg.new forward with channel link without author" $
    "{\"v\":\"9\",\"msgId\":\"AQIDBA==\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello\",\"type\":\"text\"},\"forward\":true,\"forwardLink\":{\"displayName\":\"team\",\"groupLink\":\"simplex:/c#AQIDBAUGBwgBAgMEBQYHCAECAwQFBgcIAQIDBAUGBwg?h=smp.simplex.im&p=5223&c=1234-w\",\"publicGroupId\":\"AQIDBA==\",\"msgId\":\"BQYHCA==\"}}}"
      ##==## ChatMessage chatInitialVRange (Just $ SharedMsgId "\1\2\3\4") (XMsgNew $ mcForward (Just (testForwardLink {memberId = Nothing} :: ForwardLink)) (MCText "hello"))
  it "x.msg.new simple text with file" $
    "{\"v\":\"9\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello\",\"type\":\"text\"},\"file\":{\"fileSize\":12345,\"fileName\":\"photo.jpg\"}}}"
      #==# XMsgNew ((mcSimple (MCText "hello")) {file = Just FileInvitation {fileName = "photo.jpg", fileSize = 12345, fileDigest = Nothing, fileConnReq = Nothing, fileInline = Nothing, fileDescr = Nothing, fileBadge = Nothing}})
  it "x.msg.new simple file with file" $
    "{\"v\":\"9\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"\",\"type\":\"file\"},\"file\":{\"fileSize\":12345,\"fileName\":\"file.txt\"}}}"
      #==# XMsgNew ((mcSimple (MCFile "")) {file = Just FileInvitation {fileName = "file.txt", fileSize = 12345, fileDigest = Nothing, fileConnReq = Nothing, fileInline = Nothing, fileDescr = Nothing, fileBadge = Nothing}})
  it "x.msg.new quote with file" $
    "{\"v\":\"9\",\"msgId\":\"AQIDBA==\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello to you too\",\"type\":\"text\"},\"file\":{\"fileSize\":12345,\"fileName\":\"photo.jpg\"},\"quote\":{\"content\":{\"text\":\"hello there!\",\"type\":\"text\"},\"msgRef\":{\"msgId\":\"BQYHCA==\",\"sent\":true,\"sentAt\":\"1970-01-01T00:00:01.000000001Z\"}}}}"
      ##==## ChatMessage
        chatInitialVRange
        (Just $ SharedMsgId "\1\2\3\4")
        ( XMsgNew
            (mcQuote quotedMsg (MCText "hello to you too"))
              {file = Just FileInvitation {fileName = "photo.jpg", fileSize = 12345, fileDigest = Nothing, fileConnReq = Nothing, fileInline = Nothing, fileDescr = Nothing, fileBadge = Nothing}}
        )
  it "x.msg.new report" $
    "{\"v\":\"9\",\"msgId\":\"AQIDBA==\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"\",\"reason\":\"spam\",\"type\":\"report\"},\"quote\":{\"content\":{\"text\":\"hello there!\",\"type\":\"text\"},\"msgRef\":{\"msgId\":\"BQYHCA==\",\"sent\":true,\"sentAt\":\"1970-01-01T00:00:01.000000001Z\"}}}}"
      ##==## ChatMessage
        chatInitialVRange
        (Just $ SharedMsgId "\1\2\3\4")
        (XMsgNew (mcQuote quotedMsg (MCReport "" RRSpam)))
  it "x.msg.new forward with file" $
    "{\"v\":\"9\",\"msgId\":\"AQIDBA==\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello\",\"type\":\"text\"},\"file\":{\"fileSize\":12345,\"fileName\":\"photo.jpg\"},\"forward\":true}}"
      ##==## ChatMessage chatInitialVRange (Just $ SharedMsgId "\1\2\3\4") (XMsgNew $ (mcForward Nothing (MCText "hello")) {file = Just FileInvitation {fileName = "photo.jpg", fileSize = 12345, fileDigest = Nothing, fileConnReq = Nothing, fileInline = Nothing, fileDescr = Nothing, fileBadge = Nothing}})
  it "x.msg.update" $
    "{\"v\":\"9\",\"event\":\"x.msg.update\",\"params\":{\"msgId\":\"AQIDBA==\", \"content\":{\"text\":\"hello\",\"type\":\"text\"}}}"
      #==# XMsgUpdate (SharedMsgId "\1\2\3\4") (MCText "hello") [] Nothing Nothing Nothing Nothing MPNormal Nothing
  it "x.msg.update - high priority" $
    "{\"v\":\"9\",\"event\":\"x.msg.update\",\"params\":{\"msgId\":\"AQIDBA==\",\"content\":{\"text\":\"hello\",\"type\":\"text\"},\"priority\":1}}"
      #==# XMsgUpdate (SharedMsgId "\1\2\3\4") (MCText "hello") [] Nothing Nothing Nothing Nothing MPHigh Nothing
  it "x.msg.update - as new" $
    "{\"v\":\"9\",\"event\":\"x.msg.update\",\"params\":{\"msgId\":\"AQIDBA==\",\"content\":{\"text\":\"hello\",\"type\":\"text\"},\"asNew\":true}}"
      #==# XMsgUpdate (SharedMsgId "\1\2\3\4") (MCText "hello") [] Nothing Nothing Nothing Nothing MPNormal (Just True)
  it "x.msg.update - silent as new" $
    "{\"v\":\"9\",\"event\":\"x.msg.update\",\"params\":{\"msgId\":\"AQIDBA==\",\"content\":{\"text\":\"hello\",\"type\":\"text\"},\"priority\":-1,\"asNew\":true}}"
      #==# XMsgUpdate (SharedMsgId "\1\2\3\4") (MCText "hello") [] Nothing Nothing Nothing Nothing MPSilent (Just True)
  it "x.msg.update priority is encoded as -1, absent or 1" $ do
    let msgUpdate p = "{\"v\":\"9\",\"event\":\"x.msg.update\",\"params\":{\"msgId\":\"AQIDBA==\",\"content\":{\"text\":\"hello\",\"type\":\"text\"}" <> p <> "}}"
        reencoded (p, p') = case parseChatMessages (msgUpdate $ ",\"priority\":" <> p) of
          [Right (APMsg _ (ParsedMsg _ _ msg))] -> msgUpdate p' ##== msg
          _ -> expectationFailure "parse error"
    mapM_ reencoded ([("-5", ",\"priority\":-1"), ("0", ""), ("5", ",\"priority\":1")] :: [(ByteString, ByteString)])
  it "x.msg.del" $
    "{\"v\":\"9\",\"event\":\"x.msg.del\",\"params\":{\"msgId\":\"AQIDBA==\"}}"
      #==# XMsgDel (SharedMsgId "\1\2\3\4") Nothing Nothing False
  it "x.msg.deleted" $
    "{\"v\":\"9\",\"event\":\"x.msg.deleted\",\"params\":{}}"
      #==# XMsgDeleted
  it "x.file" $
    "{\"v\":\"9\",\"event\":\"x.file\",\"params\":{\"file\":{\"fileConnReq\":\"simplex:/invitation#/?v=1&smp=smp%3A%2F%2F1234-w%3D%3D%40smp.simplex.im%3A5223%2F3456-w%3D%3D%23%2F%3Fv%3D1-4%26dh%3DMCowBQYDK2VuAyEAjiswwI3O_NlS8Fk3HJUW870EY2bAwmttMBsvRB9eV3o%253D&e2e=v%3D3%26x3dh%3DMEIwBQYDK2VvAzkAmKuSYeQ_m0SixPDS8Wq8VBaTS1cW-Lp0n0h4Diu-kUpR-qXx4SDJ32YGEFoGFGSbGPry5Ychr6U%3D%2CMEIwBQYDK2VvAzkAmKuSYeQ_m0SixPDS8Wq8VBaTS1cW-Lp0n0h4Diu-kUpR-qXx4SDJ32YGEFoGFGSbGPry5Ychr6U%3D\",\"fileSize\":12345,\"fileName\":\"photo.jpg\"}}}"
      #==# XFile FileInvitation {fileName = "photo.jpg", fileSize = 12345, fileDigest = Nothing, fileConnReq = Just testConnReq, fileInline = Nothing, fileDescr = Nothing, fileBadge = Nothing}
  it "x.file without file invitation" $
    "{\"v\":\"9\",\"event\":\"x.file\",\"params\":{\"file\":{\"fileSize\":12345,\"fileName\":\"photo.jpg\"}}}"
      #==# XFile FileInvitation {fileName = "photo.jpg", fileSize = 12345, fileDigest = Nothing, fileConnReq = Nothing, fileInline = Nothing, fileDescr = Nothing, fileBadge = Nothing}
  it "x.file.acpt" $
    "{\"v\":\"9\",\"event\":\"x.file.acpt\",\"params\":{\"fileName\":\"photo.jpg\"}}"
      #==# XFileAcpt "photo.jpg"
  it "x.file.acpt.inv" $
    "{\"v\":\"9\",\"event\":\"x.file.acpt.inv\",\"params\":{\"msgId\":\"AQIDBA==\",\"fileName\":\"photo.jpg\",\"fileConnReq\":\"simplex:/invitation#/?v=1&smp=smp%3A%2F%2F1234-w%3D%3D%40smp.simplex.im%3A5223%2F3456-w%3D%3D%23%2F%3Fv%3D1-4%26dh%3DMCowBQYDK2VuAyEAjiswwI3O_NlS8Fk3HJUW870EY2bAwmttMBsvRB9eV3o%253D&e2e=v%3D3%26x3dh%3DMEIwBQYDK2VvAzkAmKuSYeQ_m0SixPDS8Wq8VBaTS1cW-Lp0n0h4Diu-kUpR-qXx4SDJ32YGEFoGFGSbGPry5Ychr6U%3D%2CMEIwBQYDK2VvAzkAmKuSYeQ_m0SixPDS8Wq8VBaTS1cW-Lp0n0h4Diu-kUpR-qXx4SDJ32YGEFoGFGSbGPry5Ychr6U%3D\"}}"
      #==# XFileAcptInv (SharedMsgId "\1\2\3\4") (Just testConnReq) "photo.jpg"
  it "x.file.acpt.inv" $
    "{\"v\":\"9\",\"event\":\"x.file.acpt.inv\",\"params\":{\"msgId\":\"AQIDBA==\",\"fileName\":\"photo.jpg\"}}"
      #==# XFileAcptInv (SharedMsgId "\1\2\3\4") Nothing "photo.jpg"
  it "x.file.cancel" $
    "{\"v\":\"9\",\"event\":\"x.file.cancel\",\"params\":{\"msgId\":\"AQIDBA==\"}}"
      #==# XFileCancel (SharedMsgId "\1\2\3\4")
  it "x.info" $
    "{\"v\":\"9\",\"event\":\"x.info\",\"params\":{\"profile\":{\"fullName\":\"Alice\",\"displayName\":\"alice\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\",\"preferences\":{\"reactions\":{\"allow\":\"yes\"},\"voice\":{\"allow\":\"yes\"}}}}}"
      #==# XInfo testProfile Nothing
  it "x.info with empty full name" $
    "{\"v\":\"9\",\"event\":\"x.info\",\"params\":{\"profile\":{\"fullName\":\"\",\"displayName\":\"alice\",\"preferences\":{\"reactions\":{\"allow\":\"yes\"},\"voice\":{\"allow\":\"yes\"}}}}}"
      #==# XInfo Profile {displayName = "alice", fullName = "", shortDescr = Nothing, description = Nothing, image = Nothing, contactLink = Nothing, peerType = Nothing, preferences = testChatPreferences, badge = Nothing, contactDomain = Nothing} Nothing
  it "x.info with agent peer type" $
    "{\"v\":\"9\",\"event\":\"x.info\",\"params\":{\"profile\":{\"fullName\":\"\",\"displayName\":\"alice\",\"peerType\":\"agent\",\"preferences\":{\"reactions\":{\"allow\":\"yes\"},\"voice\":{\"allow\":\"yes\"}}}}}"
      #==# XInfo Profile {displayName = "alice", fullName = "", shortDescr = Nothing, description = Nothing, image = Nothing, contactLink = Nothing, peerType = Just CPTAgent, preferences = testChatPreferences, badge = Nothing, contactDomain = Nothing} Nothing
  it "x.contact with xContactId" $
    "{\"v\":\"9\",\"event\":\"x.contact\",\"params\":{\"contactReqId\":\"AQIDBA==\",\"profile\":{\"fullName\":\"Alice\",\"displayName\":\"alice\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\",\"preferences\":{\"reactions\":{\"allow\":\"yes\"},\"voice\":{\"allow\":\"yes\"}}}}}"
      #==# XContact testProfile Nothing (Just $ XContactId "\1\2\3\4") Nothing Nothing
  it "x.contact without XContactId" $
    "{\"v\":\"9\",\"event\":\"x.contact\",\"params\":{\"profile\":{\"fullName\":\"Alice\",\"displayName\":\"alice\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\",\"preferences\":{\"reactions\":{\"allow\":\"yes\"},\"voice\":{\"allow\":\"yes\"}}}}}"
      #==# XContact testProfile Nothing Nothing Nothing Nothing
  it "x.contact with content null" $
    "{\"v\":\"9\",\"event\":\"x.contact\",\"params\":{\"content\":null,\"profile\":{\"fullName\":\"Alice\",\"displayName\":\"alice\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\",\"preferences\":{\"reactions\":{\"allow\":\"yes\"},\"voice\":{\"allow\":\"yes\"}}}}}"
      ==# XContact testProfile Nothing Nothing Nothing Nothing
  it "x.contact with content" $
    "{\"v\":\"9\",\"event\":\"x.contact\",\"params\":{\"msgId\":\"AQIDBA==\",\"content\":{\"text\":\"hello\",\"type\":\"text\"},\"profile\":{\"fullName\":\"Alice\",\"displayName\":\"alice\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\",\"preferences\":{\"reactions\":{\"allow\":\"yes\"},\"voice\":{\"allow\":\"yes\"}}}}}"
      ==# XContact testProfile Nothing Nothing Nothing (Just (SharedMsgId "\1\2\3\4", MCText {text = "hello"}))
  it "x.grp.inv" $
    "{\"v\":\"9\",\"event\":\"x.grp.inv\",\"params\":{\"groupInvitation\":{\"connRequest\":\"simplex:/invitation#/?v=1&smp=smp%3A%2F%2F1234-w%3D%3D%40smp.simplex.im%3A5223%2F3456-w%3D%3D%23%2F%3Fv%3D1-4%26dh%3DMCowBQYDK2VuAyEAjiswwI3O_NlS8Fk3HJUW870EY2bAwmttMBsvRB9eV3o%253D&e2e=v%3D3%26x3dh%3DMEIwBQYDK2VvAzkAmKuSYeQ_m0SixPDS8Wq8VBaTS1cW-Lp0n0h4Diu-kUpR-qXx4SDJ32YGEFoGFGSbGPry5Ychr6U%3D%2CMEIwBQYDK2VvAzkAmKuSYeQ_m0SixPDS8Wq8VBaTS1cW-Lp0n0h4Diu-kUpR-qXx4SDJ32YGEFoGFGSbGPry5Ychr6U%3D\",\"invitedMember\":{\"memberRole\":\"member\",\"memberId\":\"BQYHCA==\"},\"groupProfile\":{\"fullName\":\"Team\",\"displayName\":\"team\",\"groupPreferences\":{\"reactions\":{\"enable\":\"on\"},\"voice\":{\"enable\":\"on\"}}},\"fromMember\":{\"memberRole\":\"admin\",\"memberId\":\"AQIDBA==\"}}}}"
      #==# XGrpInv GroupInvitation {fromMember = MemberIdRole (MemberId "\1\2\3\4") GRAdmin, fromMemberKey = Nothing, invitedMember = MemberIdRole (MemberId "\5\6\7\8") GRMember, connRequest = testConnReq, groupProfile = testGroupProfile, business = Nothing, groupLinkId = Nothing, groupSize = Nothing}
  it "x.grp.inv with group link id" $
    "{\"v\":\"9\",\"event\":\"x.grp.inv\",\"params\":{\"groupInvitation\":{\"connRequest\":\"simplex:/invitation#/?v=1&smp=smp%3A%2F%2F1234-w%3D%3D%40smp.simplex.im%3A5223%2F3456-w%3D%3D%23%2F%3Fv%3D1-4%26dh%3DMCowBQYDK2VuAyEAjiswwI3O_NlS8Fk3HJUW870EY2bAwmttMBsvRB9eV3o%253D&e2e=v%3D3%26x3dh%3DMEIwBQYDK2VvAzkAmKuSYeQ_m0SixPDS8Wq8VBaTS1cW-Lp0n0h4Diu-kUpR-qXx4SDJ32YGEFoGFGSbGPry5Ychr6U%3D%2CMEIwBQYDK2VvAzkAmKuSYeQ_m0SixPDS8Wq8VBaTS1cW-Lp0n0h4Diu-kUpR-qXx4SDJ32YGEFoGFGSbGPry5Ychr6U%3D\",\"invitedMember\":{\"memberRole\":\"member\",\"memberId\":\"BQYHCA==\"},\"groupProfile\":{\"fullName\":\"Team\",\"displayName\":\"team\",\"groupPreferences\":{\"reactions\":{\"enable\":\"on\"},\"voice\":{\"enable\":\"on\"}}},\"fromMember\":{\"memberRole\":\"admin\",\"memberId\":\"AQIDBA==\"}, \"groupLinkId\":\"AQIDBA==\"}}}"
      #==# XGrpInv GroupInvitation {fromMember = MemberIdRole (MemberId "\1\2\3\4") GRAdmin, fromMemberKey = Nothing, invitedMember = MemberIdRole (MemberId "\5\6\7\8") GRMember, connRequest = testConnReq, groupProfile = testGroupProfile, business = Nothing, groupLinkId = Just $ GroupLinkId "\1\2\3\4", groupSize = Nothing}
  it "x.grp.info with chat layout" $
    "{\"v\":\"9\",\"event\":\"x.grp.info\",\"params\":{\"groupProfile\":{\"fullName\":\"Team\",\"displayName\":\"team\",\"groupPreferences\":{\"reactions\":{\"enable\":\"on\"},\"voice\":{\"enable\":\"on\"}},\"chatLayout\":\"terminal\"}}}"
      #==# XGrpInfo (testGroupProfile {chatLayout = Just CLTerminal} :: GroupProfile)
  it "x.grp.info with unknown chat layout" $
    "{\"v\":\"9\",\"event\":\"x.grp.info\",\"params\":{\"groupProfile\":{\"fullName\":\"Team\",\"displayName\":\"team\",\"groupPreferences\":{\"reactions\":{\"enable\":\"on\"},\"voice\":{\"enable\":\"on\"}},\"chatLayout\":\"wide\"}}}"
      #==# XGrpInfo (testGroupProfile {chatLayout = Just $ CLUnknown "wide"} :: GroupProfile)
  it "x.grp.acpt without incognito profile" $
    "{\"v\":\"9\",\"event\":\"x.grp.acpt\",\"params\":{\"memberId\":\"AQIDBA==\"}}"
      #==# XGrpAcpt (MemberId "\1\2\3\4") Nothing Nothing
  it "x.grp.acpt with profile" $
    "{\"v\":\"9\",\"event\":\"x.grp.acpt\",\"params\":{\"memberId\":\"AQIDBA==\",\"profile\":{\"fullName\":\"Alice\",\"displayName\":\"alice\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\",\"preferences\":{\"reactions\":{\"allow\":\"yes\"},\"voice\":{\"allow\":\"yes\"}}}}}"
      #==# XGrpAcpt (MemberId "\1\2\3\4") Nothing (Just testProfile)
  it "x.grp.mem.new" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.new\",\"params\":{\"memberInfo\":{\"memberRole\":\"admin\",\"memberId\":\"AQIDBA==\",\"profile\":{\"fullName\":\"Alice\",\"displayName\":\"alice\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\",\"preferences\":{\"reactions\":{\"allow\":\"yes\"},\"voice\":{\"allow\":\"yes\"}}}}}}"
      #==# XGrpMemNew MemberInfo {memberId = MemberId "\1\2\3\4", memberRole = GRAdmin, v = Nothing, profile = testProfile, memberKey = Nothing} Nothing Nothing
  it "x.grp.mem.new with member restrictions" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.new\",\"params\":{\"memberRestrictions\":{\"restriction\":\"blocked\"},\"memberInfo\":{\"memberRole\":\"member\",\"memberId\":\"AQIDBA==\",\"profile\":{\"fullName\":\"Alice\",\"displayName\":\"alice\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\",\"preferences\":{\"reactions\":{\"allow\":\"yes\"},\"voice\":{\"allow\":\"yes\"}}}}}}"
      #==# XGrpMemNew MemberInfo {memberId = MemberId "\1\2\3\4", memberRole = GRMember, v = Nothing, profile = testProfile, memberKey = Nothing} Nothing (Just MemberRestrictions {restriction = MRSBlocked})
  it "x.grp.mem.new with member chat version range" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.new\",\"params\":{\"memberInfo\":{\"memberRole\":\"admin\",\"memberId\":\"AQIDBA==\",\"v\":\"9-23\",\"profile\":{\"fullName\":\"Alice\",\"displayName\":\"alice\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\",\"preferences\":{\"reactions\":{\"allow\":\"yes\"},\"voice\":{\"allow\":\"yes\"}}}}}}"
      #==# XGrpMemNew MemberInfo {memberId = MemberId "\1\2\3\4", memberRole = GRAdmin, v = Just $ ChatVersionRange supportedChatVRange, profile = testProfile, memberKey = Nothing} Nothing Nothing
  it "x.grp.mem.intro" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.intro\",\"params\":{\"memberInfo\":{\"memberRole\":\"admin\",\"memberId\":\"AQIDBA==\",\"profile\":{\"fullName\":\"Alice\",\"displayName\":\"alice\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\",\"preferences\":{\"reactions\":{\"allow\":\"yes\"},\"voice\":{\"allow\":\"yes\"}}}}}}"
      #==# XGrpMemIntro MemberInfo {memberId = MemberId "\1\2\3\4", memberRole = GRAdmin, v = Nothing, profile = testProfile, memberKey = Nothing} Nothing
  it "x.grp.mem.intro with member chat version range" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.intro\",\"params\":{\"memberInfo\":{\"memberRole\":\"admin\",\"memberId\":\"AQIDBA==\",\"v\":\"9-23\",\"profile\":{\"fullName\":\"Alice\",\"displayName\":\"alice\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\",\"preferences\":{\"reactions\":{\"allow\":\"yes\"},\"voice\":{\"allow\":\"yes\"}}}}}}"
      #==# XGrpMemIntro MemberInfo {memberId = MemberId "\1\2\3\4", memberRole = GRAdmin, v = Just $ ChatVersionRange supportedChatVRange, profile = testProfile, memberKey = Nothing} Nothing
  it "x.grp.mem.intro with member restrictions" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.intro\",\"params\":{\"memberRestrictions\":{\"restriction\":\"blocked\"},\"memberInfo\":{\"memberRole\":\"admin\",\"memberId\":\"AQIDBA==\",\"profile\":{\"fullName\":\"Alice\",\"displayName\":\"alice\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\",\"preferences\":{\"reactions\":{\"allow\":\"yes\"},\"voice\":{\"allow\":\"yes\"}}}}}}"
      #==# XGrpMemIntro MemberInfo {memberId = MemberId "\1\2\3\4", memberRole = GRAdmin, v = Nothing, profile = testProfile, memberKey = Nothing} (Just MemberRestrictions {restriction = MRSBlocked})
  it "x.grp.mem.inv" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.inv\",\"params\":{\"memberId\":\"AQIDBA==\",\"memberIntro\":{\"groupConnReq\":\"simplex:/invitation#/?v=1&smp=smp%3A%2F%2F1234-w%3D%3D%40smp.simplex.im%3A5223%2F3456-w%3D%3D%23%2F%3Fv%3D1-4%26dh%3DMCowBQYDK2VuAyEAjiswwI3O_NlS8Fk3HJUW870EY2bAwmttMBsvRB9eV3o%253D&e2e=v%3D3%26x3dh%3DMEIwBQYDK2VvAzkAmKuSYeQ_m0SixPDS8Wq8VBaTS1cW-Lp0n0h4Diu-kUpR-qXx4SDJ32YGEFoGFGSbGPry5Ychr6U%3D%2CMEIwBQYDK2VvAzkAmKuSYeQ_m0SixPDS8Wq8VBaTS1cW-Lp0n0h4Diu-kUpR-qXx4SDJ32YGEFoGFGSbGPry5Ychr6U%3D\"}}}"
      #==# XGrpMemInv (MemberId "\1\2\3\4") IntroInvitation {groupConnReq = testConnReq}
  it "x.grp.mem.fwd with member chat version range" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.fwd\",\"params\":{\"memberIntro\":{\"groupConnReq\":\"simplex:/invitation#/?v=1&smp=smp%3A%2F%2F1234-w%3D%3D%40smp.simplex.im%3A5223%2F3456-w%3D%3D%23%2F%3Fv%3D1-4%26dh%3DMCowBQYDK2VuAyEAjiswwI3O_NlS8Fk3HJUW870EY2bAwmttMBsvRB9eV3o%253D&e2e=v%3D3%26x3dh%3DMEIwBQYDK2VvAzkAmKuSYeQ_m0SixPDS8Wq8VBaTS1cW-Lp0n0h4Diu-kUpR-qXx4SDJ32YGEFoGFGSbGPry5Ychr6U%3D%2CMEIwBQYDK2VvAzkAmKuSYeQ_m0SixPDS8Wq8VBaTS1cW-Lp0n0h4Diu-kUpR-qXx4SDJ32YGEFoGFGSbGPry5Ychr6U%3D\"},\"memberInfo\":{\"memberRole\":\"admin\",\"memberId\":\"AQIDBA==\",\"v\":\"9-23\",\"profile\":{\"fullName\":\"Alice\",\"displayName\":\"alice\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\",\"preferences\":{\"reactions\":{\"allow\":\"yes\"},\"voice\":{\"allow\":\"yes\"}}}}}}"
      #==# XGrpMemFwd MemberInfo {memberId = MemberId "\1\2\3\4", memberRole = GRAdmin, v = Just $ ChatVersionRange supportedChatVRange, profile = testProfile, memberKey = Nothing} IntroInvitation {groupConnReq = testConnReq}
  it "x.grp.mem.info" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.info\",\"params\":{\"memberId\":\"AQIDBA==\",\"profile\":{\"fullName\":\"Alice\",\"displayName\":\"alice\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\",\"preferences\":{\"reactions\":{\"allow\":\"yes\"},\"voice\":{\"allow\":\"yes\"}}}}}"
      #==# XGrpMemInfo (MemberId "\1\2\3\4") testProfile
  it "x.grp.mem.con" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.con\",\"params\":{\"memberId\":\"AQIDBA==\"}}"
      #==# XGrpMemCon (MemberId "\1\2\3\4")
  it "x.grp.mem.con.all" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.con.all\",\"params\":{\"memberId\":\"AQIDBA==\"}}"
      #==# XGrpMemConAll (MemberId "\1\2\3\4")
  it "x.grp.mem.del" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.del\",\"params\":{\"memberId\":\"AQIDBA==\"}}"
      #==# XGrpMemDel (GrpMemDel (MemberId "\1\2\3\4") False Nothing False Nothing)
  it "x.grp.mem.del silent" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.del\",\"params\":{\"memberId\":\"AQIDBA==\",\"silent\":true}}"
      #==# XGrpMemDel (GrpMemDel (MemberId "\1\2\3\4") False Nothing True Nothing)
  it "x.grp.mem.del silent with notice" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.del\",\"params\":{\"memberId\":\"AQIDBA==\",\"silent\":true,\"notice\":{\"ttl\":86400}}}"
      #==# XGrpMemDel (GrpMemDel (MemberId "\1\2\3\4") False Nothing True (Just LinkNotice {ttl = Just 86400}))
  it "x.grp.mem.del with permanent notice" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.del\",\"params\":{\"memberId\":\"AQIDBA==\",\"messages\":true,\"silent\":true,\"notice\":{}}}"
      #==# XGrpMemDel (GrpMemDel (MemberId "\1\2\3\4") True Nothing True (Just LinkNotice {ttl = Nothing}))
  it "x.grp.mem.del with malformed notice" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.del\",\"params\":{\"memberId\":\"AQIDBA==\",\"notice\":{\"ttl\":\"day\"}}}"
      ==# XGrpMemDel (GrpMemDel (MemberId "\1\2\3\4") False Nothing False Nothing)
  it "x.grp.mem.del with notice ttl 0 is parsed" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.del\",\"params\":{\"memberId\":\"AQIDBA==\",\"silent\":true,\"notice\":{\"ttl\":0}}}"
      #==# XGrpMemDel (GrpMemDel (MemberId "\1\2\3\4") False Nothing True (Just LinkNotice {ttl = Just 0}))
  it "x.grp.mem.restrict" $
    "{\"v\":\"9\",\"event\":\"x.grp.mem.restrict\",\"params\":{\"memberId\":\"AQIDBA==\",\"memberRestrictions\":{\"restriction\":\"blocked\"}}}"
      #==# XGrpMemRestrict (MemberId "\1\2\3\4") MemberRestrictions {restriction = MRSBlocked}
  it "x.grp.leave" $
    "{\"v\":\"9\",\"event\":\"x.grp.leave\",\"params\":{}}"
      ==# XGrpLeave
  it "x.grp.del" $
    "{\"v\":\"9\",\"event\":\"x.grp.del\",\"params\":{}}"
      ==# XGrpDel
  it "x.direct.del" $
    "{\"v\":\"9\",\"event\":\"x.direct.del\",\"params\":{}}"
      #==# XDirectDel False Nothing
  it "x.direct.del silent with notice" $
    "{\"v\":\"9\",\"event\":\"x.direct.del\",\"params\":{\"silent\":true,\"notice\":{\"ttl\":3600}}}"
      #==# XDirectDel True (Just LinkNotice {ttl = Just 3600})
  it "x.direct.del with malformed notice" $
    "{\"v\":\"9\",\"event\":\"x.direct.del\",\"params\":{\"notice\":\"spam\"}}"
      ==# XDirectDel False Nothing
  it "x.grp.direct.inv" $
    "{\"v\":\"9\",\"event\":\"x.grp.direct.inv\",\"params\":{\"connReq\":\"simplex:/invitation#/?v=1&smp=smp%3A%2F%2F1234-w%3D%3D%40smp.simplex.im%3A5223%2F3456-w%3D%3D%23%2F%3Fv%3D1-4%26dh%3DMCowBQYDK2VuAyEAjiswwI3O_NlS8Fk3HJUW870EY2bAwmttMBsvRB9eV3o%253D&e2e=v%3D3%26x3dh%3DMEIwBQYDK2VvAzkAmKuSYeQ_m0SixPDS8Wq8VBaTS1cW-Lp0n0h4Diu-kUpR-qXx4SDJ32YGEFoGFGSbGPry5Ychr6U%3D%2CMEIwBQYDK2VvAzkAmKuSYeQ_m0SixPDS8Wq8VBaTS1cW-Lp0n0h4Diu-kUpR-qXx4SDJ32YGEFoGFGSbGPry5Ychr6U%3D\", \"content\":{\"text\":\"hello\",\"type\":\"text\"}}}"
      #==# XGrpDirectInv testConnReq (Just $ MCText "hello") Nothing
  it "x.grp.direct.inv without content" $
    "{\"v\":\"9\",\"event\":\"x.grp.direct.inv\",\"params\":{\"connReq\":\"simplex:/invitation#/?v=1&smp=smp%3A%2F%2F1234-w%3D%3D%40smp.simplex.im%3A5223%2F3456-w%3D%3D%23%2F%3Fv%3D1-4%26dh%3DMCowBQYDK2VuAyEAjiswwI3O_NlS8Fk3HJUW870EY2bAwmttMBsvRB9eV3o%253D&e2e=v%3D3%26x3dh%3DMEIwBQYDK2VvAzkAmKuSYeQ_m0SixPDS8Wq8VBaTS1cW-Lp0n0h4Diu-kUpR-qXx4SDJ32YGEFoGFGSbGPry5Ychr6U%3D%2CMEIwBQYDK2VvAzkAmKuSYeQ_m0SixPDS8Wq8VBaTS1cW-Lp0n0h4Diu-kUpR-qXx4SDJ32YGEFoGFGSbGPry5Ychr6U%3D\"}}"
      #==# XGrpDirectInv testConnReq Nothing Nothing
  it "x.grp.msg.forward" $
    "{\"v\":\"9\",\"event\":\"x.grp.msg.forward\",\"params\":{\"memberId\":\"AQIDBA==\",\"memberName\":\"alice\",\"msg\":{\"v\":\"9\",\"msgId\":\"AQIDBA==\",\"event\":\"x.msg.new\",\"params\":{\"content\":{\"text\":\"hello\",\"type\":\"text\"}}},\"msgTs\":\"1970-01-01T00:00:01.000000001Z\"}}"
      #==# XGrpMsgForward
        (GrpMsgForward (FwdMember (MemberId "\1\2\3\4") "alice") (systemToUTCTime $ MkSystemTime 1 1))
        (ChatMessage chatInitialVRange (Just $ SharedMsgId "\1\2\3\4") (XMsgNew (mcSimple (MCText "hello"))))
  it "x.info.probe" $
    "{\"v\":\"9\",\"event\":\"x.info.probe\",\"params\":{\"probe\":\"AQIDBA==\"}}"
      #==# XInfoProbe (Probe "\1\2\3\4")
  it "x.info.probe.check" $
    "{\"v\":\"9\",\"event\":\"x.info.probe.check\",\"params\":{\"probeHash\":\"AQIDBA==\"}}"
      #==# XInfoProbeCheck (ProbeHash "\1\2\3\4")
  it "x.info.probe.ok" $
    "{\"v\":\"9\",\"event\":\"x.info.probe.ok\",\"params\":{\"probe\":\"AQIDBA==\"}}"
      #==# XInfoProbeOk (Probe "\1\2\3\4")
  it "x.ok" $
    "{\"v\":\"9\",\"event\":\"x.ok\",\"params\":{}}"
      ==# XOk
  it "x.call.inv without call version range" $
    "{\"v\":\"9\",\"event\":\"x.call.inv\",\"params\":{\"callId\":\"AQIDBA==\",\"invitation\":{\"callType\":{\"media\":\"video\",\"capabilities\":{\"encryption\":true}}}}}"
      #==# XCallInv (CallId "\1\2\3\4") CallInvitation {callType = defaultCallType, callDhPubKey = Nothing, callVRange = Nothing}
  it "x.call.inv with call version range" $
    "{\"v\":\"9\",\"event\":\"x.call.inv\",\"params\":{\"callId\":\"AQIDBA==\",\"invitation\":{\"callType\":{\"media\":\"video\",\"capabilities\":{\"encryption\":true}},\"callVRange\":\"1-2\"}}}"
      #==# XCallInv (CallId "\1\2\3\4") CallInvitation {callType = defaultCallType, callDhPubKey = Nothing, callVRange = Just $ CallVersionRange $ mkVersionRange (VersionCall 1) (VersionCall 2)}
  it "x.call.offer without call version" $
    "{\"v\":\"9\",\"event\":\"x.call.offer\",\"params\":{\"callId\":\"AQIDBA==\",\"offer\":{\"callType\":{\"media\":\"video\",\"capabilities\":{\"encryption\":true}},\"rtcSession\":{\"rtcSession\":\"{}\",\"rtcIceCandidates\":\"[]\"}}}}"
      #==# XCallOffer (CallId "\1\2\3\4") CallOffer {callType = defaultCallType, rtcSession = testRTCSession, callDhPubKey = Nothing, callVersion = Nothing}
  it "x.call.offer with call version" $
    "{\"v\":\"9\",\"event\":\"x.call.offer\",\"params\":{\"callId\":\"AQIDBA==\",\"offer\":{\"callType\":{\"media\":\"video\",\"capabilities\":{\"encryption\":true}},\"rtcSession\":{\"rtcSession\":\"{}\",\"rtcIceCandidates\":\"[]\"},\"callVersion\":2}}}"
      #==# XCallOffer (CallId "\1\2\3\4") CallOffer {callType = defaultCallType, rtcSession = testRTCSession, callDhPubKey = Nothing, callVersion = Just $ VersionCall 2}
  it "x.call.extra without session" $
    "{\"v\":\"9\",\"event\":\"x.call.extra\",\"params\":{\"callId\":\"AQIDBA==\",\"extra\":{\"rtcExtraInfo\":{\"rtcIceCandidates\":\"[]\"}}}}"
      #==# XCallExtra (CallId "\1\2\3\4") CallExtraInfo {rtcExtraInfo = WebRTCExtraInfo {rtcSession = Nothing, rtcIceCandidates = "[]"}}
  it "x.call.extra with ICE restart session" $
    "{\"v\":\"9\",\"event\":\"x.call.extra\",\"params\":{\"callId\":\"AQIDBA==\",\"extra\":{\"rtcExtraInfo\":{\"rtcSession\":\"{}\",\"rtcIceCandidates\":\"[]\"}}}}"
      #==# XCallExtra (CallId "\1\2\3\4") CallExtraInfo {rtcExtraInfo = WebRTCExtraInfo {rtcSession = Just "{}", rtcIceCandidates = "[]"}}
  where
    testRTCSession = WebRTCSession {rtcSession = "{}", rtcIceCandidates = "[]"}
