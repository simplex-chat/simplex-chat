{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PostfixOperators #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -fno-warn-ambiguous-fields #-}

module ChatTests.Profiles where

import ChatClient
import ChatTests.DBUtils
import ChatTests.Utils
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently, concurrently_)
import Control.Monad
import Control.Monad.Except
import Control.Monad.Reader (runReaderT)
import qualified Data.Aeson as J
import qualified Data.Attoparsec.ByteString.Char8 as A
import qualified Data.ByteString.Char8 as B
import qualified Data.Text as T
import Data.Time.Clock (UTCTime, addUTCTime, getCurrentTime, nominalDay)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Time.Format (defaultTimeLocale, formatTime)
import qualified Data.Map.Strict as M
import ProtocolTests (testGroupProfile)
import Simplex.Chat.Badges (BadgeCredential, BadgeInfo (..), BadgeProof, BadgePurchase (..), BadgeRequest (..), BadgeStatus (..), BadgeType (..), LocalBadge (..), ProofPresHeader (..), badgeProof, generateMasterKey, issueBadge, verifyPayment)
import Simplex.Chat.Controller (CM, ChatConfig (..), ChatController (ChatController, smpAgent), ChatHooks (..), defaultChatHooks, storeCxt, withAgent)
import Simplex.Chat.Library.Internal (encodeConnInfo, encodeShortLinkData, getShortLinkConnReq, groupMemberKey, redactedMemberProfile, sendDirectContactMessage, sendDirectMemberMessage, sendGroupMessage')
import Simplex.Chat.Options (ChatOpts (..), CoreChatOpts (..))
import Simplex.Chat.Protocol (ChatBinding (..), ChatMsgEvent (XContact, XInfo, XMsgNew, XMsgUpdate, XOk), ContactShortLinkData (ContactShortLinkData), GroupShortLinkData (GroupShortLinkData), LinkOwnerSig, LinkPreview (LinkPreview), MsgChatLink (..), MsgContent (..), MsgPriority (..), encodeChatBinding, mcSimple)
import Simplex.Chat.Store.Groups (getGroupMembers)
import Simplex.Chat.Store.Shared (createContact, getGroupInfoKeys)
import Simplex.Chat.Types (AgentConnId (..), B64UrlByteString (..), ChatPeerType (..), ConnStatus (..), Connection (Connection, viaShortLink), GroupId, GroupInfo (..), GroupInfoKeys (..), GroupMember (..), GroupProfile (publicGroup), GroupType (..), ImageData (..), Profile (..), PublicGroupProfile (PublicGroupProfile), GroupRejectionReason (..), SharedMsgId (..), ShortLinkContact, User (..), aUserId, fromLocalProfile, profileFromName, userProfileDirect, data VersionChat)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.BBS (BBSPublicKey, BBSSecretKey, bbsKeyGen)
import Simplex.Messaging.Crypto.Ratchet (data PQSupportOff)
import Simplex.Chat.Types.Shared (GroupMemberRole (..))
import Simplex.Chat.Types.UITheme
import Simplex.Messaging.Agent (joinConnection, prepareConnectionToJoin, setConnShortLink)
import Simplex.Messaging.Agent.Env.SQLite
import Simplex.Messaging.Agent.Protocol (SConnectionMode (..), UserConnLinkData (..), UserContactData (..), UserLinkData (..))
import Simplex.Messaging.Agent.RetryInterval
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Messaging.Client (data NRMInteractive)
import Simplex.Messaging.Encoding.String (StrEncoding (..))
import Simplex.Messaging.Protocol (SubscriptionMode (..))
import Simplex.Messaging.Server.Env.STM hiding (subscriptions)
import Simplex.Messaging.Transport
import Simplex.Messaging.Util (decodeJSON, encodeJSON)
import Simplex.Messaging.Version (mkVersionRange)
import System.Directory (copyFile, createDirectoryIfMissing)
import Test.Hspec hiding (it)
#if defined(dbPostgres)
import Database.PostgreSQL.Simple (Only (..))
#else
import Database.SQLite.Simple (Only (..))
#endif

chatProfileTests :: SpecWith TestParams
chatProfileTests = do
  describe "user profiles" $ do
    it "update user profile and notify contacts" testUpdateProfile
    it "profile is not saved when its address data upload fails" testUpdateProfileAddressDataError
    it "profile name used by a contact gets a local name with suffix" testUpdateProfileNameUsedByContact
    it "profile name used by another user is rejected, names with _N suffix are invalid" testUpdateProfileNameUsedByUser
    it "profile name used by a hidden user is rejected" testUpdateProfileNameUsedByHiddenUser
    it "profile description round-trips and shows in contact info" testProfileDescriptionShown
    it "member profile description is redacted for members without a direct contact" testMemberDescriptionRedacted
    it "update user profile with image" testUpdateProfileImage
    it "reject profile image that is too large" testSetProfileImageTooLarge
    it "set profile image from file" testSetProfileImageFromFile
    it "use multiword profile names" testMultiWordProfileNames
    it "auto-accept group invitations" testAutoAcceptGroupInvitations
    it "auto-accept group invitations on a second profile" testAutoAcceptGroupInvitationsSecondProfile
    it "auto-accept group invitations on an inactive profile" testAutoAcceptGroupInvitationsInactiveProfile
    it "present supporter badge to contacts" testUserBadgeBroadcast
    it "supporter badge sent to contact connecting after attach" testUserBadgeOnConnect
    it "supporter badge sent to member joining via group link" testUserBadgeGroupLink
    it "supporter badge sent to member connecting in group" testUserBadgeGroupHandshake
    it "supporter badge sent unsigned to member with version below 18 connecting in group" testUserBadgeGroupHandshakeOldMember
    it "supporter badge sent to group members with profile update" testUserBadgeGroupUpdate
    it "expired supporter badge shows as expired" testUserBadgeExpired
    it "long-expired supporter badge is not presented" testUserBadgeExpiredOld
    it "incognito connection does not carry supporter badge" testUserBadgeIncognito
    it "supporter badge sent to contact connecting via address" testUserBadgeContactAddress
    it "supporter badge in a request to an address" testUserBadgeAddressRequest
    it "supporter badge in a request to an address with ratchet keys" testUserBadgeAddressRequestRatchet
    it "supporter badge sent joining a one-time link" testUserBadgeInvitationJoin
    it "supporter badge sent in a retried request to an address" testUserBadgeAddressConnectRetry
    it "supporter badge sent in a retried join of a one-time link" testUserBadgeInvitationConnectRetry
    it "supporter badge bound to another chat is ignored, stored badge is kept" testUserBadgeOtherBinding
    it "supporter badge of member bound to another member is ignored, stored badge is kept" testUserBadgeMemberOtherBinding
    it "supporter badge of member joining via group link, at request and after handshake" testUserBadgeGroupLinkJoiner
    it "supporter badge of introduced member is taken from the introduction" testUserBadgeIntroduced
    it "supporter badge of member invited via contact is forwarded in the introduction" testUserBadgeInvitedIntroduced
    it "supporter badge of inviting host in the reply to the invited contact" testUserBadgeInvitingHost
    it "supporter badge proof of member is deleted with a profile without badge" testUserBadgeMemberRemoved
    it "supporter badge proof of member with contact is deleted with a profile without badge" testUserBadgeContactMemberRemoved
    it "supporter badge in one-time link data" testUserBadgeInvitationLinkData
    it "supporter badge in data of address getting its first short link" testUserBadgeAddressFirstShortLink
    it "supporter badge in link data bound to another link is not shown" testUserBadgeLinkDataOtherLink
    it "supporter badge in link data without a proof is not shown" testUserBadgeLinkDataNoProof
  describe "user contact link" $ do
    it "create and connect via contact link" testUserContactLink
    it "rotate address ratchet keys" testRotateAddressRatchetKeys
    it "create address on specified server" testCreateAddressOnServer
    it "retry connecting via contact link" testRetryConnectingViaContactLink
    it "retry connecting via address in contact profile after address keys rotation" testRetryConnectingContactViaAddress
    it "add contact link to profile" testProfileLink
    it "auto accept contact requests" testUserContactLinkAutoAccept
    it "deduplicate contact requests" testDeduplicateContactRequests
    it "deduplicate contact requests with profile change" testDeduplicateContactRequestsProfileChange
    it "duplicate contact request from connected contact" testDuplicateContactRequestConnected
    it "contact requests with invalid or unsupported messages" testContactRequestsInvalidMessages
    it "reject contact and delete contact link" testRejectContactAndDeleteUserContact
    it "reject contact and notify the sender" testRejectContactNotifySender
    it "keep connection requests when contact link deleted" testKeepConnectionRequests
    it "connected contact works when contact link deleted" testContactLinkDeletedConnectedContactWorks
    it "auto-reply message" testAutoReplyMessage
    describe "business address" $ do
      it "create and connect via business address" testBusinessAddress
      it "update profiles with business address" testBusinessUpdateProfiles
      it "high priority messages of the business" testBusinessHighPriority
      it "customer removed or chat deleted with notice can't re-connect" testBusinessAddressNotice
      it "app fixtures: business chat deletion and notice" testBusinessFixtures
  describe "contact address connection plan" $ do
    it "contact address ok to connect; known contact" testPlanAddressOkKnown
    it "own contact address" testPlanAddressOwn
    it "connecting via contact address" testPlanAddressConnecting
    it "re-connect with deleted contact" testPlanAddressContactDeletedReconnected
    it "contact via address" testPlanAddressContactViaAddress
    it "contact via short address" testPlanAddressContactViaShortAddress
    it "contact deleted silently with notice can't re-connect" testPlanAddressContactDeletedNoticeSilent
    it "silent notice is not sent to previous version" $
      runTestCfg2 testCfg testCfgVPrev testPlanAddressContactDeletedNoticePrevVersion
    it "app fixtures: contact link notices" testContactNoticeFixtures
    it "app fixtures: contact deletion" testContactDeletionFixtures
  describe "incognito" $ do
    it "connect incognito via invitation link" testConnectIncognitoInvitationLink
    it "connect incognito via contact address" testConnectIncognitoContactAddress
    it "set connection incognito" testSetConnectionIncognito
    it "reset connection incognito" testResetConnectionIncognito
    it "set connection incognito prohibited during negotiation" testSetConnectionIncognitoProhibitedDuringNegotiation
    it "connection incognito unchanged errors" testConnectionIncognitoUnchangedErrors
    it "set, reset, set connection incognito" testSetResetSetConnectionIncognito
    it "join group incognito" testJoinGroupIncognito
    it "join group incognito as bot" $ testJoinGroupIncognitoPeerType (Just CPTBot)
    it "join group incognito as human" $ testJoinGroupIncognitoPeerType Nothing
    it "can't invite contact to whom user connected incognito to a group" testCantInviteContactIncognito
    it "can't see global preferences update" testCantSeeGlobalPrefsUpdateIncognito
    it "deleting contact first, group second deletes incognito profile" testDeleteContactThenGroupDeletesIncognitoProfile
    it "deleting group first, contact second deletes incognito profile" testDeleteGroupThenContactDeletesIncognitoProfile
  describe "contact aliases" $ do
    it "set contact alias" testSetAlias
    it "set connection alias" testSetConnectionAlias
  describe "group aliases" $ do
    it "set group alias" testSetGroupAlias
  describe "pending connection users" $ do
    it "change user for pending connection" testChangePCCUser
    it "change from incognito profile connects as new user" testChangePCCUserFromIncognito
    it "change user for pending connection and later set incognito connects as incognito in changed profile" testChangePCCUserAndThenIncognito
    it "change user for user without matching servers creates new connection" testChangePCCUserDiffSrv
  describe "preferences" $ do
    it "set contact preferences" testSetContactPrefs
    it "feature offers" testFeatureOffers
    it "update group preferences" testUpdateGroupPrefs
    it "allow full deletion to contact" testAllowFullDeletionContact
    it "allow full deletion to group" testAllowFullDeletionGroup
    it "prohibit direct messages to group members" testProhibitDirectMessages
    it "enable timed messages with contact" testEnableTimedMessagesContact
    it "enable timed messages in group" testEnableTimedMessagesGroup
    it "timed messages enabled globally, contact turns on" testTimedMessagesEnabledGlobally
    it "update multiple user preferences for multiple contacts" testUpdateMultipleUserPrefs
    describe "group preferences for specific member role" $ do
      it "direct messages" testGroupPrefsDirectForRole
      it "files & media" testGroupPrefsFilesForRole
      it "files & media in link previews" testGroupPrefsFilesLinkPreview
      it "files & media in link previews of blocked member" testGroupPrefsFilesLinkPreviewBlocked
      it "files & media in message updates" testGroupPrefsFilesUpdate
      it "files & media in caption updates" testGroupPrefsFilesCaptionUpdate
      it "files & media in link preview updates" testGroupPrefsFilesLinkPreviewUpdate
      it "files & media in link preview updates of messages not received" testGroupPrefsFilesLinkPreviewUpdateNew
      it "files & media in link previews of support chats" testGroupPrefsFilesLinkPreviewSupport
      it "SimpleX links" testGroupPrefsSimplexLinksForRole
      it "SimpleX links in link previews" testGroupPrefsSimplexLinksPreview
      it "SimpleX links in link preview updates" testGroupPrefsSimplexLinksPreviewUpdate
    it "set user, contact and group UI theme" testSetUITheme
  describe "chat layout" $ do
    it "group chat layout from group profile" testGroupChatLayout
    it "group chat layout from group link without prepare" testGroupLinkChatLayout
    it "unknown chat layout stored and read" testUnknownChatLayout
    it "contact chat layout from address" testAddressChatLayout
    it "business chat layout from business address" testBusinessAddressChatLayout
  describe "short links" $ do
    it "should connect via one-time invitation" testShortLinkInvitation
    it "should plan and connect via one-time invitation" testPlanShortLinkInvitation
    it "should connect via contact address" testShortLinkContactAddress
    it "should share contact address via chat" testShareAddressViaChat
    it "should join group" testShortLinkJoinGroup
    describe "should validate link type" $ do
      it "group link as address" $ testGroupLinkAsType "/a#" "connect/group-link-as-address"
      it "group link as channel" $ testGroupLinkAsType "/c#" "connect/group-link-as-channel"
      it "group link as relay address" testGroupLinkAsRelay
      it "relay address as address, address as relay address" testRelayAddressLinkTypes
      it "address as group link and channel" testAddressAsGroupLink
      it "group link as address in contact profile" testGroupLinkInContactProfile
      it "contact data in group link" testContactDataInGroupLink
      it "channel data in invitation" testChannelDataInInvitation
      it "invitation, address and group link with their data" testLinksWithTheirData
      it "invitation and channel link without data" testLinksWithoutData
  describe "short links with attached data" shortLinkTests
  describe "client services" $ do
    it "should create user as a service, disable and re-enable" testClientService
    it "should create user without a service, enable and disable" testSwitchClientService

shortLinkTests :: SpecWith TestParams
shortLinkTests = do
  it "prepare contact using invitation short link data and connect" testShortLinkInvitationPrepareContact
  it "prepare contact with image in profile" testShortLinkInvitationImage
  it "prepare contact via invitation and retry connecting" testShortLinkInvitationConnectRetry
  it "prepare contact using address short link data and connect" testShortLinkAddressPrepareContact
  it "address connect plan after contact is deleted but conversation kept" testShortLinkAddressDeleteContact
  it "prepare contact via invitation and connect after it is deleted" testShortLinkDeletedInvitation
  it "prepare contact via address and connect after it is deleted" testShortLinkDeletedAddress
  it "prepare contact via address and connect with retry after error" testShortLinkAddressConnectRetry
  it "prepare contact via address and connect incognito with retry" testShortLinkAddressConnectRetryIncognito
  it "prepare business chat using address short link data and connect" testShortLinkAddressPrepareBusiness
  it "connect to business address with request message" testBusinessAddressRequestMessage
  it "business welcome message is updated after 78 hours" testBusinessWelcomeUpdatedLate
  it "prepare group using group short link data and connect" testShortLinkPrepareGroup
  it "prepare group using group short link data and connect, host rejects" testShortLinkPrepareGroupReject
  it "prepared group with a long name has 24-byte placeholder member IDs" testShortLinkPrepareGroupMemberIds
  it "connect to group with welcome message via short link" testGroupShortLinkWelcome
  it "retry connecting to group via short link" testShortLinkGroupRetry
  it "connect to prepared contact incognito (via invitation)" testShortLinkInvitationConnectPreparedContactIncognito
  it "connect to prepared contact incognito (via address)" testShortLinkAddressConnectPreparedContactIncognito
  it "change prepared contact user" testShortLinkChangePreparedContactUser
  it "change prepared contact user, new user has contact with the same name" testShortLinkChangePreparedContactUserDuplicate
  it "connect to prepared group incognito" testShortLinkConnectPreparedGroupIncognito
  it "change prepared group user" testShortLinkChangePreparedGroupUser
  it "change prepared group user, new user has group with the same name" testShortLinkChangePreparedGroupUserDuplicate
  it "setting incognito for invitation should update short link data" testShortLinkInvitationSetIncognito
  it "changing user for invitation should update short link data" testShortLinkInvitationChangeUser
  it "changing profile should update address short link data" testShortLinkAddressChangeProfile
  it "changing auto-reply message should update address short link data" testShortLinkAddressChangeAutoReply
  it "changing group profile should update short link data" testShortLinkGroupChangeProfile
  it "receiving group profile update should update short link data" testShortLinkGroupChangeProfileReceived

testUpdateProfile :: HasCallStack => TestParams -> IO ()
testUpdateProfile =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
      connectUsers alice bob
      connectUsers alice cath
      connectUsers bob cath
      alice ##> "/p"
      alice <## "user profile: alice (Alice)"
      alice <## "use /p <name> [<bio>] to change it"
      alice ##> "/p alice"
      concurrentlyN_
        [ alice <## "user bio removed (your 2 contacts are notified)",
          bob <## "contact alice removed bio",
          cath <## "contact alice removed bio"
        ]
      alice ##> "/p alice Alice Jones"
      concurrentlyN_
        [ alice <## "user bio changed to Alice Jones (your 2 contacts are notified)",
          bob <## "contact alice updated bio: Alice Jones",
          cath <## "contact alice updated bio: Alice Jones"
        ]
      cath ##> "/p cate"
      concurrentlyN_
        [ cath <## "user profile is changed to cate (your 2 contacts are notified)",
          do
            alice <## "contact cath changed to cate"
            alice <## "use @cate <message> to send messages",
          do
            bob <## "contact cath changed to cate"
            bob <## "use @cate <message> to send messages"
        ]
      cath ##> "/p cat Cate"
      concurrentlyN_
        [ cath <## "user profile is changed to cat (Cate) (your 2 contacts are notified)",
          do
            alice <## "contact cate changed to cat (Cate)"
            alice <## "use @cat <message> to send messages",
          do
            bob <## "contact cate changed to cat (Cate)"
            bob <## "use @cat <message> to send messages"
        ]

testUpdateProfileAddressDataError :: HasCallStack => TestParams -> IO ()
testUpdateProfileAddressDataError ps = do
  let cfg' = testCfg {agentConfig = testAgentCfg {persistErrorInterval = 0}}
  withNewTestChatCfgOpts ps cfg' opts' "alice" aliceProfile $ \alice ->
    withNewTestChatCfgOpts ps cfg' opts' "bob" bobProfile $ \bob -> do
      withSmpServer' serverCfg' $ do
        connectUsers alice bob
        alice ##> "/ad"
        _ <- getContactLinks alice True
        pure ()
      alice <## "disconnected 2 connections on server localhost"
      bob <## "disconnected 1 connections on server localhost"
      alice ##> "/p alisa"
      alice <##. "smp agent error: BROKER"
      alice ##> "/p"
      alice <## "user profile: alice (Alice)"
      alice <## "use /p <name> [<bio>] to change it"
      withSmpServer' serverCfg' $ do
        alice <## "subscribed 2 connections on server localhost"
        bob <## "subscribed 1 connections on server localhost"
        alice ##> "/p alisa"
        alice <## "user profile is changed to alisa (your 1 contacts are notified)"
        bob <## "contact alice changed to alisa"
        bob <## "use @alisa <message> to send messages"
      alice <## "disconnected 2 connections on server localhost"
      bob <## "disconnected 1 connections on server localhost"
  where
    serverCfg' =
      (smpServerCfg ps)
        { transports = [(smpTestPort2 ps, transport @TLS, False)],
          serverStoreCfg = persistentServerStoreCfg (tmpPath ps)
        }
    opts' =
      testOpts
        { coreOptions =
            testCoreOpts
              { smpServers = ["smp://LcJUMfVhwD8yxjAiSaDzzGF3-kLG4Uh0Fl_ZIjrRwjI=:server_password@localhost:7003"]
              }
        }

testUpdateProfileNameUsedByContact :: HasCallStack => TestParams -> IO ()
testUpdateProfileNameUsedByContact =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
      connectUsers alice bob
      alice ##> "/ad"
      (shortLink, _) <- getContactLinks alice True
      alice ##> "/p bob"
      alice <## "user profile is changed to bob (your 1 contacts are notified)"
      bob <## "contact alice changed to bob_1"
      bob <## "use @bob_1 <message> to send messages"
      alice ##> "/p"
      alice <## "user profile: bob"
      alice <## "use /p <name> [<bio>] to change it"
      alice ##> "/users"
      alice <## "bob_1 (active)"
      alice #> "@bob hi"
      bob <# "bob_1> hi"
      cath ##> ("/_connect plan 1 " <> shortLink)
      cath <## "contact address: ok to connect"
      sLinkData <- getTermLine cath
      sLinkData `shouldContain` "\"displayName\":\"bob\""
      alice ##> "/p alice"
      alice <## "user profile is changed to alice (your 1 contacts are notified)"
      bob <## "contact bob_1 changed to alice"
      bob <## "use @alice <message> to send messages"
      alice ##> "/users"
      alice <## "alice (active)"

testUpdateProfileNameUsedByHiddenUser :: HasCallStack => TestParams -> IO ()
testUpdateProfileNameUsedByHiddenUser =
  testChat aliceProfile $
    \alice -> do
      alice ##> "/create user alisa"
      showActiveUser alice "alisa"
      alice ##> "/hide user my_password"
      alice <## "current user alisa:"
      alice <## "messages are hidden (use /tail to view)"
      alice <## "profile is hidden"
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      alice ##> "/p alisa"
      alice <## "invalid display name: alisa"

testUpdateProfileNameUsedByUser :: HasCallStack => TestParams -> IO ()
testUpdateProfileNameUsedByUser =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice ##> "/create user alisa"
      showActiveUser alice "alisa"
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"
      alice ##> "/p alisa"
      alice <## "user with the name alisa already exists"
      alice ##> "/p alisa_1"
      alice <## "invalid display name: alisa_1"
      alice <## "you could use this one: alisa-1"
      alice ##> "/p alisa-1"
      alice <## "user profile is changed to alisa-1 (your 1 contacts are notified)"
      bob <## "contact alice changed to alisa-1"
      bob <## "use @alisa-1 <message> to send messages"
      alice ##> "/create user alisa-1"
      alice <## "user with the name alisa-1 already exists"
      alice ##> "/create user bob_2"
      alice <## "invalid display name: bob_2"
      alice <## "you could use this one: bob-2"
      alice ##> "/users"
      alice <## "alisa"
      alice <## "alisa-1 (active)"

-- Profile.description survives the connect-time round-trip and is shown in the contact /i view.
testProfileDescriptionShown :: HasCallStack => TestParams -> IO ()
testProfileDescriptionShown =
  testChat2 aliceProfile bobWithDescr $
    \alice bob -> do
      connectUsers alice bob
      alice ##> "/i @bob"
      alice <## "contact ID: 2"
      alice <## "description:"
      alice <## "check [this link](https://smp4.simplex.im/a#lXUjJW5vHYQzoLYgmi8GbxkGP41_kjefFvBrdwg-0Ok) out"
      alice <##. "receiving messages via"
      alice <##. "sending messages via"
      alice <## "you've shared main profile with this contact"
      alice <## "connection not verified, use /code command to see security code"
      alice <## "quantum resistant end-to-end encryption"
      alice <##. "peer chat protocol version range"
  where
    bobWithDescr = bobProfile {description = Just "check [this link](https://smp4.simplex.im/a#lXUjJW5vHYQzoLYgmi8GbxkGP41_kjefFvBrdwg-0Ok) out"}

-- for a member without a direct contact, the description is redacted per the group's link/name policy
testMemberDescriptionRedacted :: HasCallStack => TestParams -> IO ()
testMemberDescriptionRedacted =
  testChat3 aliceProfile bobProfile cathWithDescr $
    \alice bob cath -> do
      connectUsers alice bob
      connectUsers alice cath
      alice ##> "/g team"
      alice <## "group #team is created"
      alice <## "to add members use /a team <name> or /create link #team"
      -- prohibit direct messages (and thus simplex links) before members join
      alice ##> "/set direct #team off"
      alice <## "updated group preferences:"
      alice <## "Direct messages: off"
      addMember "team" alice bob GRAdmin
      bob ##> "/j team"
      concurrently_
        (alice <## "#team: bob joined the group")
        (bob <## "#team: you joined the group")
      -- cath joins and is introduced to bob with a redacted profile (link stripped)
      addMember "team" alice cath GRAdmin
      cath ##> "/j team"
      concurrentlyN_
        [ alice <## "#team: cath joined the group",
          do
            cath <## "#team: you joined the group"
            cath <## "#team: member bob (Bob) is connected",
          do
            bob <## "#team: alice added cath (Catherine) to the group (connecting...)"
            bob <## "#team: new member cath is connected"
        ]
      -- bob has no direct contact to cath, so his stored member profile has the link stripped
      bob ##> "/i #team cath"
      bob <## "group ID: 1"
      bob <##. "member ID:"
      bob <## "description:"
      bob <## "check  out"
      bob <##. "receiving messages via"
      bob <##. "sending messages via"
      bob <## "connection not verified, use /code command to see security code"
      bob <##. "peer chat protocol version range"
  where
    cathWithDescr = cathProfile {description = Just "check [this link](https://smp4.simplex.im/a#lXUjJW5vHYQzoLYgmi8GbxkGP41_kjefFvBrdwg-0Ok) out"}

-- the test issuer key under index 1 in the test config
testBadgeKeys :: BBSPublicKey -> M.Map Int BBSPublicKey
testBadgeKeys = M.singleton 1

futureDate :: UTCTime
futureDate = posixSecondsToUTCTime 4102444800 -- 2100-01-01

pastDate :: UTCTime
pastDate = posixSecondsToUTCTime 1577836800 -- 2020-01-01

-- issue a supporter badge credential with the given expiry (test issuer)
issueTestBadge :: BBSSecretKey -> UTCTime -> IO BadgeCredential
issueTestBadge sk = issueTestBadgeType sk BTSupporter

-- The expiry is signed as written but PostgreSQL stores it to the microsecond, so it is cut to whole seconds, as the service issues it.
issueTestBadgeType :: BBSSecretKey -> BadgeType -> UTCTime -> IO BadgeCredential
issueTestBadgeType sk badgeType expiry = do
  drg <- C.newRandom
  mk <- generateMasterKey drg
  let badgeExpiry = posixSecondsToUTCTime $ fromInteger $ truncate $ utcTimeToPOSIXSeconds expiry
      info = BadgeInfo {badgeType, badgeExpiry, badgeExtra = ""}
  Just vreq <- verifyPayment (BPRedeemCode "TEST") BadgeRequest {masterKey = mk, badgeInfo = info}
  Right cred <- issueBadge 1 sk vreq
  pure cred

-- the same single-line JSON `simplex-chat badge sign` prints, pasted into the app
addTestBadge :: HasCallStack => TestCC -> BadgeCredential -> IO ()
addTestBadge cc cred = do
  cc ##> ("/badge add " <> T.unpack (encodeJSON cred))
  cc <## "ok"

testUserBadgeBroadcast :: HasCallStack => TestParams -> IO ()
testUserBadgeBroadcast ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test sk) ps
  where
    test sk alice bob = do
      connectUsers alice bob
      addTestBadge alice =<< issueTestBadge sk futureDate
      -- own badge is shown (add succeeded)
      alice ##> "/p"
      alice <## "user profile: alice (Alice, * supporter)"
      alice <## "use /p <name> [<bio>] to change it"
      -- the badge XInfo is delivered in order before this message, so the contact has stored it
      alice #> "@bob hi"
      bob <# "alice *> hi"

testUserBadgeOnConnect :: HasCallStack => TestParams -> IO ()
testUserBadgeOnConnect ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test sk) ps
  where
    test sk alice bob = do
      addTestBadge alice =<< issueTestBadge sk futureDate
      -- a contact connecting after the badge is attached receives it in the connection handshake
      alice ##> "/c"
      inv <- getInvitation alice
      bob ##> ("/c " <> inv)
      bob <## "confirmation sent!"
      concurrently_
        (bob <## "alice (Alice, * supporter): contact is connected")
        (alice <## "bob (Bob): contact is connected")
      bob ##> "/i alice"
      bob <## "contact ID: 2"
      bob <## "supporter badge - active"
      bob <## "expires 2100-01-01"
      bob <## "receiving messages via: localhost"
      bob <## "sending messages via: localhost"
      bob <## "you've shared main profile with this contact"
      bob <## "connection not verified, use /code command to see security code"
      bob <## "quantum resistant end-to-end encryption"
      bob <## currentChatVRangeInfo

testUserBadgeGroupLink :: HasCallStack => TestParams -> IO ()
testUserBadgeGroupLink ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test sk) ps
  where
    test sk alice bob = do
      addTestBadge alice =<< issueTestBadge sk futureDate
      alice ##> "/g team"
      alice <## "group #team is created"
      alice <## "to add members use /a team <name> or /create link #team"
      alice ##> "/create link #team"
      gLink <- getGroupLink alice "team" GRMember True
      bob ##> ("/c " <> gLink)
      bob <## "connection request sent!"
      alice <## "bob (Bob): accepting request to join group #team..."
      concurrentlyN_
        [ alice <## "#team: bob joined the group",
          do
            bob <## "#team: joining the group..."
            bob <## "#team: you joined the group"
        ]
      -- the host's profile (x.grp.link.mem) is sent over the same connection as group messages,
      -- so receiving a message guarantees the badge arrived
      alice #> "#team hello"
      bob <# "#team alice> hello"
      -- no prior contact: the host's badge arrives via the group link handshake
      bob ##> "/i #team alice"
      bob <## "group ID: 1"
      bob <##. "member ID: "
      bob <## "supporter badge - active"
      bob <## "expires 2100-01-01"
      bob <## "receiving messages via: localhost"
      bob <## "sending messages via: localhost"
      bob <## "connection not verified, use /code command to see security code"
      bob <## currentChatVRangeInfo

testUserBadgeGroupHandshake :: HasCallStack => TestParams -> IO ()
testUserBadgeGroupHandshake ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg3 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile cathProfile (test sk) ps
  where
    test sk alice bob cath = do
      createGroup2 "team" alice bob
      addTestBadge bob =<< issueTestBadge sk futureDate
      connectUsers alice cath
      addMember "team" alice cath GRAdmin
      cath ##> "/j team"
      concurrentlyN_
        [ alice <## "#team: cath joined the group",
          do
            cath <## "#team: you joined the group"
            cath <## "#team: member bob (Bob) is connected",
          do
            bob <## "#team: alice added cath (Catherine) to the group (connecting...)"
            bob <## "#team: new member cath is connected"
        ]
      cath ##> "/i #team bob"
      cath <## "group ID: 1"
      cath <##. "member ID: "
      cath <## "supporter badge - active"
      cath <## "expires 2100-01-01"
      cath <## "receiving messages via: localhost"
      cath <## "sending messages via: localhost"
      cath <## "connection not verified, use /code command to see security code"
      cath <## currentChatVRangeInfo

testUserBadgeGroupHandshakeOldMember :: HasCallStack => TestParams -> IO ()
testUserBadgeGroupHandshakeOldMember ps = do
  Right (pk, sk) <- bbsKeyGen
  let cfg = testCfg {badgePublicKeys = testBadgeKeys pk}
      oldCfg = cfg {chatVRange = mkVersionRange (VersionChat 9) (VersionChat 17)}
  withNewTestChatCfg ps oldCfg "alice" aliceProfile $ \alice ->
    withNewTestChatCfg ps cfg "bob" bobProfile $ \bob ->
      withNewTestChatCfg ps oldCfg "cath" cathProfile $ \cath -> do
        connectUsers alice bob
        addTestBadge bob =<< issueTestBadge sk futureDate
        createGroup2' "team" alice (bob, GRAdmin) False
        memberProofHeader alice "team" "bob" `shouldReturn` Nothing
        connectUsers alice cath
        addMember "team" alice cath GRAdmin
        cath ##> "/j team"
        concurrentlyN_
          [ alice <## "#team: cath joined the group",
            do
              cath <## "#team: you joined the group"
              cath <## "#team: member bob (Bob) is connected",
            do
              bob <## "#team: alice added cath (Catherine) to the group (connecting...)"
              bob <## "#team: new member cath is connected"
          ]
        memberBadgeHeader cath "team" "bob" `shouldReturn` Nothing

testUserBadgeGroupUpdate :: HasCallStack => TestParams -> IO ()
testUserBadgeGroupUpdate ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg3 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile cathProfile (test sk) ps
  where
    test sk alice bob cath = do
      createGroup3 "team" alice bob cath
      addTestBadge bob =<< issueTestBadge sk futureDate
      bob #> "#team hello"
      alice <# "#team bob> hello"
      cath <# "#team bob> hello"
      cath ##> "/i #team bob"
      cath <## "group ID: 1"
      cath <##. "member ID: "
      cath <## "supporter badge - active"
      cath <## "expires 2100-01-01"
      cath <## "receiving messages via: localhost"
      cath <## "sending messages via: localhost"
      cath <## "connection not verified, use /code command to see security code"
      cath <## currentChatVRangeInfo

testUserBadgeContactAddress :: HasCallStack => TestParams -> IO ()
testUserBadgeContactAddress ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test sk) ps
  where
    test sk alice bob = do
      addTestBadge alice =<< issueTestBadge sk futureDate
      alice ##> "/ad"
      (shortLink, cLink) <- getContactLinks alice True
      -- the address link data carries the badge proof; the connect plan returns it verified, without crypto
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "contact address: ok to connect"
      sLinkData <- getTermLine bob
      sLinkData `shouldContain` "\"proof\":"
      sLinkData `shouldContain` "\"localBadge\":{\"badge\":{\"badgeType\":\"supporter\""
      sLinkData `shouldContain` "\"status\":\"active\""
      bob ##> ("/c " <> cLink)
      alice <#? bob
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alice (Alice, * supporter): contact is connected")
        (alice <## "bob (Bob): contact is connected")
      bob ##> "/i alice"
      bob <## "contact ID: 2"
      bob <## "supporter badge - active"
      bob <## "expires 2100-01-01"
      bob <## "receiving messages via: localhost"
      bob <## "sending messages via: localhost"
      bob <## "you've shared main profile with this contact"
      bob <## "connection not verified, use /code command to see security code"
      bob <## "quantum resistant end-to-end encryption"
      bob <## currentChatVRangeInfo

testUserBadgeExpired :: HasCallStack => TestParams -> IO ()
testUserBadgeExpired ps = do
  Right (pk, sk) <- bbsKeyGen
  -- expired past the grace period but within the old interval, so the badge is still presented and shown as expired
  expiry <- addUTCTime (-10 * nominalDay) <$> getCurrentTime
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test sk expiry) ps
  where
    test sk expiry alice bob = do
      addTestBadge alice =<< issueTestBadge sk expiry
      -- expired badge: no star
      alice ##> "/p"
      alice <## "user profile: alice (Alice)"
      alice <## "use /p <name> [<bio>] to change it"
      connectUsers alice bob
      bob ##> "/i alice"
      bob <## "contact ID: 2"
      bob <## "supporter badge - expired"
      bob <## ("expires " <> formatTime defaultTimeLocale "%Y-%m-%d" expiry)
      bob <## "receiving messages via: localhost"
      bob <## "sending messages via: localhost"
      bob <## "you've shared main profile with this contact"
      bob <## "connection not verified, use /code command to see security code"
      bob <## "quantum resistant end-to-end encryption"
      bob <## currentChatVRangeInfo

testUserBadgeExpiredOld :: HasCallStack => TestParams -> IO ()
testUserBadgeExpiredOld ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test sk) ps
  where
    test sk alice bob = do
      addTestBadge alice =<< issueTestBadge sk pastDate
      -- a badge that expired over a month ago is not presented to contacts at all
      connectUsers alice bob
      bob ##> "/i alice"
      bob <## "contact ID: 2"
      bob <## "receiving messages via: localhost"
      bob <## "sending messages via: localhost"
      bob <## "you've shared main profile with this contact"
      bob <## "connection not verified, use /code command to see security code"
      bob <## "quantum resistant end-to-end encryption"
      bob <## currentChatVRangeInfo

testUserBadgeIncognito :: HasCallStack => TestParams -> IO ()
testUserBadgeIncognito ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test sk) ps
  where
    test sk alice bob = do
      addTestBadge alice =<< issueTestBadge sk futureDate
      -- an incognito identity must not carry the badge
      bob ##> "/connect"
      inv <- getInvitation bob
      alice ##> ("/connect incognito " <> inv)
      alice <## "confirmation sent!"
      aliceIncognito <- getTermLine alice
      concurrentlyN_
        [ bob <## (aliceIncognito <> ": contact is connected"),
          do
            alice <## ("bob (Bob): contact is connected, your incognito profile for this contact is " <> aliceIncognito)
            alice <## "use /i bob to print out this incognito profile again"
        ]
      bob ##> ("/i " <> aliceIncognito)
      bob <## "contact ID: 2"
      bob <## "receiving messages via: localhost"
      bob <## "sending messages via: localhost"
      bob <## "you've shared main profile with this contact"
      bob <## "connection not verified, use /code command to see security code"
      bob <## "quantum resistant end-to-end encryption"
      bob <## currentChatVRangeInfo

testUserBadgeAddressRequest :: HasCallStack => TestParams -> IO ()
testUserBadgeAddressRequest ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test sk) ps
  where
    test sk alice bob = do
      addTestBadge bob =<< issueTestBadge sk futureDate
      alice ##> "/ad"
      cLink <- getContactLink alice True
      bob ##> ("/c " <> cLink)
      alice <#? bob
      requestBadgeHeader alice "bob" `shouldReturn` Just ("R", BSActive)
      alice ##> "/ac bob"
      alice <## "bob (Bob, * supporter): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob, * supporter): contact is connected")
      fmap snd <$> contactBadgeHeader alice "bob" `shouldReturn` Just BSActive

testUserBadgeAddressRequestRatchet :: HasCallStack => TestParams -> IO ()
testUserBadgeAddressRequestRatchet ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test sk) ps
  where
    test sk alice bob = do
      addTestBadge bob =<< issueTestBadge sk futureDate
      alice ##> "/ad pq_ratchet=on"
      (sLink, _) <- getContactLinks alice True
      bob ##> ("/c " <> sLink)
      alice <#? bob
      requestBadgeHeader alice "bob" `shouldReturn` Just ("CD", BSActive)
      alice ##> "/ac bob"
      alice <## "bob (Bob, * supporter): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob, * supporter): contact is connected")
      fmap snd <$> contactBadgeHeader alice "bob" `shouldReturn` Just BSActive

testUserBadgeInvitationJoin :: HasCallStack => TestParams -> IO ()
testUserBadgeInvitationJoin ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test sk) ps
  where
    test sk alice bob = do
      addTestBadge bob =<< issueTestBadge sk futureDate
      alice ##> "/c"
      inv <- getInvitation alice
      bob ##> ("/c " <> inv)
      bob <## "confirmation sent!"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob, * supporter): contact is connected")
      contactBadgeHeader alice "bob" `shouldReturn` Just ("CD", BSActive)

testUserBadgeAddressConnectRetry :: HasCallStack => TestParams -> IO ()
testUserBadgeAddressConnectRetry ps = do
  Right (pk, sk) <- bbsKeyGen
  let cfg' = testCfg {badgePublicKeys = testBadgeKeys pk, agentConfig = testAgentCfg {persistErrorInterval = 0}}
  withNewTestChatCfgOpts ps cfg' opts' "alice" aliceProfile $ \alice ->
    withNewTestChatCfgOpts ps cfg' opts' "bob" bobProfile $ \bob -> do
      addTestBadge bob =<< issueTestBadge sk futureDate
      withSmpServer' serverCfg' $ do
        alice ##> "/ad"
        (shortLink, fullLink) <- getContactLinks alice True
        bob ##> ("/_connect plan 1 " <> shortLink)
        bob <## "contact address: ok to connect"
        contactSLinkData <- getTermLine bob
        bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
        bob <## "alice: contact is prepared"
      alice <## "disconnected 1 connections on server localhost"
      bob ##> "/_connect contact @2"
      bob <##. "smp agent error: BROKER"
      withSmpServer' serverCfg' $ do
        alice <## "subscribed 1 connections on server localhost"
        threadDelay 250000
        bob ##> "/_connect contact @2"
        bob <## "alice: connection started"
        alice <## "bob (Bob) wants to connect to you!"
        alice <## "to accept: /ac bob"
        alice <## "to reject: /rc bob (the sender will NOT be notified)"
        requestBadgeHeader alice "bob" `shouldReturn` Just ("R", BSActive)
        alice ##> "/ac bob"
        alice <## "bob (Bob, * supporter): accepting contact request, you can send messages to contact"
        concurrently_
          (bob <## "alice (Alice): contact is connected")
          (alice <## "bob (Bob, * supporter): contact is connected")
      alice <## "disconnected 2 connections on server localhost"
      bob <## "disconnected 1 connections on server localhost"
  where
    serverCfg' =
      (smpServerCfg ps)
        { transports = [(smpTestPort2 ps, transport @TLS, False)],
          serverStoreCfg = persistentServerStoreCfg (tmpPath ps)
        }
    opts' =
      testOpts
        { coreOptions =
            testCoreOpts
              { smpServers = ["smp://LcJUMfVhwD8yxjAiSaDzzGF3-kLG4Uh0Fl_ZIjrRwjI=:server_password@localhost:7003"]
              }
        }

testUserBadgeInvitationConnectRetry :: HasCallStack => TestParams -> IO ()
testUserBadgeInvitationConnectRetry ps = do
  Right (pk, sk) <- bbsKeyGen
  let cfg' = testCfg {badgePublicKeys = testBadgeKeys pk, agentConfig = testAgentCfg {persistErrorInterval = 0}}
  withNewTestChatCfgOpts ps cfg' opts' "alice" aliceProfile $ \alice ->
    withNewTestChatCfgOpts ps cfg' opts' "bob" bobProfile $ \bob -> do
      addTestBadge bob =<< issueTestBadge sk futureDate
      withSmpServer' serverCfg' $ do
        alice ##> "/_connect 1"
        (shortLink, fullLink) <- getInvitations alice
        bob ##> ("/_connect plan 1 " <> shortLink)
        bob <## "invitation link: ok to connect"
        contactSLinkData <- getTermLine bob
        bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
        bob <## "alice: contact is prepared"
      alice <## "disconnected 1 connections on server localhost"
      bob ##> "/_connect contact @2"
      bob <##. "smp agent error: BROKER"
      withSmpServer' serverCfg' $ do
        alice <## "subscribed 1 connections on server localhost"
        threadDelay 250000
        bob ##> "/_connect contact @2"
        bob <## "alice: connection started"
        concurrently_
          (bob <## "alice (Alice): contact is connected")
          (alice <## "bob (Bob, * supporter): contact is connected")
        contactBadgeHeader alice "bob" `shouldReturn` Just ("CD", BSActive)
      alice <## "disconnected 1 connections on server localhost"
      bob <## "disconnected 1 connections on server localhost"
  where
    serverCfg' =
      (smpServerCfg ps)
        { transports = [(smpTestPort2 ps, transport @TLS, False)],
          serverStoreCfg = persistentServerStoreCfg (tmpPath ps)
        }
    opts' =
      testOpts
        { coreOptions =
            testCoreOpts
              { smpServers = ["smp://LcJUMfVhwD8yxjAiSaDzzGF3-kLG4Uh0Fl_ZIjrRwjI=:server_password@localhost:7003"]
              }
        }

testUserBadgeOtherBinding :: HasCallStack => TestParams -> IO ()
testUserBadgeOtherBinding ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test pk sk) ps
  where
    test pk sk alice bob = do
      addTestBadge alice =<< issueTestBadge sk futureDate
      alice ##> "/c"
      inv <- getInvitation alice
      bob ##> ("/c " <> inv)
      bob <## "confirmation sent!"
      concurrently_
        (bob <## "alice (Alice, * supporter): contact is connected")
        (alice <## "bob (Bob): contact is connected")
      contactBadgeHeader bob "alice" `shouldReturn` Just ("CD", BSActive)
      legend <- issueTestBadgeType sk BTLegend futureDate
      Right otherProof <- badgeProof pk legend (PHChat $ encodeChatBinding CBGroup "other chat")
      withCCUser alice $ \user -> do
        ct <- getTestCCContact alice 2
        let p = (userProfileDirect user Nothing (Just ct) True) {badge = Just otherProof}
        runExceptT (sendDirectContactMessage user ct (XInfo p Nothing)) `runReaderT` chatController alice
          >>= either (fail . show) (\_ -> pure ())
      alice #> "@bob hi"
      bob <# "alice *> hi"
      contactBadgeHeader bob "alice" `shouldReturn` Just ("CD", BSActive)
      bob ##> "/i alice"
      bob <## "contact ID: 2"
      bob <## "supporter badge - active"
      bob <## "expires 2100-01-01"
      bob <## "receiving messages via: localhost"
      bob <## "sending messages via: localhost"
      bob <## "you've shared main profile with this contact"
      bob <## "connection not verified, use /code command to see security code"
      bob <## "quantum resistant end-to-end encryption"
      bob <## currentChatVRangeInfo

testUserBadgeGroupLinkJoiner :: HasCallStack => TestParams -> IO ()
testUserBadgeGroupLinkJoiner ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test sk) ps
  where
    test sk alice bob = do
      addTestBadge bob =<< issueTestBadge sk futureDate
      alice ##> "/g team"
      alice <## "group #team is created"
      alice <## "to add members use /a team <name> or /create link #team"
      alice ##> "/create link #team"
      gLink <- getGroupLink alice "team" GRMember True
      alice ##> "/_stop"
      alice <## "chat stopped"
      bob ##> ("/c " <> gLink)
      bob <## "connection request sent!"
      bob ##> "/_stop"
      bob <## "chat stopped"
      alice ##> "/_start"
      alice <### ["chat started", "subscribed 1 connections on server localhost", "bob (Bob): accepting request to join group #team..."]
      memberBadgeHeader alice "team" "bob" `shouldReturn` Just ("R", BSActive)
      bob ##> "/_start"
      concurrentlyN_
        [ alice <## "#team: bob joined the group",
          bob
            <### [ "chat started",
                   "subscribed 1 connections on server localhost",
                   "#team: joining the group...",
                   "#team: you joined the group"
                 ]
        ]
      memberBadgeHeader alice "team" "bob" `shouldReturn` Just ("CG", BSActive)

testUserBadgeIntroduced :: HasCallStack => TestParams -> IO ()
testUserBadgeIntroduced ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg3 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile cathProfile (test sk) ps
  where
    test sk alice bob cath = do
      addTestBadge bob =<< issueTestBadge sk futureDate
      alice ##> "/g team"
      alice <## "group #team is created"
      alice <## "to add members use /a team <name> or /create link #team"
      alice ##> "/create link #team"
      gLink <- getGroupLink alice "team" GRMember True
      bob ##> ("/c " <> gLink)
      bob <## "connection request sent!"
      alice <## "bob (Bob): accepting request to join group #team..."
      concurrentlyN_
        [ alice <## "#team: bob joined the group",
          do
            bob <## "#team: joining the group..."
            bob <## "#team: you joined the group"
        ]
      memberBadgeHeader alice "team" "bob" `shouldReturn` Just ("CG", BSActive)
      bob ##> "/_stop"
      bob <## "chat stopped"
      cath ##> ("/c " <> gLink)
      cath <## "connection request sent!"
      alice <## "cath (Catherine): accepting request to join group #team..."
      concurrentlyN_
        [ alice <## "#team: cath joined the group",
          do
            cath <## "#team: joining the group..."
            cath <## "#team: you joined the group"
        ]
      alice #> "#team hello"
      cath <# "#team alice> hello"
      memberBadgeHeader cath "team" "bob" `shouldReturn` Just ("CG", BSActive)

testUserBadgeInvitedIntroduced :: HasCallStack => TestParams -> IO ()
testUserBadgeInvitedIntroduced ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg3 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile cathProfile (test sk) ps
  where
    test sk alice bob cath = do
      createGroup2 "team" alice cath
      connectUsers alice bob
      addTestBadge bob =<< issueTestBadge sk futureDate
      bob #> "@alice hi"
      alice <# "bob *> hi"
      cath ##> "/_stop"
      cath <## "chat stopped"
      addMember "team" alice bob GRAdmin
      bob ##> "/j team"
      concurrently_
        (alice <## "#team: bob joined the group")
        (bob <## "#team: you joined the group")
      memberBadgeHeader alice "team" "bob" `shouldReturn` Just ("CD", BSActive)
      memberProofHeader alice "team" "bob" `shouldReturn` Just "CG"
      bob ##> "/_stop"
      bob <## "chat stopped"
      cath ##> "/_start"
      cath <### ["chat started", "subscribed 2 connections on server localhost", "#team: alice added bob (Bob) to the group (connecting...)"]
      memberBadgeHeader cath "team" "bob" `shouldReturn` Just ("CG", BSActive)

testUserBadgeInvitingHost :: HasCallStack => TestParams -> IO ()
testUserBadgeInvitingHost ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test sk) ps
  where
    test sk alice bob = do
      connectUsers alice bob
      addTestBadge alice =<< issueTestBadge sk futureDate
      alice #> "@bob hi"
      bob <# "alice *> hi"
      createGroup2' "team" alice (bob, GRAdmin) False
      memberBadgeHeader bob "team" "alice" `shouldReturn` Just ("CD", BSActive)
      memberProofHeader bob "team" "alice" `shouldReturn` Just "CG"

testUserBadgeMemberRemoved :: HasCallStack => TestParams -> IO ()
testUserBadgeMemberRemoved ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test sk) ps
  where
    test sk alice bob = do
      addTestBadge bob =<< issueTestBadge sk futureDate
      alice ##> "/g team"
      alice <## "group #team is created"
      alice <## "to add members use /a team <name> or /create link #team"
      alice ##> "/create link #team"
      gLink <- getGroupLink alice "team" GRMember True
      bob ##> ("/c " <> gLink)
      bob <## "connection request sent!"
      alice <## "bob (Bob): accepting request to join group #team..."
      concurrentlyN_
        [ alice <## "#team: bob joined the group",
          do
            bob <## "#team: joining the group..."
            bob <## "#team: you joined the group"
        ]
      memberProofHeader alice "team" "bob" `shouldReturn` Just "CG"
      addTestBadge bob =<< issueTestBadge sk pastDate
      bob #> "#team hi"
      alice <# "#team bob> hi"
      memberProofHeader alice "team" "bob" `shouldReturn` Nothing
      memberBadgeHeader alice "team" "bob" `shouldReturn` Nothing

testUserBadgeContactMemberRemoved :: HasCallStack => TestParams -> IO ()
testUserBadgeContactMemberRemoved ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test sk) ps
  where
    test sk alice bob = do
      createGroup2 "team" alice bob
      addTestBadge bob =<< issueTestBadge sk futureDate
      bob #> "#team hello"
      alice <# "#team bob> hello"
      memberProofHeader alice "team" "bob" `shouldReturn` Just "CG"
      addTestBadge bob =<< issueTestBadge sk pastDate
      bob #> "#team hi"
      alice <# "#team bob> hi"
      memberProofHeader alice "team" "bob" `shouldReturn` Nothing

testUserBadgeInvitationLinkData :: HasCallStack => TestParams -> IO ()
testUserBadgeInvitationLinkData ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test sk) ps
  where
    test sk alice bob = do
      addTestBadge alice =<< issueTestBadge sk futureDate
      alice ##> "/_connect 1"
      (shortLink, fullLink) <- getInvitations alice
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "invitation link: ok to connect"
      sLinkData <- getTermLine bob
      sLinkData `shouldContain` "\"localBadge\":{\"badge\":{\"badgeType\":\"supporter\""
      sLinkData `shouldContain` "\"status\":\"active\""
      bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> sLinkData)
      bob <## "alice: contact is prepared"
      contactBadgeHeader bob "alice" `shouldReturn` Just ("L", BSActive)

testUserBadgeAddressFirstShortLink :: HasCallStack => TestParams -> IO ()
testUserBadgeAddressFirstShortLink ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test sk) ps
  where
    test sk alice bob = do
      addTestBadge alice =<< issueTestBadge sk futureDate
      alice ##> "/ad"
      _ <- getContactLinks alice True
      withCCTransaction alice $ \db -> DB.execute_ db "UPDATE user_contact_links SET short_link_contact = NULL"
      alice ##> "/_short_link_address 1"
      (shortLink, _) <- getContactLinks alice False
      alice <## "auto_accept off"
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "contact address: ok to connect"
      sLinkData <- getTermLine bob
      sLinkData `shouldContain` "\"localBadge\":{\"badge\":{\"badgeType\":\"supporter\""
      sLinkData `shouldContain` "\"status\":\"active\""

testUserBadgeMemberOtherBinding :: HasCallStack => TestParams -> IO ()
testUserBadgeMemberOtherBinding ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg3 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile cathProfile (test pk sk) ps
  where
    test pk sk alice bob cath = do
      createGroup3 "team" alice bob cath
      addTestBadge bob =<< issueTestBadge sk futureDate
      bob #> "#team hello"
      alice <# "#team bob> hello"
      cath <# "#team bob> hello"
      memberBadgeHeader cath "team" "bob" `shouldReturn` Just ("CG", BSActive)
      legend <- issueTestBadgeType sk BTLegend futureDate
      Right otherProof <- badgeProof pk legend (PHChat $ encodeChatBinding CBGroup "other member")
      sendTestMemberProof bob 1 otherProof
      bob #> "#team hi"
      alice <# "#team bob> hi"
      cath <# "#team bob> hi"
      memberProofHeader cath "team" "bob" `shouldReturn` Just "CG"
      cath ##> "/i #team bob"
      cath <## "group ID: 1"
      cath <##. "member ID: "
      cath <## "supporter badge - active"
      cath <## "expires 2100-01-01"
      cath <## "receiving messages via: localhost"
      cath <## "sending messages via: localhost"
      cath <## "connection not verified, use /code command to see security code"
      cath <## currentChatVRangeInfo

testUserBadgeLinkDataOtherLink :: HasCallStack => TestParams -> IO ()
testUserBadgeLinkDataOtherLink ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (testCfg {badgePublicKeys = testBadgeKeys pk}) aliceProfile bobProfile (test pk sk) ps
  where
    test pk sk alice bob = do
      cred <- issueTestBadge sk futureDate
      addTestBadge alice cred
      alice ##> "/_connect 1"
      (shortLink, _) <- getInvitations alice
      Right otherProof <- badgeProof pk cred (PHLink "other link key")
      setTestInvLinkData alice $ ContactShortLinkData aliceProfile {badge = Just otherProof} Nothing False Nothing Nothing
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "invitation link: ok to connect"
      sLinkData <- getTermLine bob
      sLinkData `shouldContain` "\"proof\":"
      sLinkData `shouldNotContain` "localBadge"

testUserBadgeLinkDataNoProof :: HasCallStack => TestParams -> IO ()
testUserBadgeLinkDataNoProof =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      alice ##> "/_connect 1"
      (shortLink, _) <- getInvitations alice
      let shownBadge = ShownBadge BadgeInfo {badgeType = BTSupporter, badgeExpiry = futureDate, badgeExtra = ""} BSActive
      setTestInvLinkData alice $ ContactShortLinkData aliceProfile Nothing False Nothing (Just shownBadge)
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "invitation link: ok to connect"
      sLinkData <- getTermLine bob
      sLinkData `shouldNotContain` "localBadge"

sendTestMemberProof :: TestCC -> GroupId -> BadgeProof -> IO ()
sendTestMemberProof cc groupId proof =
  withCCUser cc $ \user -> do
    let cxt = storeCxt $ chatController cc
    (g@(GIK gInfo@GroupInfo {membership = m@GroupMember {memberProfile}} gks), members) <- withCCTransaction cc $ \db -> do
      g@(GIK gInfo _) <- runExceptT (getGroupInfoKeys db cxt user groupId) >>= either (fail . show) pure
      members <- getGroupMembers db cxt user gInfo
      pure (g, members)
    let p = (redactedMemberProfile gInfo m $ fromLocalProfile memberProfile) {badge = Just proof}
    runExceptT (sendGroupMessage' user g members (XInfo p (Just $ groupMemberKey gks))) `runReaderT` chatController cc
      >>= either (fail . show) (\_ -> pure ())

setTestInvLinkData :: J.ToJSON a => TestCC -> a -> IO ()
setTestInvLinkData cc linkData = do
  [Only (AgentConnId connId)] <- withCCTransaction cc $ \db -> DB.query_ db "SELECT agent_conn_id FROM connections"
  let ChatController {smpAgent} = chatController cc
  runExceptT (setConnShortLink smpAgent NRMInteractive connId SCMInvitation (UserInvLinkData $ encodeShortLinkData linkData) Nothing False Nothing)
    >>= either (fail . show) (\_ -> pure ())

setTestGroupLinkData :: TestCC -> UserLinkData -> IO ()
setTestGroupLinkData cc linkData = do
  [Only (AgentConnId connId)] <- withCCTransaction cc $ \db ->
    DB.query_ db "SELECT c.agent_conn_id FROM connections c JOIN user_contact_links l ON l.user_contact_link_id = c.user_contact_link_id WHERE l.group_id IS NOT NULL"
  let ChatController {smpAgent} = chatController cc
      contactData = UserContactData {direct = True, owners = [], relays = [], userData = linkData, ratchetKeys = Nothing}
  runExceptT (setConnShortLink smpAgent NRMInteractive connId SCMContact (UserContactLinkData contactData) Nothing False Nothing)
    >>= either (fail . show) (\_ -> pure ())

testUpdateProfileImage :: HasCallStack => TestParams -> IO ()
testUpdateProfileImage =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice ##> "/set profile image data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII="
      alice <## "profile image updated"
      alice ##> "/show profile image"
      alice <## "Profile image:"
      alice <## "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII="
      alice ##> "/delete profile image"
      alice <## "profile image removed"
      alice ##> "/show profile image"
      alice <## "No profile image"
      alice ##> "/_profile 1 {\"displayName\": \"alice2\", \"fullName\": \"\", \"preferences\": {\"receipts\": {\"allow\": \"yes\", \"activated\": true}}}"
      alice <## "user profile is changed to alice2 (your 1 contacts are notified)"
      bob <## "contact alice changed to alice2"
      bob <## "use @alice2 <message> to send messages"
      (bob </)

testSetProfileImageTooLarge :: HasCallStack => TestParams -> IO ()
testSetProfileImageTooLarge =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      -- image within the size limit is accepted
      alice ##> "/set profile image data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII="
      alice <## "profile image updated"
      -- image over the size limit is rejected;
      -- the long command wraps in the virtual terminal, so drain echo lines until the error
      alice `send` ("/set profile image data:image/png;base64," <> take 12500 ("iVBORw0KGgo" <> repeat 'A'))
      let errPrefix = "bad chat command: Profile image is too large"
          expectError = do
            l <- getTermLine alice
            unless (take (length errPrefix) l == errPrefix) expectError
      expectError
      (bob </)

testSetProfileImageFromFile :: HasCallStack => TestParams -> IO ()
testSetProfileImageFromFile ps = testChat aliceProfile test ps
  where
    tmp = tmpPath ps
    pngPath = tmp <> "/avatar.png"
    gifPath = tmp <> "/avatar.gif"
    missingPath = tmp <> "/missing.png"
    emptyPath = tmp <> "/empty.png"
    test alice = do
      -- set profile image from a .jpg file
      alice ##> "/set profile image file ./tests/fixtures/logo.jpg"
      alice <## "profile image updated"
      Profile {image = Just (ImageData img)} <- withCCUser alice $ \User {profile} -> pure $ fromLocalProfile profile
      T.length img `shouldSatisfy` (<= 12500)
      img `shouldSatisfy` ("data:image/jpg;base64," `T.isPrefixOf`)
      B.writeFile pngPath "fake png bytes"
      alice ##> ("/set profile image file " <> pngPath)
      alice <##. "bad chat command: image file cannot be resized"
      -- unsupported extension is rejected
      B.writeFile gifPath "GIF89a"
      alice ##> ("/set profile image file " <> gifPath)
      alice <##. "bad chat command: unsupported image extension"
      -- missing file is rejected
      alice ##> ("/set profile image file " <> missingPath)
      alice <##. "bad chat command: image file not found"
      -- empty file is rejected
      B.writeFile emptyPath ""
      alice ##> ("/set profile image file " <> emptyPath)
      alice <##. "bad chat command: image file is empty"

testAutoAcceptGroupInvitations :: HasCallStack => TestParams -> IO ()
testAutoAcceptGroupInvitations =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      bob ##> "/set accept group invitations on"
      bob <## "ok"
      alice ##> "/g team"
      alice <## "group #team is created"
      alice <## "to add members use /a team <name> or /create link #team"
      alice ##> "/a team bob admin"
      alice <## "invitation to join the group #team sent to bob"
      concurrently_
        (alice <## "#team: bob joined the group")
        (bob <## "#team: you joined the group")

testAutoAcceptGroupInvitationsSecondProfile :: HasCallStack => TestParams -> IO ()
testAutoAcceptGroupInvitationsSecondProfile =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      bob ##> "/create user bob2"
      showActiveUser bob "bob2"
      bob ##> "/set accept group invitations on"
      bob <## "ok"
      connectUsers alice bob
      alice ##> "/g team"
      alice <## "group #team is created"
      alice <## "to add members use /a team <name> or /create link #team"
      alice ##> "/a team bob2 admin"
      alice <## "invitation to join the group #team sent to bob2"
      concurrently_
        (alice <## "#team: bob2 joined the group")
        (bob <## "#team: you joined the group")

testAutoAcceptGroupInvitationsInactiveProfile :: HasCallStack => TestParams -> IO ()
testAutoAcceptGroupInvitationsInactiveProfile =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      bob ##> "/create user bob2"
      showActiveUser bob "bob2"
      bob ##> "/set accept group invitations on"
      bob <## "ok"
      connectUsers alice bob
      -- switch away: bob2 now has auto-accept on but is NOT the active profile
      bob ##> "/user bob"
      showActiveUser bob "bob (Bob)"
      alice ##> "/g team"
      alice <## "group #team is created"
      alice <## "to add members use /a team <name> or /create link #team"
      alice ##> "/a team bob2 admin"
      alice <## "invitation to join the group #team sent to bob2"
      concurrently_
        (alice <## "#team: bob2 joined the group")
        (bob <## "[user: bob2] #team: you joined the group")

testMultiWordProfileNames :: HasCallStack => TestParams -> IO ()
testMultiWordProfileNames =
  testChat3 aliceProfile' bobProfile' cathProfile' $
    \alice bob cath -> do
      cath ##> "/set accept member contacts on"
      cath <## "ok"

      alice ##> "/c"
      inv <- getInvitation alice
      bob ##> ("/c " <> inv)
      bob <## "confirmation sent!"
      concurrently_
        (bob <## "'Alice Jones': contact is connected")
        (alice <## "'Bob James': contact is connected")
      alice #> "@'Bob James' hi"
      bob <# "'Alice Jones'> hi"
      alice ##> "/g 'Our Team'"
      alice <## "group #'Our Team' is created"
      alice <## "to add members use /a 'Our Team' <name> or /create link #'Our Team'"
      alice ##> "/a 'Our Team' 'Bob James' admin"
      alice <## "invitation to join the group #'Our Team' sent to 'Bob James'"
      bob <## "#'Our Team': 'Alice Jones' invites you to join the group as admin"
      bob <## "use /j 'Our Team' to accept"
      bob ##> "/j 'Our Team'"
      bob <## "#'Our Team': you joined the group"
      alice <## "#'Our Team': 'Bob James' joined the group"
      bob ##> "/c"
      inv' <- getInvitation bob
      cath ##> ("/c " <> inv')
      cath <## "confirmation sent!"
      concurrently_
        (cath <## "'Bob James': contact is connected")
        (bob <## "'Cath Johnson': contact is connected")
      bob ##> "/a 'Our Team' 'Cath Johnson'"
      bob <## "invitation to join the group #'Our Team' sent to 'Cath Johnson'"
      cath <## "#'Our Team': 'Bob James' invites you to join the group as member"
      cath <## "use /j 'Our Team' to accept"
      cath ##> "/j 'Our Team'"
      concurrentlyN_
        [ bob <## "#'Our Team': 'Cath Johnson' joined the group",
          do
            cath <## "#'Our Team': you joined the group"
            cath <## "#'Our Team': member 'Alice Jones' is connected",
          do
            alice <## "#'Our Team': 'Bob James' added 'Cath Johnson' to the group (connecting...)"
            alice <## "#'Our Team': new member 'Cath Johnson' is connected"
        ]
      bob #> "#'Our Team' hi"
      alice <# "#'Our Team' 'Bob James'> hi"
      cath <# "#'Our Team' 'Bob James'> hi"
      alice `send` "@'Cath Johnson' hello"
      alice
        <### [ "member #'Our Team' 'Cath Johnson' does not have direct connection, creating",
               "contact for member #'Our Team' 'Cath Johnson' is created",
               "sent invitation to connect directly to member #'Our Team' 'Cath Johnson'",
               WithTime "@'Cath Johnson' hello"
             ]
      cath <## "#'Our Team' 'Alice Jones' is creating direct contact 'Alice Jones' with you"
      cath <# "'Alice Jones'> hello"
      cath <## "'Alice Jones': you can send messages to contact"
      cath <## "'Alice Jones': contact is connected"
      alice <## "'Cath Johnson': contact is connected"
      cath ##> "/p 'Cath J'"
      cath <## "user profile is changed to 'Cath J' (your 2 contacts are notified)"
      alice <## "contact 'Cath Johnson' changed to 'Cath J'"
      alice <## "use @'Cath J' <message> to send messages"
      bob <## "contact 'Cath Johnson' changed to 'Cath J'"
      bob <## "use @'Cath J' <message> to send messages"
      alice #> "@'Cath J' hi"
      cath <# "'Alice Jones'> hi"
  where
    aliceProfile' = baseProfile {displayName = "Alice Jones"}
    bobProfile' = baseProfile {displayName = "Bob James"}
    cathProfile' = baseProfile {displayName = "Cath Johnson"}
    baseProfile = Profile {displayName = "", fullName = "", shortDescr = Nothing, description = Nothing, image = Nothing, contactLink = Nothing, peerType = Nothing, preferences = defaultPrefs, badge = Nothing, contactDomain = Nothing}

testUserContactLink :: HasCallStack => TestParams -> IO ()
testUserContactLink =
  testChatOpts3 testOptsNoFullLinks aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
      alice ##> "/ad"
      cLink <- getContactLink_ alice True
      alice <// 100000 -- the "contact link for old clients" line is dropped when showFullLinks is off
      bob ##> ("/c " <> cLink)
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

      cath ##> ("/c " <> cLink)
      alice <#? cath
      alice @@@ [("@cath", "Audio/video calls: enabled"), ("@bob", "hey")]
      alice ##> "/ac cath"
      alice <## "cath (Catherine): accepting contact request, you can send messages to contact"
      concurrently_
        (cath <## "alice (Alice): contact is connected")
        (alice <## "cath (Catherine): contact is connected")
      threadDelay 100000
      alice @@@ [("@cath", lastChatFeature), ("@bob", "hey")]
      alice <##> cath

testRotateAddressRatchetKeys :: HasCallStack => TestParams -> IO ()
testRotateAddressRatchetKeys =
  testChatOpts2 testOptsNoFullLinks aliceProfile bobProfile $ \alice bob -> do
    alice ##> "/ad"
    sLink1 <- getContactLink_ alice True
    alice ##> ("/_connect plan 1 " <> sLink1)
    alice <## "contact address: own address"
    alice ##> "/_rotate_address_keys 1"
    sLink2 <- getContactLink_ alice False
    alice <## "auto_accept off"
    -- rotated address keeps the same identity (still recognized as own address)
    alice ##> ("/_connect plan 1 " <> sLink2)
    alice <## "contact address: own address"
    -- and it still works for connecting
    bob ##> ("/c " <> sLink2)
    alice <#? bob
    alice ##> "/ac bob"
    alice <## "bob (Bob): accepting contact request, you can send messages to contact"
    concurrently_
      (bob <## "alice (Alice): contact is connected")
      (alice <## "bob (Bob): contact is connected")
    alice <##> bob

testCreateAddressOnServer :: HasCallStack => TestParams -> IO ()
testCreateAddressOnServer ps = testChat aliceProfile test ps
  where
    tmp = tmpPath ps
    -- second SMP server, distinct from alice's configured server
    altServer = smpServer2Str ps
    altServerCfg =
      (smpServerCfg ps)
        { transports = [(smpTestPort2 ps, transport @TLS, False)],
          serverStoreCfg = persistentServerStoreCfg tmp
        }
    test alice = do
      withSmpServer' altServerCfg $ do
        -- without a server the address is created on the configured server
        alice ##> "/_address 1"
        (_, defaultLink) <- getContactLinks alice True
        defaultLink `shouldContain` ("localhost%3A" <> smpTestPort ps) -- server is URL-encoded in the link
        alice ##> "/_delete_address 1"
        alice <## "Your chat address is deleted - accepted contacts will remain connected."
        alice <## "To create a new chat address use /ad"
        -- with a server the address is pinned to the requested server
        alice ##> ("/_address 1 " <> altServer)
        (_, pinnedLink) <- getContactLinks alice True
        pinnedLink `shouldContain` ("localhost%3A" <> smpTestPort2 ps)
      alice <## "disconnected 1 connections on server localhost"

testRetryConnectingViaContactLink :: HasCallStack => TestParams -> IO ()
testRetryConnectingViaContactLink ps = testChatCfgOpts2 cfg' opts' aliceProfile bobProfile test ps
  where
    tmp = tmpPath ps
    test alice bob = do
      cLink <- withSmpServer' serverCfg' $ do
        alice ##> "/ad"
        getContactLink alice True
      alice <## "disconnected 1 connections on server localhost"
      bob ##> ("/_connect plan 1 " <> cLink)
      bob <## "contact address: ok to connect"
      _sLinkData <- getTermLine bob
      bob ##> ("/_connect 1 " <> cLink)
      bob <##. "smp agent error: BROKER"
      withSmpServer' serverCfg' $ do
        alice <## "subscribed 1 connections on server localhost"
        threadDelay 250000
        bob ##> ("/_connect plan 1 " <> cLink)
        bob <## "contact address: ok to connect"
        _sLinkData <- getTermLine bob
        bob ##> ("/_connect 1 " <> cLink)
        alice <#? bob
      alice <## "disconnected 1 connections on server localhost"
      bob <## "disconnected 1 connections on server localhost"
      alice ##> "/ac bob"
      alice <##. "smp agent error: BROKER"
      withSmpServer' serverCfg' $ do
        alice <## "subscribed 1 connections on server localhost"
        bob <## "subscribed 1 connections on server localhost"
        alice ##> "/ac bob"
        alice <## "bob (Bob): accepting contact request, you can send messages to contact"
        concurrently_
          (bob <## "alice (Alice): contact is connected")
          (alice <## "bob (Bob): contact is connected")
        alice #> "@bob message 1"
        bob <# "alice> message 1"
        bob #> "@alice message 2"
        alice <# "bob> message 2"
      alice <## "disconnected 2 connections on server localhost"
      bob <## "disconnected 1 connections on server localhost"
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

testRetryConnectingContactViaAddress :: HasCallStack => TestParams -> IO ()
testRetryConnectingContactViaAddress ps =
  withNewTestChatOpts ps testOptsNoFullLinks "alice" aliceProfile $ \alice ->
    withNewTestChatCfgOpts ps cfg' opts' "bob" bobProfile $ \bob -> do
      alice ##> "/ad"
      sLink <- getContactLink_ alice True
      alice ##> "/pa on"
      alice <## "new contact address set"
      rotateAddressKeys alice
      case A.parseOnly strP (B.pack sLink) of
        Left _ -> error "error parsing contact link"
        Right shortLink -> do
          void $ withCCUser bob $ \user -> withCCTransaction bob $ \db -> runExceptT $ createContact db (storeCxt $ chatController bob) user aliceProfile {contactLink = Just shortLink}
          bob ##> "/_connect contact 1 2"
          bob <##. "smp agent error: BROKER"
          rotateAddressKeys alice
          withSmpServer' serverCfg' $ do
            bob ##> "/_connect contact 1 2"
            bob <## "connection request sent!"
            alice <## "bob (Bob) wants to connect to you!"
            alice <## "to accept: /ac bob"
            alice <## "to reject: /rc bob (the sender will NOT be notified)"
            alice ##> "/ac bob"
            alice <## "bob (Bob): accepting contact request, you can send messages to contact"
            concurrently_
              (bob <## "alice (Alice): contact is connected")
              (alice <## "bob (Bob): contact is connected")
            alice <##> bob
          bob <## "disconnected 1 connections on server localhost"
  where
    rotateAddressKeys alice = do
      alice ##> "/_rotate_address_keys 1"
      _ <- getContactLink_ alice False
      alice <## "auto_accept off"
    serverCfg' = (smpServerCfg ps) {transports = [(smpTestPort2 ps, transport @TLS, False)]}
    cfg' = testCfg {agentConfig = testAgentCfg {persistErrorInterval = 0}}
    opts' =
      testOpts
        { coreOptions =
            testCoreOpts
              { smpServers = ["smp://LcJUMfVhwD8yxjAiSaDzzGF3-kLG4Uh0Fl_ZIjrRwjI=:server_password@localhost:7003"]
              }
        }

testProfileLink :: HasCallStack => TestParams -> IO ()
testProfileLink =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> do
      alice ##> "/ad"
      (sLink, _cLink) <- getContactLinks alice True

      bob ##> ("/c " <> sLink)
      alice <#? bob
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob): contact is connected")
      alice <##> bob

      alice ##> "/pa on"
      alice <## "new contact address set"

      bob <## "alice set new contact address, use /info alice to view"
      checkAliceProfileLink bob sLink

      cath ##> ("/c " <> sLink)
      alice <#? cath
      alice ##> "/ac cath"
      alice <## "cath (Catherine): accepting contact request, you can send messages to contact"
      concurrently_
        (cath <## "alice (Alice): contact is connected")
        (alice <## "cath (Catherine): contact is connected")
      alice <##> cath

      checkAliceProfileLink cath sLink

      alice ##> "/pa off"
      alice <## "contact address removed"

      bob <## "alice removed contact address"
      checkAliceNoProfileLink bob

      cath <## "alice removed contact address"
      checkAliceNoProfileLink cath

      alice ##> "/pa on"
      alice <## "new contact address set"

      bob <## "alice set new contact address, use /info alice to view"
      checkAliceProfileLink bob sLink

      cath <## "alice set new contact address, use /info alice to view"
      checkAliceProfileLink cath sLink

      alice ##> "/da"
      alice <## "Your chat address is deleted - accepted contacts will remain connected."
      alice <## "To create a new chat address use /ad"

      bob <## "alice removed contact address"
      checkAliceNoProfileLink bob

      cath <## "alice removed contact address"
      checkAliceNoProfileLink cath
  where
    checkAliceProfileLink cc sLink = do
      cc ##> "/info alice"
      cc <## "contact ID: 2"
      cc <##. "receiving messages via"
      cc <##. "sending messages via"
      cc <## ("contact address: " <> sLink)
      cc <## "you've shared main profile with this contact"
      cc <## "connection not verified, use /code command to see security code"
      cc <## "quantum resistant end-to-end encryption"
      cc <## currentChatVRangeInfo
    checkAliceNoProfileLink cc = do
      cc ##> "/info alice"
      cc <## "contact ID: 2"
      cc <##. "receiving messages via"
      cc <##. "sending messages via"
      cc <## "you've shared main profile with this contact"
      cc <## "connection not verified, use /code command to see security code"
      cc <## "quantum resistant end-to-end encryption"
      cc <## currentChatVRangeInfo

testUserContactLinkAutoAccept :: HasCallStack => TestParams -> IO ()
testUserContactLinkAutoAccept =
  testChat4 aliceProfile bobProfile cathProfile danProfile $
    \alice bob cath dan -> do
      alice ##> "/ad"
      cLink <- getContactLink alice True

      bob ##> ("/c " <> cLink)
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

      alice ##> "/auto_accept on"
      alice <## "auto_accept on"

      cath ##> ("/c " <> cLink)
      cath <## "connection request sent!"
      alice <## "cath (Catherine): accepting contact request..."
      alice <## "cath (Catherine): you can send messages to contact"
      concurrently_
        (cath <## "alice (Alice): contact is connected")
        (alice <## "cath (Catherine): contact is connected")
      threadDelay 100000
      alice @@@ [("@cath", lastChatFeature), ("@bob", "hey")]
      alice <##> cath

      alice ##> "/auto_accept off"
      alice <## "auto_accept off"

      dan ##> ("/c " <> cLink)
      alice <#? dan
      alice @@@ [("@dan", "Audio/video calls: enabled"), ("@cath", "hey"), ("@bob", "hey")]
      alice ##> "/ac dan"
      alice <## "dan (Daniel): accepting contact request, you can send messages to contact"
      concurrently_
        (dan <## "alice (Alice): contact is connected")
        (alice <## "dan (Daniel): contact is connected")
      threadDelay 100000
      alice @@@ [("@dan", lastChatFeature), ("@cath", "hey"), ("@bob", "hey")]
      alice <##> dan

testDeduplicateContactRequests :: HasCallStack => TestParams -> IO ()
testDeduplicateContactRequests = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> do
    alice ##> "/ad"
    cLink <- getContactLink alice True

    bob ##> ("/c " <> cLink)
    alice <#? bob
    alice @@@ [("@bob", "Audio/video calls: enabled")]
    bob @@@! [(":1", "", Just ConnJoined)]

    bob ##> ("/c " <> cLink)
    alice <#? bob
    bob ##> ("/c " <> cLink)
    alice <#? bob
    alice @@@ [("@bob", "Audio/video calls: enabled")]
    bob @@@! [(":3", "", Just ConnJoined), (":2", "", Just ConnJoined), (":1", "", Just ConnJoined)]
    checkPendingInvitations alice 1

    alice ##> "/ac bob"
    alice <## "bob (Bob): accepting contact request, you can send messages to contact"
    concurrently_
      (bob <## "alice (Alice): contact is connected")
      (alice <## "bob (Bob): contact is connected")
    checkPendingInvitations alice 0

    bob ##> ("/c " <> cLink)
    bob <## "contact address: known contact alice"
    bob <## "use @alice <message> to send messages"
    threadDelay 100000
    alice @@@ [("@bob", lastChatFeature)]
    bob @@@ [("@alice", lastChatFeature), (":2", ""), (":1", "")]
    bob ##> "/_delete :1"
    bob <## "connection :1 deleted"
    bob ##> "/_delete :2"
    bob <## "connection :2 deleted"

    alice <##> bob
    alice @@@ [("@bob", "hey")]
    bob @@@ [("@alice", "hey")]

    bob ##> ("/c " <> cLink)
    bob <## "contact address: known contact alice"
    bob <## "use @alice <message> to send messages"

    alice <##> bob
    -- TODO [short links] test falls here because alice has 2 sets of feature items
    -- alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(1, "hi"), (0, "hey"), (1, "hi"), (0, "hey")])
    bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "hi"), (1, "hey"), (0, "hi"), (1, "hey")])

    cath ##> ("/c " <> cLink)
    alice <#? cath
    alice @@@ [("@cath", "Audio/video calls: enabled"), ("@bob", "hey")]
    alice ##> "/ac cath"
    alice <## "cath (Catherine): accepting contact request, you can send messages to contact"
    concurrently_
      (cath <## "alice (Alice): contact is connected")
      (alice <## "cath (Catherine): contact is connected")
    threadDelay 100000
    alice @@@ [("@cath", lastChatFeature), ("@bob", "hey")]
    alice <##> cath

testDeduplicateContactRequestsProfileChange :: HasCallStack => TestParams -> IO ()
testDeduplicateContactRequestsProfileChange = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> do
    alice ##> "/ad"
    cLink <- getContactLink alice True

    bob ##> ("/c " <> cLink)
    alice <#? bob
    alice @@@ [("@bob", "Audio/video calls: enabled")]

    bob ##> "/p bob"
    bob <## "user bio removed (your 0 contacts are notified)"
    bob ##> ("/c " <> cLink)
    bob <## "connection request sent!"
    alice <## "bob wants to connect to you!"
    alice <## "to accept: /ac bob"
    alice <## "to reject: /rc bob (the sender will NOT be notified)"
    alice @@@ [("@bob", "Audio/video calls: enabled")]

    bob ##> "/p bob Bob Ross"
    bob <## "user bio changed to Bob Ross (your 0 contacts are notified)"
    bob ##> ("/c " <> cLink)
    alice <#? bob
    alice @@@ [("@bob", "Audio/video calls: enabled")]

    bob ##> "/p robert Robert"
    bob <## "user profile is changed to robert (Robert) (your 0 contacts are notified)"
    bob ##> ("/c " <> cLink)
    alice <#? bob
    alice @@@ [("@robert", "Audio/video calls: enabled")]

    alice ##> "/ac bob"
    alice <## "no contact request from bob"
    alice ##> "/ac robert"
    alice <## "robert (Robert): accepting contact request, you can send messages to contact"
    concurrently_
      (bob <## "alice (Alice): contact is connected")
      (alice <## "robert (Robert): contact is connected")

    bob ##> ("/c " <> cLink)
    bob <## "contact address: known contact alice"
    bob <## "use @alice <message> to send messages"
    threadDelay 100000
    alice @@@ [("@robert", lastChatFeature)]
    bob @@@ [("@alice", lastChatFeature), (":3", ""), (":2", ""), (":1", "")]
    bob ##> "/_delete :1"
    bob <## "connection :1 deleted"
    bob ##> "/_delete :2"
    bob <## "connection :2 deleted"
    bob ##> "/_delete :3"
    bob <## "connection :3 deleted"

    alice <##> bob
    alice @@@ [("@robert", "hey")]
    bob @@@ [("@alice", "hey")]

    bob ##> ("/c " <> cLink)
    bob <## "contact address: known contact alice"
    bob <## "use @alice <message> to send messages"

    alice <##> bob
    threadDelay 100000
    -- TODO [short links] test falls here because alice has 2 sets of feature items
    -- alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(1, "hi"), (0, "hey"), (1, "hi"), (0, "hey")])
    bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "hi"), (1, "hey"), (0, "hi"), (1, "hey")])

    cath ##> ("/c " <> cLink)
    alice <#? cath
    alice @@@ [("@cath", "Audio/video calls: enabled"), ("@robert", "hey")]
    alice ##> "/ac cath"
    alice <## "cath (Catherine): accepting contact request, you can send messages to contact"
    concurrently_
      (cath <## "alice (Alice): contact is connected")
      (alice <## "cath (Catherine): contact is connected")
    threadDelay 100000
    alice @@@ [("@cath", lastChatFeature), ("@robert", "hey")]
    alice <##> cath

testDuplicateContactRequestConnected :: HasCallStack => TestParams -> IO ()
testDuplicateContactRequestConnected = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    alice ##> "/ad"
    (sLink, cLink) <- getContactLinks alice True
    bob ##> ("/c " <> cLink)
    alice <#? bob
    alice ##> "/ac bob"
    alice <## "bob (Bob): accepting contact request, you can send messages to contact"
    concurrently_
      (bob <## "alice (Alice): contact is connected")
      (alice <## "bob (Bob): contact is connected")
    [Only xContactId] <- withCCTransaction alice $ \db -> DB.query_ db "SELECT xcontact_id FROM contacts WHERE local_display_name = 'bob'"
    sendAddressRequest bob sLink $ encodeConnInfo $ XContact bobProfile Nothing (Just xContactId) Nothing Nothing
    alice <## "bob (Bob): sent you a duplicate contact request, but you are already connected, no action needed"
    checkPendingInvitations alice 0
    alice <##> bob

testContactRequestsInvalidMessages :: HasCallStack => TestParams -> IO ()
testContactRequestsInvalidMessages = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    alice ##> "/ad"
    (sLink, cLink) <- getContactLinks alice True
    sendAddressRequest bob sLink $ pure "invalid"
    alice <##. "chat message error: "
    sendAddressRequest bob sLink $ encodeConnInfo XOk
    bob ##> ("/c " <> cLink)
    alice <#? bob
    checkPendingInvitations alice 1
    alice ##> "/ac bob"
    alice <## "bob (Bob): accepting contact request, you can send messages to contact"
    concurrently_
      (bob <## "alice (Alice): contact is connected")
      (alice <## "bob (Bob): contact is connected")
    alice <##> bob

sendAddressRequest :: TestCC -> String -> CM B.ByteString -> IO ()
sendAddressRequest cc address encodeInfo =
  withCCUser cc $ \user -> do
    sLink <- either fail pure $ strDecode @ShortLinkContact (B.pack address)
    let sendRequest = do
          (_, _, cReq, _) <- getShortLinkConnReq NRMInteractive user sLink
          (connId, _) <- withAgent $ \a -> prepareConnectionToJoin a (aUserId user) True cReq PQSupportOff
          connInfo <- encodeInfo
          withAgent $ \a -> joinConnection a NRMInteractive (aUserId user) connId True cReq connInfo PQSupportOff SMSubscribe
    runExceptT sendRequest `runReaderT` chatController cc >>= either (fail . show) (\_ -> pure ())

testRejectContactAndDeleteUserContact :: HasCallStack => TestParams -> IO ()
testRejectContactAndDeleteUserContact = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> do
    alice ##> "/_address 1"
    cLink <- getContactLink alice True
    bob ##> ("/c " <> cLink)
    alice <#? bob
    alice @@@ [("@bob", "Audio/video calls: enabled")]

    alice ##> "/rc bob"
    alice <## "bob: contact request rejected"
    alice @@@ []
    (bob </)

    alice ##> "/_show_address 1"
    cLink' <- getContactLink alice False
    alice <## "auto_accept off"
    cLink' `shouldBe` cLink

    alice ##> "/_delete_address 1"
    alice <## "Your chat address is deleted - accepted contacts will remain connected."
    alice <## "To create a new chat address use /ad"
    (withCCAgentTransaction alice $ \db -> DB.query_ db "SELECT count(1) FROM connections" :: IO [[Int]]) `shouldEventuallyReturn` [[0]]

    cath ##> ("/c " <> cLink)
    cath <## "error: connection authorization failed - this could happen if connection was deleted, secured with different credentials, or due to a bug - please re-create the connection"

testRejectContactNotifySender :: HasCallStack => TestParams -> IO ()
testRejectContactNotifySender =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    alice ##> "/ad pq_ratchet=on"
    (shortLink, fullLink) <- getContactLinks alice True
    bob ##> ("/_connect plan 1 " <> shortLink)
    bob <## "contact address: ok to connect"
    contactSLinkData <- getTermLine bob
    bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
    bob <## "alice: contact is prepared"
    bob ##> "/_connect contact @2"
    bob <## "alice: connection started"
    alice <## "bob (Bob) wants to connect to you!"
    alice <## "to accept: /ac bob"
    alice <## "to reject: /rc bob (the sender will NOT be notified)"
    alice ##> "/rc bob notify"
    alice <## "bob: contact request rejected"
    bob <## "alice: contact request rejected"
    apiFixture "connect/request-rejected" bob [] FixtureRequests {frMarkdown = [""], frUris = [], frCommands = ["/_get chats 1 pcc=on"]}

testKeepConnectionRequests :: HasCallStack => TestParams -> IO ()
testKeepConnectionRequests = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> do
    alice ##> "/ad"
    cLink <- getContactLink alice True
    bob ##> ("/c " <> cLink)
    alice <#? bob
    cath ##> ("/c " <> cLink)
    alice <#? cath

    alice ##> "/da"
    alice <## "Your chat address is deleted - accepted contacts will remain connected."
    alice <## "To create a new chat address use /ad"

    -- can accept and reject requests after address deletion
    alice ##> "/ac bob"
    alice <## "bob (Bob): accepting contact request, you can send messages to contact"
    concurrently_
      (bob <## "alice (Alice): contact is connected")
      (alice <## "bob (Bob): contact is connected")
    alice <##> bob

    alice ##> "/rc cath"
    alice <## "cath: contact request rejected"

    alice @@@ [("@bob", "hey")]

    -- bob's request to new address uses different name
    alice ##> "/ad"
    cLink' <- getContactLink alice True

    bob ##> ("/c " <> cLink')
    bob <## "connection request sent!"
    alice <## "bob_1 (Bob) wants to connect to you!"
    alice <## "to accept: /ac bob_1"
    alice <## "to reject: /rc bob_1 (the sender will NOT be notified)"

    alice ##> "/ac bob_1"
    alice <## "bob_1 (Bob): accepting contact request, you can send messages to contact"
    concurrently_
      (bob <## "alice_1 (Alice): contact is connected")
      (alice <## "bob_1 (Bob): contact is connected")

    alice #> "@bob_1 hi"
    bob <# "alice_1> hi"
    bob #> "@alice_1 hey"
    alice <# "bob_1> hey"

    cath ##> ("/c " <> cLink')
    alice <#? cath

    alice ##> "/ac cath"
    alice <## "cath (Catherine): accepting contact request, you can send messages to contact"
    concurrently_
      (cath <## "alice (Alice): contact is connected")
      (alice <## "cath (Catherine): contact is connected")
    alice <##> cath

    alice @@@ [("@cath", "hey"), ("@bob_1", "hey"), ("@bob", "hey")]

testContactLinkDeletedConnectedContactWorks :: HasCallStack => TestParams -> IO ()
testContactLinkDeletedConnectedContactWorks = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    alice ##> "/ad"
    cLink <- getContactLink alice True
    bob ##> ("/c " <> cLink)
    alice <#? bob

    alice ##> "/ac bob"
    alice <## "bob (Bob): accepting contact request, you can send messages to contact"
    concurrently_
      (bob <## "alice (Alice): contact is connected")
      (alice <## "bob (Bob): contact is connected")
    alice @@@ [("@bob", "Audio/video calls: enabled")]
    bob @@@ [("@alice", "Audio/video calls: enabled")]

    alice ##> "/da"
    alice <## "Your chat address is deleted - accepted contacts will remain connected."
    alice <## "To create a new chat address use /ad"

    alice <##> bob
    alice @@@ [("@bob", "hey")]
    bob @@@ [("@alice", "hey")]

testAutoReplyMessage :: HasCallStack => TestParams -> IO ()
testAutoReplyMessage = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    alice ##> "/ad"
    cLink <- getContactLink alice True
    alice ##> "/auto_accept on incognito=off text hello!"
    alice <## "auto_accept on"
    alice <## "auto reply:"
    alice <## "hello!"

    bob ##> ("/c " <> cLink)
    bob <## "connection request sent!"
    alice <## "bob (Bob): accepting contact request..."
    alice <## "bob (Bob): you can send messages to contact"
    alice <# "@bob hello!"
    concurrentlyN_
      [ bob
          <### [ WithTime "alice> hello!",
                 "alice (Alice): contact is connected"
               ],
        alice <## "bob (Bob): contact is connected"
      ]

testBusinessAddress :: HasCallStack => TestParams -> IO ()
testBusinessAddress = testChat3 businessProfile aliceProfile {fullName = "Alice @ Biz"} bobProfile $
  \biz alice bob -> do
    biz ##> "/ad"
    cLink <- getContactLink biz True
    biz ##> "/auto_accept on business"
    biz <## "auto_accept on, business"
    bob ##> ("/_connect plan 1 " <> cLink)
    bob <## "contact address: ok to connect"
    _sLinkData <- getTermLine bob
    bob ##> ("/c " <> cLink)
    bob <## "connection request sent!"
    bob ##> ("/_connect plan 1 " <> cLink)
    bob <## "contact address: connecting, allowed to reconnect"
    biz <## "#bob (Bob): accepting business address request..."
    bob <## "#biz: joining the group..."
    checkBusinessPlanWhileJoining bob cLink
    biz <## "#bob: bob_1 joined the group"
    biz #> "#bob hi"
    bob <# "#biz biz_1> hi"
    bob #> "#biz hello"
    biz <# "#bob bob_1> hello"
    bob ##> ("/_connect plan 1 " <> cLink)
    bob <## "business address: known business #biz"
    bob <## "use #biz <message> to send messages"
    connectUsers biz alice
    biz <##> alice
    biz ##> "/a #bob alice"
    biz <## "invitation to join the group #bob sent to alice"
    alice <## "#bob (Bob): biz invites you to join the group as member"
    alice <## "use /j bob to accept"
    alice ##> "/j bob"
    concurrentlyN_
      [ do
          alice <## "#bob: you joined the group"
          alice <### [WithTime "#bob biz> hi [>>]", WithTime "#bob bob_1> hello [>>]"]
          alice <## "#bob: member bob_1 (Bob) is connected",
        biz <## "#bob: alice joined the group",
        do
          bob <## "#biz: biz_1 added alice (Alice @ Biz) to the group (connecting...)"
          bob <## "#biz: new member alice is connected"
      ]
    alice #> "#bob hey"
    concurrently_
      (bob <# "#biz alice> hey")
      (biz <# "#bob alice> hey")
    bob #> "#biz hey there"
    concurrently_
      (alice <# "#bob bob_1> hey there")
      (biz <# "#bob bob_1> hey there")

testBusinessHighPriority :: HasCallStack => TestParams -> IO ()
testBusinessHighPriority = testChat2 businessProfile aliceProfile $
  \biz alice -> do
    biz ##> "/ad"
    cLink <- getContactLink biz True
    biz ##> "/auto_accept on business"
    biz <## "auto_accept on, business"
    alice ##> ("/c " <> cLink)
    alice <## "connection request sent!"
    biz <## "#alice (Alice): accepting business address request..."
    alice <## "#biz: joining the group..."
    biz <## "#alice: alice_1 joined the group"
    alice <## "#biz: you joined the group"
    biz ##> "/_send #1 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"hi\"}, \"priority\": 1}]"
    biz <# "#alice !! hi"
    alice <# "#biz biz_1!!> hi"
    alice ##> "/_send #1 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"hello\"}, \"priority\": 1}]"
    alice <# "#biz hello"
    biz <# "#alice alice_1> hello"

checkBusinessPlanWhileJoining :: HasCallStack => TestCC -> String -> IO ()
checkBusinessPlanWhileJoining cc link = do
  let cmd = "/_connect plan 1 " <> link
      joined = "#biz: you joined the group"
      known = "business address: known business #biz"
  cc `send` cmd
  ls <- replicateM 3 $ getTermLine cc
  if known `elem` ls
    then do
      l <- getTermLine cc
      (l : ls) `shouldMatchList` [cmd, joined, known, "use #biz <message> to send messages"]
    else ls `shouldMatchList` [cmd, joined, "business address: connecting to business #biz"]

testBusinessUpdateProfiles :: HasCallStack => TestParams -> IO ()
testBusinessUpdateProfiles = testChat4 businessProfile aliceProfile bobProfile cathProfile $
  \biz alice bob cath -> do
    biz ##> "/ad"
    cLink <- getContactLink biz True
    biz ##> "/auto_accept on business text Welcome"
    biz <## "auto_accept on, business"
    biz <## "auto reply:"
    biz <## "Welcome"
    alice ##> ("/c " <> cLink)
    alice <## "connection request sent!"
    biz <## "#alice (Alice): accepting business address request..."
    alice <## "#biz: joining the group..."
    biz <# "#alice Welcome" -- auto reply
    biz <## "#alice: alice_1 joined the group"
    alice
      <###
        [ WithTime "#biz biz_1> Welcome",
          "#biz: you joined the group"
        ]
    biz #> "#alice hi"
    alice <# "#biz biz_1> hi"
    alice #> "#biz hello"
    biz <# "#alice alice_1> hello"
    alice ##> "/p alisa"
    alice <## "user profile is changed to alisa (your 0 contacts are notified)"
    alice #> "#biz hello again" -- profile update is sent with message
    biz <## "alice_1 updated group #alice: (signed)"
    biz <## "changed to #alisa"
    biz <# "#alisa alisa_1> hello again"
    -- customer can invite members too, if business allows
    biz ##> "/mr alisa alisa_1 admin"
    biz <## "#alisa: you changed the role of alisa_1 to admin (signed)"
    alice <## "#biz: biz_1 changed your role from member to admin (signed)"
    connectUsers alice bob
    alice ##> "/a #biz bob"
    alice <## "invitation to join the group #biz sent to bob"
    bob <## "#biz (Biz Inc): alisa invites you to join the group as member"
    bob <## "use /j biz to accept"
    bob ##> "/j biz"
    concurrentlyN_
      [ do
          bob <## "#biz: you joined the group"
          bob
            <###
              [ WithTime "#biz biz_1> Welcome [>>]",
                WithTime "#biz biz_1> hi [>>]",
                WithTime "#biz alisa> hello [>>]",
                WithTime "#biz alisa> hello again [>>]"
              ]
          bob <## "#biz: member biz_1 (Biz Inc) is connected",
        alice <## "#biz: bob joined the group",
        do
          biz <## "#alisa: alisa_1 added bob (Bob) to the group (connecting...)"
          biz <## "#alisa: new member bob is connected"
      ]
    -- changing other member profiles does not change group profile
    bob ##> "/p robert"
    bob <## "user profile is changed to robert (your 1 contacts are notified)"
    alice <## "contact bob changed to robert" -- only alice receives profile update
    alice <## "use @robert <message> to send messages"
    bob #> "#biz hi there" -- profile update is sent to group with message
    alice <# "#biz robert> hi there"
    biz <# "#alisa robert> hi there"
    -- add business team member
    connectUsers biz cath
    biz ##> "/a #alisa cath"
    biz <## "invitation to join the group #alisa sent to cath"
    cath <## "#alisa: biz invites you to join the group as member"
    cath <## "use /j alisa to accept"
    cath ##> "/j alisa"
    concurrentlyN_
      [ do
          cath <## "#alisa: you joined the group"
          cath
            <###
              [ WithTime "#alisa biz> Welcome [>>]",
                WithTime "#alisa biz> hi [>>]",
                WithTime "#alisa alisa_1> hello [>>]",
                WithTime "#alisa alisa_1> hello again [>>]",
                WithTime "#alisa robert> hi there [>>]"
              ]
          cath
            <### [ "#alisa: member alisa_1 is connected",
                   "#alisa: member robert is connected"
                 ],
        biz <## "#alisa: cath joined the group",
        do
          alice <## "#biz: biz_1 added cath (Catherine) to the group (connecting...)"
          alice <## "#biz: new member cath is connected",
        do
          bob <## "#biz: biz_1 added cath (Catherine) to the group (connecting...)"
          bob <## "#biz: new member cath is connected"
      ]
    -- both customers receive business profile change
    biz ##> "/p business"
    biz <## "user profile is changed to business (your 1 contacts are notified)"
    cath <## "contact biz changed to business"
    cath <## "use @business <message> to send messages"
    biz #> "#alisa hey"
    concurrentlyN_
      [ do
          alice <## "biz_1 updated group #biz: (signed)"
          alice <## "changed to #business"
          alice <# "#business business_1> hey",
        do
          bob <## "biz_1 updated group #biz: (signed)"
          bob <## "changed to #business"
          bob <# "#business business_1> hey",
        cath <# "#alisa business> hey"
      ]
    biz ##> "/set delete #alisa on"
    biz <## "updated group preferences:"
    biz <## "Full deletion: on"
    concurrentlyN_
      [ do
          alice <## "business_1 updated group #business: (signed)"
          alice <## "updated group preferences:"
          alice <## "Full deletion: on",
        do
          bob <## "business_1 updated group #business: (signed)"
          bob <## "updated group preferences:"
          bob <## "Full deletion: on",
        do
          cath <## "business updated group #alisa: (signed)"
          cath <## "updated group preferences:"
          cath <## "Full deletion: on"
      ]
    biz #$> ("/_get chat #1 count=1", chat, [(1, "Full deletion: on")])
    alice #$> ("/_get chat #1 count=1", chat, [(0, "Full deletion: on")])
    bob #$> ("/_get chat #1 count=1", chat, [(0, "Full deletion: on")])
    cath #$> ("/_get chat #1 count=1", chat, [(0, "Full deletion: on")])

testBusinessAddressNotice :: HasCallStack => TestParams -> IO ()
testBusinessAddressNotice = testChat3 businessProfile bobProfile cathProfile $
  \biz bob cath -> do
    biz ##> "/ad"
    cLink <- getContactLink biz True
    biz ##> "/auto_accept on business"
    biz <## "auto_accept on, business"

    connectBusinessCustomer biz bob cLink "bob" "Bob"
    biz ##> "/rm #bob bob_1 notice={\"ttl\":86400}"
    biz <## "#bob: you removed bob_1 from the group (signed)"
    linkNoticesCount bob `shouldEventuallyReturn` 1
    bob <// 50000
    bob ##> ("/_connect plan 1 " <> cLink)
    bob <## "business address: known business #biz"
    bob <## "use #biz <message> to send messages"
    leaveDeleteGroup bob "biz"
    bob ##> ("/_connect plan 1 " <> cLink)
    bob <##. "contact address: blocked until "
    bob ##> ("/_connect 1 " <> cLink)
    bob <##. "connection link: blocked until "

    connectBusinessCustomer biz cath cLink "cath" "Catherine"
    biz ##> "/_delete #2 full notice={}"
    biz <## "#cath: you deleted the group (signed)"
    linkNoticesCount cath `shouldEventuallyReturn` 1
    cath <// 50000
    cath ##> ("/_connect plan 1 " <> cLink)
    cath <## "business address: known business #biz"
    cath <## "use #biz <message> to send messages"
    leaveDeleteGroup cath "biz"
    cath ##> ("/_connect plan 1 " <> cLink)
    cath <## "contact address: blocked permanently"
    cath ##> ("/c " <> cLink)
    cath <## "contact address: blocked permanently"
    cath ##> ("/_connect 1 " <> cLink)
    cath <## "connection link: blocked permanently"

connectBusinessCustomer :: HasCallStack => TestCC -> TestCC -> String -> String -> String -> IO ()
connectBusinessCustomer biz customer cLink name fullName = do
  customer ##> ("/c " <> cLink)
  customer <## "connection request sent!"
  biz <## ("#" <> name <> " (" <> fullName <> "): accepting business address request...")
  concurrentlyN_
    [ biz <## ("#" <> name <> ": " <> name <> "_1 joined the group"),
      customer
        <### [ "#biz: joining the group...",
               "#biz: you joined the group"
             ]
    ]

testPlanAddressOkKnown :: HasCallStack => TestParams -> IO ()
testPlanAddressOkKnown =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      alice ##> "/ad"
      cLink <- getContactLink alice True

      bob ##> ("/_connect plan 1 " <> cLink)
      bob <## "contact address: ok to connect"
      _sLinkData <- getTermLine bob

      bob ##> ("/c " <> cLink)
      alice <#? bob
      alice @@@ [("@bob", "Audio/video calls: enabled")]
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob): contact is connected")
      alice <##> bob

      bob ##> ("/_connect plan 1 " <> cLink)
      bob <## "contact address: known contact alice"
      bob <## "use @alice <message> to send messages"

      let cLinkSchema2 = linkAnotherSchema cLink
      bob ##> ("/_connect plan 1 " <> cLinkSchema2)
      bob <## "contact address: known contact alice"
      bob <## "use @alice <message> to send messages"

      bob ##> ("/c " <> cLink)
      bob <## "contact address: known contact alice"
      bob <## "use @alice <message> to send messages"

testPlanAddressOwn :: HasCallStack => TestParams -> IO ()
testPlanAddressOwn ps =
  withNewTestChat ps "alice" aliceProfile $ \alice -> do
    alice ##> "/ad"
    cLink <- getContactLink alice True

    alice ##> ("/_connect plan 1 " <> cLink)
    alice <## "contact address: own address"

    let cLinkSchema2 = linkAnotherSchema cLink
    alice ##> ("/_connect plan 1 " <> cLinkSchema2)
    alice <## "contact address: own address"

    alice ##> ("/c " <> cLink)
    alice
      <### [ "connection request sent!",
             "alice_1 (Alice) wants to connect to you!",
             "to accept: /ac alice_1",
             "to reject: /rc alice_1 (the sender will NOT be notified)"
           ]
    alice @@@ [("@alice_1", "Audio/video calls: enabled"), (":2", "")]
    alice ##> "/ac alice_1"
    alice <## "alice_1 (Alice): accepting contact request, you can send messages to contact"
    alice
      <### [ "alice_1 (Alice): contact is connected",
             "alice_2 (Alice): contact is connected"
           ]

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

    alice ##> ("/_connect plan 1 " <> cLink)
    alice <## "contact address: own address"

    alice ##> ("/c " <> cLink)
    alice <## "alice_2 (Alice): contact already exists"

testPlanAddressConnecting :: HasCallStack => TestParams -> IO ()
testPlanAddressConnecting ps = do
  cLink <- withNewTestChat ps "alice" aliceProfile $ \alice -> do
    alice ##> "/ad"
    getContactLink alice True
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    threadDelay 100000

    bob ##> ("/c " <> cLink)
    bob <## "connection request sent!"

    bob ##> ("/_connect plan 1 " <> cLink)
    bob <## "contact address: connecting, allowed to reconnect"

    let cLinkSchema2 = linkAnotherSchema cLink
    bob ##> ("/_connect plan 1 " <> cLinkSchema2)
    bob <## "contact address: connecting, allowed to reconnect"

    threadDelay 100000
  withTestChat ps "alice" $ \alice -> do
    alice
      <### [ "subscribed 1 connections on server localhost",
             "bob (Bob) wants to connect to you!",
             "to accept: /ac bob",
             "to reject: /rc bob (the sender will NOT be notified)"
           ]
    alice ##> "/ac bob"
    alice <## "bob (Bob): accepting contact request, you can send messages to contact"
  withTestChat ps "bob" $ \bob -> do
    threadDelay 500000
    bob <## "subscribed 1 connections on server localhost"
    bob <## "alice (Alice): contact is connected"
    threadDelay 100000
    bob @@@ [("@alice", "Audio/video calls: enabled")]
    bob ##> ("/_connect plan 1 " <> cLink)
    bob <## "contact address: known contact alice"
    bob <## "use @alice <message> to send messages"

    let cLinkSchema2 = linkAnotherSchema cLink
    bob ##> ("/_connect plan 1 " <> cLinkSchema2)
    bob <## "contact address: known contact alice"
    bob <## "use @alice <message> to send messages"

    bob ##> ("/c " <> cLink)
    bob <## "contact address: known contact alice"
    bob <## "use @alice <message> to send messages"

testPlanAddressContactDeletedReconnected :: HasCallStack => TestParams -> IO ()
testPlanAddressContactDeletedReconnected =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      alice ##> "/ad"
      cLink <- getContactLink alice True

      bob ##> ("/c " <> cLink)
      alice <#? bob
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob): contact is connected")
      alice <##> bob

      bob ##> ("/_connect plan 1 " <> cLink)
      bob <## "contact address: known contact alice"
      bob <## "use @alice <message> to send messages"

      bob ##> ("/c " <> cLink)
      bob <## "contact address: known contact alice"
      bob <## "use @alice <message> to send messages"

      alice ##> "/d bob"
      alice <## "bob: contact is deleted"
      bob <## "alice (Alice) deleted contact with you"

      bob ##> ("/_connect plan 1 " <> cLink)
      bob <## "contact address: ok to connect"
      _sLinkData <- getTermLine bob

      let cLinkSchema2 = linkAnotherSchema cLink
      bob ##> ("/_connect plan 1 " <> cLinkSchema2)
      bob <## "contact address: ok to connect"
      _sLinkData <- getTermLine bob

      bob ##> ("/c " <> cLink)
      bob <## "connection request sent!"
      alice <## "bob (Bob) wants to connect to you!"
      alice <## "to accept: /ac bob"
      alice <## "to reject: /rc bob (the sender will NOT be notified)"
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alice_1 (Alice): contact is connected")
        (alice <## "bob (Bob): contact is connected")

      alice #> "@bob hi"
      bob <# "alice_1> hi"
      bob #> "@alice_1 hey"
      alice <# "bob> hey"

      bob ##> ("/_connect plan 1 " <> cLink)
      bob <## "contact address: known contact alice_1"
      bob <## "use @alice_1 <message> to send messages"

      bob ##> ("/_connect plan 1 " <> cLinkSchema2)
      bob <## "contact address: known contact alice_1"
      bob <## "use @alice_1 <message> to send messages"

      bob ##> ("/c " <> cLink)
      bob <## "contact address: known contact alice_1"
      bob <## "use @alice_1 <message> to send messages"

testPlanAddressContactDeletedNoticeSilent :: HasCallStack => TestParams -> IO ()
testPlanAddressContactDeletedNoticeSilent =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      cLink <- connectViaAddress alice bob

      alice ##> "/_delete @2 full notice={\"ttl\":86400}"
      alice <## "bob: contact is deleted"
      linkNoticesCount bob `shouldEventuallyReturn` 1
      bob <// 50000

      bob ##> ("/_connect plan 1 " <> cLink)
      bob <## "contact address: known contact alice"
      bob <## "use @alice <message> to send messages"
      bob @@@ [("@alice", "hey")]

      bob ##> "/d alice"
      bob <## "alice: contact is deleted"
      bob ##> ("/_connect plan 1 " <> cLink)
      bob <##. "contact address: blocked until "
      bob ##> ("/_connect plan 1 " <> linkAnotherSchema cLink)
      bob <##. "contact address: blocked until "
      bob ##> ("/c " <> cLink)
      bob <##. "contact address: blocked until "
      bob ##> ("/_connect 1 " <> cLink)
      bob <##. "connection link: blocked until "
      connectUsers alice bob
      alice <##> bob

testPlanAddressContactDeletedNoticePrevVersion :: HasCallStack => TestCC -> TestCC -> IO ()
testPlanAddressContactDeletedNoticePrevVersion alice bob = do
  cLink <- connectViaAddress alice bob

  alice ##> "/_delete @2 full notify=off notice={\"ttl\":86400}"
  alice <## "bad chat command: contact does not support notice"

  bob ##> ("/_connect plan 1 " <> cLink)
  bob <## "contact address: known contact alice"
  bob <## "use @alice <message> to send messages"
  linkNoticesCount bob `shouldReturn` 0

connectViaAddress :: HasCallStack => TestCC -> TestCC -> IO String
connectViaAddress alice bob = do
  alice ##> "/ad"
  cLink <- getContactLink alice True
  connectViaLink alice bob cLink
  alice <##> bob
  pure cLink

connectViaLink :: HasCallStack => TestCC -> TestCC -> String -> IO ()
connectViaLink owner cc link = do
  cc ##> ("/c " <> link)
  owner <#? cc
  ownerName <- showName owner
  ccName <- userName cc
  ccFullName <- showName cc
  owner ##> ("/ac " <> ccName)
  owner <## (ccFullName <> ": accepting contact request, you can send messages to contact")
  concurrently_
    (cc <## (ownerName <> ": contact is connected"))
    (owner <## (ccFullName <> ": contact is connected"))

testContactNoticeFixtures :: HasCallStack => TestParams -> IO ()
testContactNoticeFixtures =
  testChat4 aliceProfile bobProfile cathProfile danProfile $
    \alice bob cath dan -> do
      alice ##> "/ad"
      (aliceLink, aliceFullLink) <- getContactLinks alice True
      bob ##> ("/_connect plan 1 " <> aliceLink)
      bob <## "contact address: ok to connect"
      aliceLinkData <- getTermLine bob
      connectViaLink alice bob aliceLink
      cath ##> "/ad"
      (cathLink, _) <- getContactLinks cath True
      connectViaLink cath bob cathLink
      connectUsers bob dan
      alice ##> "/_delete @2 full notify=off notice={\"ttl\":86400}"
      alice <## "bob: contact is deleted"
      cath ##> "/_delete @2 full notify=off notice={}"
      cath <## "bob: contact is deleted"
      dan ##> "/_delete @2 full notify=on"
      dan <## "bob: contact is deleted"
      bob <## "dan (Daniel) deleted contact with you"
      linkNoticesCount bob `shouldEventuallyReturn` 2
      apiFixture
        "bans/contact-notices"
        bob
        [(aliceFullLink, "ALICE_FULL_LINK"), (aliceLink, "ALICE_LINK"), (cathLink, "CATH_LINK")]
        FixtureRequests
          { frMarkdown = [aliceLink, cathLink],
            frUris = [],
            frCommands =
              [ "/_get chat @2 count=0",
                "/_get chat @4 count=0",
                "/_delete @2 full notify=off",
                "/_delete @3 full notify=off",
                "/_delete @4 full notify=off",
                "/_connect plan 1 " <> aliceLink,
                "/_connect plan 1 " <> cathLink,
                "/_connect 1 incognito=off " <> aliceFullLink <> " " <> aliceLink
              ]
          }
      bob ##> ("/_prepare contact 1 " <> aliceFullLink <> " " <> aliceLink <> " " <> aliceLinkData)
      bob <## "alice: contact is prepared"
      case A.parseOnly strP (B.pack aliceLink) of
        Left _ -> error "error parsing contact link"
        Right shortLink -> void $ withCCUser bob $ \user -> withCCTransaction bob $ \db -> runExceptT $ createContact db (storeCxt $ chatController bob) user aliceProfile {contactLink = Just shortLink}
      bansFixture "connect-contact-notice" bob ["/_connect contact @5 incognito=off", "/_connect contact 1 incognito=off 6"]

testContactDeletionFixtures :: HasCallStack => TestParams -> IO ()
testContactDeletionFixtures =
  testChat5 aliceProfile bobProfile cathProfile danProfile eveProfile $
    \alice bob cath dan eve -> do
      alice ##> "/ad"
      (aliceLink, _) <- getContactLinks alice True
      mapM_ (\cc -> connectViaLink alice cc aliceLink) [bob, cath, dan]
      connectUsers alice eve
      bansFixture
        "contact-deletion"
        alice
        [ "/_show_address 1",
          "/_get chat @2 count=0",
          "/_get chat @3 count=0",
          "/_get chat @4 count=0",
          "/_get chat @5 count=0",
          "/_settings @2 {\n    \"enableNtfs\": \"all\",\n    \"favorite\": true\n}",
          "/_delete @2 archive",
          "/_delete @2 entity notify=on",
          "/_delete @3 entity notify=off notice={\"ttl\":86400}",
          "/_delete @4 full notify=off notice={}",
          "/_delete @5 full notify=on",
          "/_create user {\n    \"profile\": {\n        \"displayName\": \"frank\",\n        \"fullName\": \"\",\n        \"localAlias\": \"\"\n    },\n    \"pastTimestamp\": false,\n    \"userChatRelay\": false\n}"
        ]
      dropOutputs [alice, bob, cath, dan, eve]

testBusinessFixtures :: HasCallStack => TestParams -> IO ()
testBusinessFixtures = testChat4 businessProfile bobProfile cathProfile danProfile $
  \biz bob cath dan -> do
    biz ##> "/ad"
    (bizLink, bizFullLink) <- getContactLinks biz True
    biz ##> "/auto_accept on business"
    biz <## "auto_accept on, business"
    bob ##> ("/_connect plan 1 " <> bizLink)
    bob <## "business address: ok to connect"
    bizLinkData <- getTermLine bob
    connectBusinessCustomer biz bob bizLink "bob" "Bob"
    connectBusinessCustomer biz cath bizLink "cath" "Catherine"
    connectBusinessCustomer biz dan bizLink "dan" "Daniel"
    dan ##> "/l #biz"
    dan <## "#biz: you left the group"
    dan <## "use /d #biz to delete the group"
    biz <##. "#dan: dan_1 left the group"
    bansFixture
      "business"
      biz
      [ "/_show_address 1",
        "/_members #1",
        "/_members #2",
        "/_members #3",
        "/_delete #1 full notify=off notice={\"ttl\":86400}",
        "/_delete #2 entity notify=on"
      ]
    linkNoticesCount bob `shouldEventuallyReturn` 1
    leaveDeleteGroup bob "biz"
    apiFixture "bans/plan-business-notice" bob [(bizLink, "BUSINESS_LINK")] FixtureRequests {frMarkdown = [bizLink], frUris = [], frCommands = ["/_connect plan 1 " <> bizLink]}
    bob ##> ("/_prepare contact 1 " <> bizFullLink <> " " <> bizLink <> " " <> bizLinkData)
    bob <## "#biz: group is prepared"
    bansFixture "connect-business-notice" bob ["/_get chat #2 count=0", "/_connect group #2 incognito=off"]
    dropOutputs [biz, bob, cath, dan]

testPlanAddressContactViaAddress :: HasCallStack => TestParams -> IO ()
testPlanAddressContactViaAddress =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      alice ##> "/ad"
      (_sLink, cLink) <- getContactLinks alice True

      alice ##> "/pa on" -- not necessary, without it bob would receive profile update removing contact link
      alice <## "new contact address set"

      case A.parseOnly strP (B.pack cLink) of
        Left _ -> error "error parsing contact link"
        Right cReq -> do
          let profile = aliceProfile {contactLink = Just cReq}
          void $ withCCUser bob $ \user -> withCCTransaction bob $ \db -> runExceptT $ createContact db (storeCxt $ chatController bob) user profile
          bob @@@ [("@alice", "")]

          bob ##> "/delete @alice"
          bob <## "alice: contact is deleted"

          void $ withCCUser bob $ \user -> withCCTransaction bob $ \db -> runExceptT $ createContact db (storeCxt $ chatController bob) user profile
          bob @@@ [("@alice", "")]

          bob ##> ("/_connect plan 1 " <> cLink)
          bob <## "contact address: known contact without connection alice"
          apiFixture "connect/contact-via-address" bob [(cLink, "CONTACT_LINK")] FixtureRequests {frMarkdown = [cLink], frUris = [], frCommands = ["/_connect plan 1 " <> cLink]}

          -- terminal api
          bob ##> ("/c " <> cLink)
          connecting alice bob

          bob ##> "/delete @alice notify=off"
          bob <## "alice: contact is deleted"
          alice ##> "/delete @bob"
          alice <## "bob: contact is deleted"

          void $ withCCUser bob $ \user -> withCCTransaction bob $ \db -> runExceptT $ createContact db (storeCxt $ chatController bob) user profile
          bob @@@ [("@alice", "")]

          -- GUI api
          bob ##> "/_connect contact 1 4"
          connecting alice bob
  where
    connecting alice bob = do
      bob <## "connection request sent!"
      alice <## "bob (Bob) wants to connect to you!"
      alice <## "to accept: /ac bob"
      alice <## "to reject: /rc bob (the sender will NOT be notified)"
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrentlyN_
        [ do
            bob <## "alice set new contact address, use /info alice to view"
            bob <## "alice (Alice): contact is connected",
          alice <## "bob (Bob): contact is connected"
        ]
      alice <##> bob
      bob @@@ [("@alice", "hey")]

testPlanAddressContactViaShortAddress :: HasCallStack => TestParams -> IO ()
testPlanAddressContactViaShortAddress =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      alice ##> "/ad"
      (sLink, _) <- getContactLinks alice True

      alice ##> "/pa on" -- not necessary, without it bob would receive profile update removing contact link
      alice <## "new contact address set"

      case A.parseOnly strP (B.pack sLink) of
        Left _ -> error "error parsing contact link"
        Right shortLink -> do
          let profile = aliceProfile {contactLink = Just shortLink}
          void $ withCCUser bob $ \user -> withCCTransaction bob $ \db -> runExceptT $ createContact db (storeCxt $ chatController bob) user profile
          bob @@@ [("@alice", "")]

          bob ##> "/delete @alice"
          bob <## "alice: contact is deleted"

          void $ withCCUser bob $ \user -> withCCTransaction bob $ \db -> runExceptT $ createContact db (storeCxt $ chatController bob) user profile
          bob @@@ [("@alice", "")]

          bob ##> ("/_connect plan 1 " <> sLink)
          bob <## "contact address: known contact without connection alice"

          -- terminal api
          bob ##> ("/c " <> sLink)
          connecting alice bob

          bob ##> "/delete @alice notify=off"
          bob <## "alice: contact is deleted"
          alice ##> "/delete @bob"
          alice <## "bob: contact is deleted"

          void $ withCCUser bob $ \user -> withCCTransaction bob $ \db -> runExceptT $ createContact db (storeCxt $ chatController bob) user profile
          bob @@@ [("@alice", "")]

          -- GUI api
          bob ##> "/_connect contact 1 4"
          connecting alice bob
  where
    connecting alice bob = do
      bob <## "connection request sent!"
      alice <## "bob (Bob) wants to connect to you!"
      alice <## "to accept: /ac bob"
      alice <## "to reject: /rc bob (the sender will NOT be notified)"
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob): contact is connected")
      alice <##> bob
      bob @@@ [("@alice", "hey")]

testConnectIncognitoInvitationLink :: HasCallStack => TestParams -> IO ()
testConnectIncognitoInvitationLink = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> do
    alice ##> "/connect incognito"
    inv <- getInvitation alice
    bob ##> ("/connect incognito " <> inv)
    bob <## "confirmation sent!"
    bobIncognito <- getTermLine bob
    aliceIncognito <- getTermLine alice
    concurrentlyN_
      [ do
          bob <## (aliceIncognito <> ": contact is connected, your incognito profile for this contact is " <> bobIncognito)
          bob <## ("use /i " <> aliceIncognito <> " to print out this incognito profile again"),
        do
          alice <## (bobIncognito <> ": contact is connected, your incognito profile for this contact is " <> aliceIncognito)
          alice <## ("use /i " <> bobIncognito <> " to print out this incognito profile again")
      ]
    alice ?#> ("@" <> bobIncognito <> " psst, I'm incognito")
    bob ?<# (aliceIncognito <> "> psst, I'm incognito")
    bob ?#> ("@" <> aliceIncognito <> " <whispering> me too")
    alice ?<# (bobIncognito <> "> <whispering> me too")
    -- new contact is connected non incognito
    connectUsers alice cath
    alice <##> cath
    -- bob is not notified on profile change
    alice ##> "/p alice"
    concurrentlyN_
      [ alice <## "user bio removed (your 1 contacts are notified)",
        cath <## "contact alice removed bio"
      ]
    alice ?#> ("@" <> bobIncognito <> " do you see that I've changed profile?")
    bob ?<# (aliceIncognito <> "> do you see that I've changed profile?")
    bob ?#> ("@" <> aliceIncognito <> " no")
    alice ?<# (bobIncognito <> "> no")
    alice ##> "/_set prefs @2 {}"
    alice <## ("your preferences for " <> bobIncognito <> " did not change")
    (bob </)
    alice ##> "/_set prefs @2 {\"fullDelete\": {\"allow\": \"always\"}}"
    alice <## ("you updated preferences for " <> bobIncognito <> ":")
    alice <## "Full deletion: enabled for contact (you allow: always, contact allows: no)"
    bob <## (aliceIncognito <> " updated preferences for you:")
    bob <## "Full deletion: enabled for you (you allow: no, contact allows: always)"
    bob ##> "/_set prefs @2 {}"
    bob <## ("your preferences for " <> aliceIncognito <> " did not change")
    (alice </)
    alice ##> "/_set prefs @2 {\"fullDelete\": {\"allow\": \"no\"}}"
    alice <## ("you updated preferences for " <> bobIncognito <> ":")
    alice <## "Full deletion: off (you allow: no, contact allows: no)"
    bob <## (aliceIncognito <> " updated preferences for you:")
    bob <## "Full deletion: off (you allow: no, contact allows: no)"
    -- list contacts
    alice ##> "/contacts"
    alice
      <### [ ConsoleString $ "i " <> bobIncognito,
             "cath (Catherine)"
           ]
    alice `hasContactProfiles` ["alice", T.pack aliceIncognito, T.pack bobIncognito, "cath"]
    bob ##> "/contacts"
    bob <## ("i " <> aliceIncognito)
    bob `hasContactProfiles` ["bob", T.pack aliceIncognito, T.pack bobIncognito]
    -- alice deletes contact, incognito profile is deleted
    alice ##> ("/d " <> bobIncognito)
    alice <## (bobIncognito <> ": contact is deleted")
    bob <## (aliceIncognito <> " deleted contact with you")
    alice ##> "/contacts"
    alice <## "cath (Catherine)"
    alice `hasContactProfiles` ["alice", "cath"]
    -- bob deletes contact, incognito profile is deleted
    bob ##> ("/d " <> aliceIncognito)
    bob <## (aliceIncognito <> ": contact is deleted")
    bob ##> "/contacts"
    (bob </)
    bob `hasContactProfiles` ["bob"]

testConnectIncognitoContactAddress :: HasCallStack => TestParams -> IO ()
testConnectIncognitoContactAddress = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    alice ##> "/ad"
    cLink <- getContactLink alice True
    bob ##> ("/c i " <> cLink)
    bobIncognito <- getTermLine bob
    bob <## "connection request sent incognito!"
    alice <## (bobIncognito <> " wants to connect to you!")
    alice <## ("to accept: /ac " <> bobIncognito)
    alice <## ("to reject: /rc " <> bobIncognito <> " (the sender will NOT be notified)")
    alice ##> ("/ac " <> bobIncognito)
    alice <## (bobIncognito <> ": accepting contact request, you can send messages to contact")
    _ <- getTermLine bob
    concurrentlyN_
      [ do
          bob <## ("alice (Alice): contact is connected, your incognito profile for this contact is " <> bobIncognito)
          bob <## "use /i alice to print out this incognito profile again",
        alice <## (bobIncognito <> ": contact is connected")
      ]
    -- conversation is incognito
    alice #> ("@" <> bobIncognito <> " who are you?")
    bob ?<# "alice> who are you?"
    bob ?#> "@alice I'm Batman"
    alice <# (bobIncognito <> "> I'm Batman")
    -- list contacts
    bob ##> "/contacts"
    bob <## "i alice (Alice)"
    bob `hasContactProfiles` ["alice", "bob", T.pack bobIncognito]
    threadDelay 500000
    -- delete contact, incognito profile is deleted
    bob ##> "/d alice"
    bob <## "alice: contact is deleted"
    alice <## (bobIncognito <> " deleted contact with you")
    bob ##> "/contacts"
    (bob </)
    bob `hasContactProfiles` ["bob"]

testSetConnectionIncognito :: HasCallStack => TestParams -> IO ()
testSetConnectionIncognito = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    alice ##> "/connect"
    inv <- getInvitation alice
    alice ##> "/_set incognito :1 on"
    _ <- getTermLine alice
    alice <## "connection 1 changed to incognito"
    bob ##> ("/connect " <> inv)
    bob <## "confirmation sent!"
    aliceIncognito <- getTermLine alice
    concurrentlyN_
      [ bob <## (aliceIncognito <> ": contact is connected"),
        do
          alice <## ("bob (Bob): contact is connected, your incognito profile for this contact is " <> aliceIncognito)
          alice <## ("use /i bob to print out this incognito profile again")
      ]
    alice ?#> ("@bob hi")
    bob <# (aliceIncognito <> "> hi")
    bob #> ("@" <> aliceIncognito <> " hey")
    alice ?<# ("bob> hey")
    alice `hasContactProfiles` ["alice", "bob", T.pack aliceIncognito]
    bob `hasContactProfiles` ["bob", T.pack aliceIncognito]

testResetConnectionIncognito :: HasCallStack => TestParams -> IO ()
testResetConnectionIncognito = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    alice ##> "/_connect 1 incognito=on"
    inv <- getInvitation alice
    alice ##> "/_set incognito :1 off"
    alice <## "connection 1 changed to non incognito"
    bob ##> ("/c " <> inv)
    bob <## "confirmation sent!"
    concurrently_
      (bob <## "alice (Alice): contact is connected")
      (alice <## "bob (Bob): contact is connected")
    alice <##> bob
    alice `hasContactProfiles` ["alice", "bob"]
    bob `hasContactProfiles` ["alice", "bob"]

testSetConnectionIncognitoProhibitedDuringNegotiation :: HasCallStack => TestParams -> IO ()
testSetConnectionIncognitoProhibitedDuringNegotiation ps = do
  inv <- withNewTestChat ps "alice" aliceProfile $ \alice -> do
    threadDelay 250000
    alice ##> "/connect"
    getInvitation alice
  withNewTestChat ps "bob" bobProfile $ \bob -> do
    threadDelay 250000
    bob ##> ("/c " <> inv)
    bob <## "confirmation sent!"
  withTestChat ps "alice" $ \alice -> do
    threadDelay 250000
    alice <## "subscribed 1 connections on server localhost"
    alice <## "bob (Bob): contact is connected"
    alice ##> "/_set incognito :1 on"
    alice <## "chat db error: SEPendingConnectionNotFound {connId = 1}"
    withTestChat ps "bob" $ \bob -> do
      bob
        <### [ "subscribed 1 connections on server localhost",
               "alice (Alice): contact is connected"
             ]
      alice <##> bob
      alice `hasContactProfiles` ["alice", "bob"]
      bob `hasContactProfiles` ["alice", "bob"]

testConnectionIncognitoUnchangedErrors :: HasCallStack => TestParams -> IO ()
testConnectionIncognitoUnchangedErrors = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    alice ##> "/connect"
    inv <- getInvitation alice
    alice ##> "/_set incognito :1 off"
    alice <## "incognito mode change prohibited"
    alice ##> "/_set incognito :1 on"
    _ <- getTermLine alice
    alice <## "connection 1 changed to incognito"
    alice ##> "/_set incognito :1 on"
    alice <## "incognito mode change prohibited"
    alice ##> "/_set incognito :1 off"
    alice <## "connection 1 changed to non incognito"
    alice ##> "/_set incognito :1 off"
    alice <## "incognito mode change prohibited"
    bob ##> ("/c " <> inv)
    bob <## "confirmation sent!"
    concurrently_
      (bob <## "alice (Alice): contact is connected")
      (alice <## "bob (Bob): contact is connected")
    alice <##> bob
    alice `hasContactProfiles` ["alice", "bob"]
    bob `hasContactProfiles` ["alice", "bob"]

testSetResetSetConnectionIncognito :: HasCallStack => TestParams -> IO ()
testSetResetSetConnectionIncognito = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    alice ##> "/_connect 1 incognito=off"
    inv <- getInvitation alice
    alice ##> "/_set incognito :1 on"
    _ <- getTermLine alice
    alice <## "connection 1 changed to incognito"
    alice ##> "/_set incognito :1 off"
    alice <## "connection 1 changed to non incognito"
    alice ##> "/_set incognito :1 on"
    _ <- getTermLine alice
    alice <## "connection 1 changed to incognito"
    bob ##> ("/_connect 1 incognito=off " <> inv)
    bob <## "confirmation sent!"
    aliceIncognito <- getTermLine alice
    concurrentlyN_
      [ bob <## (aliceIncognito <> ": contact is connected"),
        do
          alice <## ("bob (Bob): contact is connected, your incognito profile for this contact is " <> aliceIncognito)
          alice <## ("use /i bob to print out this incognito profile again")
      ]
    alice ?#> ("@bob hi")
    bob <# (aliceIncognito <> "> hi")
    bob #> ("@" <> aliceIncognito <> " hey")
    alice ?<# ("bob> hey")
    alice `hasContactProfiles` ["alice", "bob", T.pack aliceIncognito]
    bob `hasContactProfiles` ["bob", T.pack aliceIncognito]

testJoinGroupIncognito :: HasCallStack => TestParams -> IO ()
testJoinGroupIncognito =
  testChat4 aliceProfile bobProfile cathProfile danProfile $
    \alice bob cath dan -> do
      -- non incognito connections
      connectUsers alice bob
      connectUsers alice dan
      connectUsers bob cath
      connectUsers bob dan
      connectUsers cath dan
      -- cath connected incognito to alice
      alice ##> "/c"
      inv <- getInvitation alice
      cath ##> ("/c i " <> inv)
      cath <## "confirmation sent!"
      cathIncognito <- getTermLine cath
      concurrentlyN_
        [ do
            cath <## ("alice (Alice): contact is connected, your incognito profile for this contact is " <> cathIncognito)
            cath <## "use /i alice to print out this incognito profile again",
          alice <## (cathIncognito <> ": contact is connected")
        ]
      -- alice creates group
      alice ##> "/g secret_club"
      alice <## "group #secret_club is created"
      alice <## "to add members use /a secret_club <name> or /create link #secret_club"
      -- alice invites bob
      alice ##> "/a secret_club bob member"
      concurrentlyN_
        [ alice <## "invitation to join the group #secret_club sent to bob",
          do
            bob <## "#secret_club: alice invites you to join the group as member"
            bob <## "use /j secret_club to accept"
        ]
      bob ##> "/j secret_club"
      concurrently_
        (alice <## "#secret_club: bob joined the group")
        (bob <## "#secret_club: you joined the group")
      -- alice invites cath
      alice ##> ("/a secret_club " <> cathIncognito <> " member")
      concurrentlyN_
        [ alice <## ("invitation to join the group #secret_club sent to " <> cathIncognito),
          do
            cath <## "#secret_club: alice invites you to join the group as member"
            cath <## ("use /j secret_club to join incognito as " <> cathIncognito)
        ]
      -- cath uses the same incognito profile when joining group, cath and bob don't merge contacts
      cath ##> "/j secret_club"
      concurrentlyN_
        [ alice <## ("#secret_club: " <> cathIncognito <> " joined the group"),
          do
            cath <## ("#secret_club: you joined the group incognito as " <> cathIncognito)
            cath <## "#secret_club: member bob_1 (Bob) is connected",
          do
            bob <## ("#secret_club: alice added " <> cathIncognito <> " to the group (connecting...)")
            bob <## ("#secret_club: new member " <> cathIncognito <> " is connected")
        ]
      -- alice invites dan
      alice ##> "/a secret_club dan member"
      concurrentlyN_
        [ alice <## "invitation to join the group #secret_club sent to dan",
          do
            dan <## "#secret_club: alice invites you to join the group as member"
            dan <## "use /j secret_club to accept"
        ]
      dan ##> "/j secret_club"
      -- cath and dan don't merge contacts
      concurrentlyN_
        [ alice <## "#secret_club: dan joined the group",
          do
            dan <## "#secret_club: you joined the group"
            dan
              <### [ ConsoleString $ "#secret_club: member " <> cathIncognito <> " is connected",
                     "#secret_club: member bob_1 (Bob) is connected",
                     "contact and member are merged: bob, #secret_club bob_1",
                     "use @bob <message> to send messages"
                   ],
          do
            bob <## "#secret_club: alice added dan_1 (Daniel) to the group (connecting...)"
            bob <## "#secret_club: new member dan_1 is connected"
            bob <## "contact and member are merged: dan, #secret_club dan_1"
            bob <## "use @dan <message> to send messages",
          do
            cath <## "#secret_club: alice added dan_1 (Daniel) to the group (connecting...)"
            cath <## "#secret_club: new member dan_1 is connected"
        ]
      -- send messages - group is incognito for cath
      alice #> "#secret_club hello"
      concurrentlyN_
        [ bob <# "#secret_club alice> hello",
          cath ?<# "#secret_club alice> hello",
          dan <# "#secret_club alice> hello"
        ]
      bob #> "#secret_club hi there"
      concurrentlyN_
        [ alice <# "#secret_club bob> hi there",
          cath ?<# "#secret_club bob_1> hi there",
          dan <# "#secret_club bob> hi there"
        ]
      cath ?#> "#secret_club hey"
      concurrentlyN_
        [ alice <# ("#secret_club " <> cathIncognito <> "> hey"),
          bob <# ("#secret_club " <> cathIncognito <> "> hey"),
          dan <# ("#secret_club " <> cathIncognito <> "> hey")
        ]
      dan #> "#secret_club how is it going?"
      concurrentlyN_
        [ alice <# "#secret_club dan> how is it going?",
          bob <# "#secret_club dan> how is it going?",
          cath ?<# "#secret_club dan_1> how is it going?"
        ]
      -- non incognito direct connections are separate
      bob <##> cath
      dan <##> cath
      -- list groups
      cath ##> "/gs"
      cath <## "i #secret_club (4 members)"
      -- list group members
      alice ##> "/ms secret_club"
      alice
        <### [ "alice (Alice): owner, you, created group",
               "bob (Bob): member, invited, connected",
               ConsoleString $ cathIncognito <> ": member, invited, connected",
               "dan (Daniel): member, invited, connected"
             ]
      bob ##> "/ms secret_club"
      bob
        <### [ "alice (Alice): owner, host, connected",
               "bob (Bob): member, you, connected",
               ConsoleString $ cathIncognito <> ": member, connected",
               "dan (Daniel): member, connected"
             ]
      cath ##> "/ms secret_club"
      cath
        <### [ "alice (Alice): owner, host, connected",
               "bob_1 (Bob): member, connected",
               ConsoleString $ "i " <> cathIncognito <> ": member, you, connected",
               "dan_1 (Daniel): member, connected"
             ]
      dan ##> "/ms secret_club"
      dan
        <### [ "alice (Alice): owner, host, connected",
               "bob (Bob): member, connected",
               ConsoleString $ cathIncognito <> ": member, connected",
               "dan (Daniel): member, you, connected"
             ]
      -- remove member
      alice ##> ("/rm secret_club " <> cathIncognito)
      concurrentlyN_
        [ alice <## ("#secret_club: you removed " <> cathIncognito <> " from the group (signed)"),
          bob <## ("#secret_club: alice removed " <> cathIncognito <> " from the group (signed)"),
          dan <## ("#secret_club: alice removed " <> cathIncognito <> " from the group (signed)"),
          do
            cath <## "#secret_club: alice removed you from the group (signed)"
            cath <## "use /d #secret_club to delete the group"
        ]
      bob #> "#secret_club hi"
      concurrentlyN_
        [ alice <# "#secret_club bob> hi",
          dan <# "#secret_club bob> hi",
          (cath </)
        ]
      alice #> "#secret_club hello"
      concurrentlyN_
        [ bob <# "#secret_club alice> hello",
          dan <# "#secret_club alice> hello",
          (cath </)
        ]
      cath ##> "#secret_club hello"
      cath <## "bad chat command: not current member"

testCantInviteContactIncognito :: HasCallStack => TestParams -> IO ()
testCantInviteContactIncognito = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    -- alice connected incognito to bob
    alice ##> "/c i"
    inv <- getInvitation alice
    bob ##> ("/c " <> inv)
    bob <## "confirmation sent!"
    aliceIncognito <- getTermLine alice
    concurrentlyN_
      [ bob <## (aliceIncognito <> ": contact is connected"),
        do
          alice <## ("bob (Bob): contact is connected, your incognito profile for this contact is " <> aliceIncognito)
          alice <## "use /i bob to print out this incognito profile again"
      ]
    -- alice creates group non incognito
    alice ##> "/g club"
    alice <## "group #club is created"
    alice <## "to add members use /a club <name> or /create link #club"
    alice ##> "/a club bob"
    alice <## "you're using your main profile for this group - prohibited to invite contacts to whom you are connected incognito"
    -- bob doesn't receive invitation
    (bob </)

testCantSeeGlobalPrefsUpdateIncognito :: HasCallStack => TestParams -> IO ()
testCantSeeGlobalPrefsUpdateIncognito = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> do
    alice ##> "/c i"
    invIncognito <- getInvitation alice
    alice ##> "/c"
    inv <- getInvitation alice
    bob ##> ("/c " <> invIncognito)
    bob <## "confirmation sent!"
    aliceIncognito <- getTermLine alice
    cath ##> ("/c " <> inv)
    cath <## "confirmation sent!"
    concurrentlyN_
      [ bob <## (aliceIncognito <> ": contact is connected"),
        do
          alice <## ("bob (Bob): contact is connected, your incognito profile for this contact is " <> aliceIncognito)
          alice <## "use /i bob to print out this incognito profile again",
        do
          cath <## "alice (Alice): contact is connected"
      ]
    alice <## "cath (Catherine): contact is connected"
    alice ##> "/_profile 1 {\"displayName\": \"alice\", \"fullName\": \"\", \"preferences\": {\"fullDelete\": {\"allow\": \"always\"}, \"receipts\": {\"allow\": \"yes\", \"activated\": true}}}"
    alice <## "user bio removed (your 1 contacts are notified)"
    alice <## "updated preferences:"
    alice <## "Full deletion allowed: always"
    (alice </)
    -- bob doesn't receive profile update
    (bob </)
    cath <## "contact alice removed bio"
    cath <## "alice updated preferences for you:"
    cath <## "Full deletion: enabled for you (you allow: default (no), contact allows: always)"
    (cath </)
    bob ##> "/_set prefs @2 {\"fullDelete\": {\"allow\": \"always\"}}"
    bob <## ("you updated preferences for " <> aliceIncognito <> ":")
    bob <## "Full deletion: enabled for contact (you allow: always, contact allows: no)"
    alice <## "bob updated preferences for you:"
    alice <## "Full deletion: enabled for you (you allow: no, contact allows: always)"
    alice ##> "/_set prefs @2 {\"fullDelete\": {\"allow\": \"yes\"}}"
    alice <## "you updated preferences for bob:"
    alice <## "Full deletion: enabled (you allow: yes, contact allows: always)"
    bob <## (aliceIncognito <> " updated preferences for you:")
    bob <## "Full deletion: enabled (you allow: always, contact allows: yes)"
    (cath </)
    alice ##> "/_set prefs @3 {\"fullDelete\": {\"allow\": \"always\"}}"
    alice <## "your preferences for cath did not change"
    alice ##> "/_set prefs @3 {\"fullDelete\": {\"allow\": \"yes\"}}"
    alice <## "you updated preferences for cath:"
    alice <## "Full deletion: off (you allow: yes, contact allows: no)"
    cath <## "alice updated preferences for you:"
    cath <## "Full deletion: off (you allow: default (no), contact allows: yes)"

testDeleteContactThenGroupDeletesIncognitoProfile :: HasCallStack => TestParams -> IO ()
testDeleteContactThenGroupDeletesIncognitoProfile = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    -- bob connects incognito to alice
    alice ##> "/c"
    inv <- getInvitation alice
    bob ##> ("/c i " <> inv)
    bob <## "confirmation sent!"
    bobIncognito <- getTermLine bob
    concurrentlyN_
      [ alice <## (bobIncognito <> ": contact is connected"),
        do
          bob <## ("alice (Alice): contact is connected, your incognito profile for this contact is " <> bobIncognito)
          bob <## "use /i alice to print out this incognito profile again"
      ]
    -- bob joins group using incognito profile
    alice ##> "/g team"
    alice <## "group #team is created"
    alice <## "to add members use /a team <name> or /create link #team"
    alice ##> ("/a team " <> bobIncognito)
    concurrentlyN_
      [ alice <## ("invitation to join the group #team sent to " <> bobIncognito),
        do
          bob <## "#team: alice invites you to join the group as member"
          bob <## ("use /j team to join incognito as " <> bobIncognito)
      ]
    bob ##> "/j team"
    concurrently_
      (alice <## ("#team: " <> bobIncognito <> " joined the group"))
      (bob <## ("#team: you joined the group incognito as " <> bobIncognito))
    bob ##> "/contacts"
    bob <## "i alice (Alice)"
    bob `hasContactProfiles` ["alice", "bob", T.pack bobIncognito]
    -- delete contact
    bob ##> "/d alice"
    bob <## "alice: contact is deleted"
    alice <## (bobIncognito <> " deleted contact with you")
    bob ##> "/contacts"
    (bob </)
    bob `hasContactProfiles` ["alice", "bob", T.pack bobIncognito]
    -- delete group
    bob ##> "/l team"
    concurrentlyN_
      [ do
          bob <## "#team: you left the group"
          bob <## "use /d #team to delete the group",
        alice <## ("#team: " <> bobIncognito <> " left the group (signed)")
      ]
    bob ##> "/d #team"
    bob <## "#team: you deleted your local copy of the group"
    bob `hasContactProfiles` ["bob"]

testDeleteGroupThenContactDeletesIncognitoProfile :: HasCallStack => TestParams -> IO ()
testDeleteGroupThenContactDeletesIncognitoProfile = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    -- bob connects incognito to alice
    alice ##> "/c"
    inv <- getInvitation alice
    bob ##> ("/c i " <> inv)
    bob <## "confirmation sent!"
    bobIncognito <- getTermLine bob
    concurrentlyN_
      [ alice <## (bobIncognito <> ": contact is connected"),
        do
          bob <## ("alice (Alice): contact is connected, your incognito profile for this contact is " <> bobIncognito)
          bob <## "use /i alice to print out this incognito profile again"
      ]
    -- bob joins group using incognito profile
    alice ##> "/g team"
    alice <## "group #team is created"
    alice <## "to add members use /a team <name> or /create link #team"
    alice ##> ("/a team " <> bobIncognito)
    concurrentlyN_
      [ alice <## ("invitation to join the group #team sent to " <> bobIncognito),
        do
          bob <## "#team: alice invites you to join the group as member"
          bob <## ("use /j team to join incognito as " <> bobIncognito)
      ]
    bob ##> "/j team"
    concurrently_
      (alice <## ("#team: " <> bobIncognito <> " joined the group"))
      (bob <## ("#team: you joined the group incognito as " <> bobIncognito))
    bob ##> "/contacts"
    bob <## "i alice (Alice)"
    bob `hasContactProfiles` ["alice", "bob", T.pack bobIncognito]
    -- delete group
    bob ##> "/l team"
    concurrentlyN_
      [ do
          bob <## "#team: you left the group"
          bob <## "use /d #team to delete the group",
        alice <## ("#team: " <> bobIncognito <> " left the group (signed)")
      ]
    bob ##> "/d #team"
    bob <## "#team: you deleted your local copy of the group"
    bob `hasContactProfiles` ["alice", "bob", T.pack bobIncognito]
    -- delete contact
    bob ##> "/d alice"
    bob <## "alice: contact is deleted"
    alice <## (bobIncognito <> " deleted contact with you")
    bob ##> "/contacts"
    (bob </)
    bob `hasContactProfiles` ["bob"]

testSetAlias :: HasCallStack => TestParams -> IO ()
testSetAlias = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    connectUsers alice bob
    alice #$> ("/_set alias @2 my friend bob", id, "contact bob alias updated: my friend bob")
    alice ##> "/contacts"
    alice <## "bob (Bob) (alias: my friend bob)"
    alice #$> ("/_set alias @2", id, "contact bob alias removed")
    alice ##> "/contacts"
    alice <## "bob (Bob)"

testChangePCCUser :: HasCallStack => TestParams -> IO ()
testChangePCCUser = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    -- Create a new invite
    alice ##> "/connect"
    _ <- getInvitation alice
    -- Create new user and go back to original user
    alice ##> "/create user alisa"
    showActiveUser alice "alisa"
    alice ##> "/create user alisa2"
    showActiveUser alice "alisa2"
    alice ##> "/user alice"
    showActiveUser alice "alice (Alice)"
    -- Change connection to newly created user
    alice ##> "/_set conn user :1 2"
    alice <## "connection 1 changed from user alice to user alisa, new link:"
    alice <## ""
    _ <- getTermLine alice
    alice <## ""
    alice <## "The invitation link for old clients:"
    _ <- getTermLine alice
    alice ##> "/user alisa"
    showActiveUser alice "alisa"
    -- Change connection back to other user
    alice ##> "/_set conn user :2 3"
    alice <## "connection 2 changed from user alisa to user alisa2, new link:"
    alice <## ""
    _shortInv <- getTermLine alice
    alice <## ""
    alice <## "The invitation link for old clients:"
    inv <- getTermLine alice
    alice ##> "/user alisa2"
    showActiveUser alice "alisa2"
    -- Connect
    bob ##> ("/connect " <> inv)
    bob <## "confirmation sent!"
    concurrently_
      (alice <## "bob (Bob): contact is connected")
      (bob <## "alisa2: contact is connected")
    alice <##> bob

testChangePCCUserFromIncognito :: HasCallStack => TestParams -> IO ()
testChangePCCUserFromIncognito = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    -- Create a new invite and set as incognito
    alice ##> "/connect"
    _ <- getInvitation alice
    alice ##> "/_set incognito :1 on"
    _ <- getTermLine alice
    alice <## "connection 1 changed to incognito"
    -- Create new user and go back to original user
    alice ##> "/create user alisa"
    showActiveUser alice "alisa"
    alice ##> "/user alice"
    showActiveUser alice "alice (Alice)"
    -- Change connection to newly created user
    alice ##> "/_set conn user :1 2"
    alice <## "connection 1 changed from user alice to user alisa, new link:"
    alice <## ""
    _ <- getTermLine alice
    alice <## ""
    alice <## "The invitation link for old clients:"
    _ <- getTermLine alice
    alice `hasContactProfiles` ["alice"]
    alice ##> "/user alisa"
    showActiveUser alice "alisa"
    -- Change connection back to initial user
    alice ##> "/_set conn user :2 1"
    alice <## "connection 2 changed from user alisa to user alice, new link:"
    alice <## ""
    _shortInv <- getTermLine alice
    alice <## ""
    alice <## "The invitation link for old clients:"
    inv <- getTermLine alice
    alice ##> "/user alice"
    showActiveUser alice "alice (Alice)"
    -- Connect
    bob ##> ("/connect " <> inv)
    bob <## "confirmation sent!"
    concurrently_
      (alice <## "bob (Bob): contact is connected")
      (bob <## "alice (Alice): contact is connected")
    alice <##> bob

testChangePCCUserAndThenIncognito :: HasCallStack => TestParams -> IO ()
testChangePCCUserAndThenIncognito = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    -- Create a new invite and set as incognito
    alice ##> "/connect"
    _ <- getInvitation alice
    -- Create new user and go back to original user
    alice ##> "/create user alisa"
    showActiveUser alice "alisa"
    alice ##> "/user alice"
    showActiveUser alice "alice (Alice)"
    -- Change connection to newly created user
    alice ##> "/_set conn user :1 2"
    alice <## "connection 1 changed from user alice to user alisa, new link:"
    alice <## ""
    _shortInv <- getTermLine alice
    alice <## ""
    alice <## "The invitation link for old clients:"
    inv <- getTermLine alice
    alice ##> "/user alisa"
    showActiveUser alice "alisa"
    -- Change connection to incognito and make sure it's attached to the newly created user profile
    alice ##> "/_set incognito :2 on"
    _ <- getTermLine alice
    alice <## "connection 2 changed to incognito"
    bob ##> ("/connect " <> inv)
    bob <## "confirmation sent!"
    alisaIncognito <- getTermLine alice
    concurrentlyN_
      [ bob <## (alisaIncognito <> ": contact is connected"),
        do
          alice <## ("bob (Bob): contact is connected, your incognito profile for this contact is " <> alisaIncognito)
          alice <## ("use /i bob to print out this incognito profile again")
      ]
    alice ?#> "@bob hi"
    bob <# (alisaIncognito <> "> hi")
    bob #> ("@" <> alisaIncognito <> " hey")
    alice ?<# "bob> hey"

testChangePCCUserDiffSrv :: HasCallStack => TestParams -> IO ()
testChangePCCUserDiffSrv ps = do
  withSmpServer' serverCfg' $ do
    withNewTestChatCfgOpts ps testCfg testOpts "alice" aliceProfile $ \alice -> do
      withNewTestChatCfgOpts ps testCfg testOpts "bob" bobProfile $ \bob -> do
        -- Create a new invite
        alice ##> "/connect"
        _ <- getInvitation alice
        alice ##> "/_set incognito :1 on"
        _ <- getTermLine alice
        alice <## "connection 1 changed to incognito"
        -- Create new user with different servers
        alice ##> "/create user alisa"
        showActiveUser alice "alisa"
        alice ##> "/smp"
        alice <## "Your servers"
        alice <## "  SMP servers"
        alice <## ("    " <> smpServerStr ps)
        alice #$> ("/smp " <> altServer, id, "ok")
        alice ##> "/smp"
        alice <## "Your servers"
        alice <## "  SMP servers"
        alice <## ("    " <> altServer)
        alice ##> "/user alice"
        showActiveUser alice "alice (Alice)"
        -- Change connection to newly created user and use the newly created connection
        alice ##> "/_set conn user :1 2"
        alice <## "connection 1 changed from user alice to user alisa, new link:"
        alice <## ""
        _shortInv <- getTermLine alice
        alice <## ""
        alice <## "The invitation link for old clients:"
        inv <- getTermLine alice
        alice `hasContactProfiles` ["alice"]
        alice ##> "/user alisa"
        showActiveUser alice "alisa"
        -- Connect
        bob ##> ("/connect " <> inv)
        bob <## "confirmation sent!"
        concurrently_
          (alice <## "bob (Bob): contact is connected")
          (bob <## "alisa: contact is connected")
        alice <##> bob
  where
    altServer = "smp://" <> testServerKeyHash <> ":server_password@127.0.0.1:" <> smpTestPort2 ps
    serverCfg' =
      (smpServerCfg ps)
        { transports = [(smpTestPort2 ps, transport @TLS, False), (xftpTestPort ps, transport @TLS, False)],
          msgQueueQuota = 2
        }

testSetConnectionAlias :: HasCallStack => TestParams -> IO ()
testSetConnectionAlias = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    alice ##> "/c"
    inv <- getInvitation alice
    alice @@@ [(":1", "")]
    alice ##> "/_set alias :1 friend"
    alice <## "connection 1 alias updated: friend"
    bob ##> ("/c " <> inv)
    bob <## "confirmation sent!"
    concurrently_
      (alice <## "bob (Bob): contact is connected")
      (bob <## "alice (Alice): contact is connected")
    threadDelay 100000
    alice @@@ [("@bob", lastChatFeature)]
    alice ##> "/contacts"
    alice <## "bob (Bob) (alias: friend)"

testSetGroupAlias :: HasCallStack => TestParams -> IO ()
testSetGroupAlias = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    createGroup2 "team" alice bob
    threadDelay 1500000
    alice ##> "/_set alias #1 friends"
    alice <## "group #team alias updated: friends"
    alice ##> "/groups"
    alice <## "#team (2 members) (alias: friends)"
    alice ##> "/_set alias #1"
    alice <## "group #team alias removed"
    alice ##> "/groups"
    alice <## "#team (2 members)"

testSetContactPrefs :: HasCallStack => TestParams -> IO ()
testSetContactPrefs = testChat2 aliceProfile bobProfile $
  \alice bob -> withXFTPServer alice $ do
    alice #$> ("/_files_folder " <> tmpFile alice "alice", id, "ok")
    bob #$> ("/_files_folder " <> tmpFile bob "bob", id, "ok")
    createDirectoryIfMissing True $ tmpFile alice "alice"
    createDirectoryIfMissing True $ tmpFile bob "bob"
    copyFile "./tests/fixtures/test.txt" $ tmpFile alice "alice/test.txt"
    copyFile "./tests/fixtures/test.txt" $ tmpFile bob "bob/test.txt"
    bob ##> "/_profile 1 {\"displayName\": \"bob\", \"fullName\": \"\", \"shortDescr\": \"Bob\", \"preferences\": {\"voice\": {\"allow\": \"no\"}, \"receipts\": {\"allow\": \"yes\", \"activated\": true}}}"
    bob <## "profile image removed"
    bob <## "updated preferences:"
    bob <## "Voice messages allowed: no"
    (bob </)
    connectUsers alice bob
    alice ##> "/_set prefs @2 {}"
    alice <## "your preferences for bob did not change"
    (bob </)
    let startFeatures = [(1, "chat banner"), (0, e2eeInfoPQStr), (0, "Disappearing messages: allowed"), (0, "Full deletion: off"), (0, "Message reactions: enabled"), (0, "Voice messages: off"), (0, "Audio/video calls: enabled")]
    alice #$> ("/_get chat @2 count=100", chat, startFeatures)
    bob #$> ("/_get chat @2 count=100", chat, startFeatures)
    let sendVoice = "/_send @2 json [{\"filePath\": \"test.txt\", \"msgContent\": {\"type\": \"voice\", \"text\": \"\", \"duration\": 10}}]"
        voiceNotAllowed = "bad chat command: feature not allowed Voice messages"
    alice ##> sendVoice
    alice <## voiceNotAllowed
    bob ##> sendVoice
    bob <## voiceNotAllowed
    -- alice ##> "/_set prefs @2 {\"voice\": {\"allow\": \"always\"}}"
    alice ##> "/set voice @bob always"
    alice <## "you updated preferences for bob:"
    alice <## "Voice messages: enabled for contact (you allow: always, contact allows: no)"
    alice #$> ("/_get chat @2 count=100", chat, startFeatures <> [(1, "Voice messages: enabled for contact")])
    bob <## "alice updated preferences for you:"
    bob <## "Voice messages: enabled for you (you allow: default (no), contact allows: always)"
    bob #$> ("/_get chat @2 count=100", chat, startFeatures <> [(0, "Voice messages: enabled for you")])
    alice ##> sendVoice
    alice <## voiceNotAllowed

    -- sending voice message allowed
    bob ##> sendVoice
    bob <# "@alice voice message (00:10)"
    bob <# "/f @alice test.txt"
    bob <## "use /fc 1 to cancel sending"
    alice <# "bob> voice message (00:10)"
    alice <# "bob> sends file test.txt.m4a (11 bytes / 11 bytes)"
    alice <## "use /fr 1 [<dir>/ | <path>] to receive it"
    bob <## "completed uploading file 1 (test.txt) for alice"
    alice ##> "/fr 1"
    alice
      <### [ "saving file 1 from bob to test.txt.m4a",
             "started receiving file 1 (test.txt.m4a) from bob"
           ]
    alice <## "completed receiving file 1 (test.txt.m4a) from bob"
    (bob </)

    -- alice ##> "/_profile 1 {\"displayName\": \"alice\", \"fullName\": \"Alice\", \"preferences\": {\"voice\": {\"allow\": \"no\"}}}"
    alice ##> "/set voice no"
    alice <## "updated preferences:"
    alice <## "Voice messages allowed: no"
    (alice </)
    alice ##> "/_set prefs @2 {\"voice\": {\"allow\": \"yes\"}}"
    alice <## "you updated preferences for bob:"
    alice <## "Voice messages: off (you allow: yes, contact allows: no)"
    alice #$> ("/_get chat @2 count=100", chat, startFeatures <> [(1, "Voice messages: enabled for contact"), (0, "voice message (00:10)"), (1, "Voice messages: off")])
    bob <## "alice updated preferences for you:"
    bob <## "Voice messages: off (you allow: default (no), contact allows: yes)"
    bob #$> ("/_get chat @2 count=100", chat, startFeatures <> [(0, "Voice messages: enabled for you"), (1, "voice message (00:10)"), (0, "Voice messages: off")])
    (bob </)
    bob ##> "/_profile 1 {\"displayName\": \"bob\", \"fullName\": \"\", \"preferences\": {\"voice\": {\"allow\": \"yes\"}, \"receipts\": {\"allow\": \"yes\", \"activated\": true}}}"
    bob <## "user bio removed (your 1 contacts are notified)"
    bob <## "updated preferences:"
    bob <## "Voice messages allowed: yes"
    bob #$> ("/_get chat @2 count=100", chat, startFeatures <> [(0, "Voice messages: enabled for you"), (1, "voice message (00:10)"), (0, "Voice messages: off"), (1, "Voice messages: enabled")])
    (bob </)
    alice <## "contact bob removed bio"
    alice <## "bob updated preferences for you:"
    alice <## "Voice messages: enabled (you allow: yes, contact allows: yes)"
    alice #$> ("/_get chat @2 count=100", chat, startFeatures <> [(1, "Voice messages: enabled for contact"), (0, "voice message (00:10)"), (1, "Voice messages: off"), (0, "updated profile"), (0, "Voice messages: enabled")])
    (alice </)
    bob ##> "/_set prefs @2 {}"
    bob <## "your preferences for alice did not change"
    -- no change
    bob #$> ("/_get chat @2 count=100", chat, startFeatures <> [(0, "Voice messages: enabled for you"), (1, "voice message (00:10)"), (0, "Voice messages: off"), (1, "Voice messages: enabled")])
    (bob </)
    (alice </)
    alice ##> "/_set prefs @2 {\"voice\": {\"allow\": \"no\"}}"
    alice <## "you updated preferences for bob:"
    alice <## "Voice messages: off (you allow: no, contact allows: yes)"
    alice #$> ("/_get chat @2 count=100", chat, startFeatures <> [(1, "Voice messages: enabled for contact"), (0, "voice message (00:10)"), (1, "Voice messages: off"), (0, "updated profile"), (0, "Voice messages: enabled"), (1, "Voice messages: off")])
    bob <## "alice updated preferences for you:"
    bob <## "Voice messages: off (you allow: default (yes), contact allows: no)"
    bob #$> ("/_get chat @2 count=100", chat, startFeatures <> [(0, "Voice messages: enabled for you"), (1, "voice message (00:10)"), (0, "Voice messages: off"), (1, "Voice messages: enabled"), (0, "Voice messages: off")])

testFeatureOffers :: HasCallStack => TestParams -> IO ()
testFeatureOffers = testChat2 aliceProfile bobProfile $
  \alice bob -> do
    connectUsers alice bob
    alice ##> "/set delete @bob yes"
    alice <## "you updated preferences for bob:"
    alice <## "Full deletion: off (you allow: yes, contact allows: no)"
    alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(1, "you offered Full deletion")])
    bob <## "alice updated preferences for you:"
    bob <## "Full deletion: off (you allow: default (no), contact allows: yes)"
    bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "offered Full deletion")])
    alice ##> "/set delete @bob no"
    alice <## "you updated preferences for bob:"
    alice <## "Full deletion: off (you allow: no, contact allows: no)"
    alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(1, "you offered Full deletion"), (1, "you cancelled Full deletion")])
    bob <## "alice updated preferences for you:"
    bob <## "Full deletion: off (you allow: default (no), contact allows: no)"
    bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "offered Full deletion"), (0, "cancelled Full deletion")])

testUpdateGroupPrefs :: HasCallStack => TestParams -> IO ()
testUpdateGroupPrefs =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      createGroup2 "team" alice bob
      alice #$> ("/_get chat #1 count=100", chat, sndGroupFeatures <> [(0, "connected")])
      threadDelay 500000
      bob #$> ("/_get chat #1 count=100", chat, groupFeatures <> [(0, "connected")])
      alice ##> "/_group_profile #1 {\"displayName\": \"team\", \"fullName\": \"\", \"groupPreferences\": {\"fullDelete\": {\"enable\": \"on\"}, \"directMessages\": {\"enable\": \"on\"}, \"history\": {\"enable\": \"on\"}}}"
      alice <## "updated group preferences:"
      alice <## "Full deletion: on"
      alice #$> ("/_get chat #1 count=100", chat, sndGroupFeatures <> [(0, "connected"), (1, "Full deletion: on")])
      bob <## "alice updated group #team: (signed)"
      bob <## "updated group preferences:"
      bob <## "Full deletion: on"
      (bob ##> "/_get chat #1 count=100" >> chat <$> getTermLine bob) `shouldEventuallyReturn` (groupFeatures <> [(0, "connected"), (0, "Full deletion: on")])
      alice ##> "/_group_profile #1 {\"displayName\": \"team\", \"fullName\": \"\", \"groupPreferences\": {\"fullDelete\": {\"enable\": \"off\"}, \"voice\": {\"enable\": \"off\"}, \"directMessages\": {\"enable\": \"on\"}, \"history\": {\"enable\": \"on\"}}}"
      alice <## "updated group preferences:"
      alice <## "Full deletion: off"
      alice <## "Voice messages: off"
      alice #$> ("/_get chat #1 count=100", chat, sndGroupFeatures <> [(0, "connected"), (1, "Full deletion: on"), (1, "Full deletion: off"), (1, "Voice messages: off")])
      bob <## "alice updated group #team: (signed)"
      bob <## "updated group preferences:"
      bob <## "Full deletion: off"
      bob <## "Voice messages: off"
      (bob ##> "/_get chat #1 count=100" >> chat <$> getTermLine bob) `shouldEventuallyReturn` (groupFeatures <> [(0, "connected"), (0, "Full deletion: on"), (0, "Full deletion: off"), (0, "Voice messages: off")])
      alice ##> "/set voice #team on"
      alice <## "updated group preferences:"
      alice <## "Voice messages: on"
      alice #$> ("/_get chat #1 count=100", chat, sndGroupFeatures <> [(0, "connected"), (1, "Full deletion: on"), (1, "Full deletion: off"), (1, "Voice messages: off"), (1, "Voice messages: on")])
      bob <## "alice updated group #team: (signed)"
      bob <## "updated group preferences:"
      bob <## "Voice messages: on"
      (bob ##> "/_get chat #1 count=100" >> chat <$> getTermLine bob) `shouldEventuallyReturn` (groupFeatures <> [(0, "connected"), (0, "Full deletion: on"), (0, "Full deletion: off"), (0, "Voice messages: off"), (0, "Voice messages: on")])
      threadDelay 500000
      alice ##> "/_group_profile #1 {\"displayName\": \"team\", \"fullName\": \"\", \"groupPreferences\": {\"fullDelete\": {\"enable\": \"off\"}, \"voice\": {\"enable\": \"on\"}, \"directMessages\": {\"enable\": \"on\"}, \"history\": {\"enable\": \"on\"}}}"
      -- no update
      threadDelay 500000
      alice #$> ("/_get chat #1 count=100", chat, sndGroupFeatures <> [(0, "connected"), (1, "Full deletion: on"), (1, "Full deletion: off"), (1, "Voice messages: off"), (1, "Voice messages: on")])
      alice #> "#team hey"
      bob <# "#team alice> hey"
      threadDelay 1000000
      bob #> "#team hi"
      alice <# "#team bob> hi"
      threadDelay 500000
      alice #$> ("/_get chat #1 count=100", chat, sndGroupFeatures <> [(0, "connected"), (1, "Full deletion: on"), (1, "Full deletion: off"), (1, "Voice messages: off"), (1, "Voice messages: on"), (1, "hey"), (0, "hi")])
      bob #$> ("/_get chat #1 count=100", chat, groupFeatures <> [(0, "connected"), (0, "Full deletion: on"), (0, "Full deletion: off"), (0, "Voice messages: off"), (0, "Voice messages: on"), (0, "hey"), (1, "hi")])

testAllowFullDeletionContact :: HasCallStack => TestParams -> IO ()
testAllowFullDeletionContact =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice <##> bob
      alice ##> "/set delete @bob always"
      alice <## "you updated preferences for bob:"
      alice <## "Full deletion: enabled for contact (you allow: always, contact allows: no)"
      bob <## "alice updated preferences for you:"
      bob <## "Full deletion: enabled for you (you allow: default (no), contact allows: always)"
      alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(1, "hi"), (0, "hey"), (1, "Full deletion: enabled for contact")])
      bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "hi"), (1, "hey"), (0, "Full deletion: enabled for you")])
      bob #$> ("/_delete item @2 " <> itemId 2 <> " broadcast", id, "message deleted")
      alice <# "bob> [deleted] hey"
      alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(1, "hi"), (1, "Full deletion: enabled for contact")])
      bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "hi"), (0, "Full deletion: enabled for you")])

testAllowFullDeletionGroup :: HasCallStack => TestParams -> IO ()
testAllowFullDeletionGroup =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      createGroup2 "team" alice bob
      threadDelay 1500000
      alice #> "#team hi"
      bob <# "#team alice> hi"
      threadDelay 1000000
      bob #> "#team hey"
      bob ##> "/last_item_id #team"
      msgItemId <- getTermLine bob
      alice <# "#team bob> hey"
      alice ##> "/set delete #team on"
      alice <## "updated group preferences:"
      alice <## "Full deletion: on"
      bob <## "alice updated group #team: (signed)"
      bob <## "updated group preferences:"
      bob <## "Full deletion: on"
      alice #$> ("/_get chat #1 count=100", chat, sndGroupFeatures <> [(0, "connected"), (1, "hi"), (0, "hey"), (1, "Full deletion: on")])
      (bob ##> "/_get chat #1 count=100" >> chat <$> getTermLine bob) `shouldEventuallyReturn` (groupFeatures <> [(0, "connected"), (0, "hi"), (1, "hey"), (0, "Full deletion: on")])
      bob #$> ("/_delete item #1 " <> msgItemId <> " broadcast", id, "message deleted")
      alice <# "#team bob> [deleted] hey"
      alice #$> ("/_get chat #1 count=100", chat, sndGroupFeatures <> [(0, "connected"), (1, "hi"), (1, "Full deletion: on")])
      bob #$> ("/_get chat #1 count=100", chat, groupFeatures <> [(0, "connected"), (0, "hi"), (0, "Full deletion: on")])

testProhibitDirectMessages :: HasCallStack => TestParams -> IO ()
testProhibitDirectMessages =
  testChat4 aliceProfile bobProfile cathProfile danProfile $
    \alice bob cath dan -> do
      createGroup3 "team" alice bob cath
      threadDelay 1000000
      alice ##> "/set direct #team off"
      alice <## "updated group preferences:"
      alice <## "Direct messages: off"
      directProhibited bob
      directProhibited cath
      threadDelay 1000000
      -- still can send direct messages to direct contacts
      alice #> "@bob hello again"
      bob <# "alice> hello again"
      alice #> "@cath hello again"
      cath <# "alice> hello again"
      bob ##> "@cath hello again"
      bob <## "bad chat command: direct messages not allowed"
      (cath </)
      connectUsers cath dan
      addMember "team" cath dan GRMember
      dan ##> "/j #team"
      concurrentlyN_
        [ cath <## "#team: dan joined the group",
          do
            dan <## "#team: you joined the group"
            dan
              <### [ "#team: member alice (Alice) is connected",
                     "#team: member bob (Bob) is connected"
                   ],
          do
            alice <## "#team: cath added dan (Daniel) to the group (connecting...)"
            alice <## "#team: new member dan is connected",
          do
            bob <## "#team: cath added dan (Daniel) to the group (connecting...)"
            bob <## "#team: new member dan is connected"
        ]
      alice ##> "@dan hi"
      alice <## "bad chat command: direct messages not allowed"
      bob ##> "@dan hi"
      bob <## "bad chat command: direct messages not allowed"
      (dan </)
      dan ##> "@alice hi"
      dan <## "bad chat command: direct messages not allowed"
      dan ##> "@bob hi"
      dan <## "bad chat command: direct messages not allowed"
      dan #> "@cath hi"
      cath <# "dan> hi"
      cath #> "@dan hi"
      dan <# "cath> hi"
  where
    directProhibited :: HasCallStack => TestCC -> IO ()
    directProhibited cc = do
      cc <## "alice updated group #team: (signed)"
      cc <## "updated group preferences:"
      cc <## "Direct messages: off"

testEnableTimedMessagesContact :: HasCallStack => TestParams -> IO ()
testEnableTimedMessagesContact =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      connectUsers alice bob
      alice ##> "/_set prefs @2 {\"timedMessages\": {\"allow\": \"yes\", \"ttl\": 3}}"
      alice <## "you updated preferences for bob:"
      alice <## "Disappearing messages: enabled (you allow: yes (3 sec), contact allows: yes)"
      bob <## "alice updated preferences for you:"
      bob <## "Disappearing messages: enabled (you allow: yes (3 sec), contact allows: yes (3 sec))"
      bob ##> "/set disappear @alice yes"
      bob <## "your preferences for alice did not change"
      alice <##> bob
      threadDelay 500000
      alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(1, "Disappearing messages: enabled (3 sec)"), (1, "hi"), (0, "hey")])
      bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "Disappearing messages: enabled (3 sec)"), (0, "hi"), (1, "hey")])
      threadDelay 3000000
      alice <### ["timed message deleted: hi", "timed message deleted: hey"]
      bob <### ["timed message deleted: hi", "timed message deleted: hey"]
      alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(1, "Disappearing messages: enabled (3 sec)")])
      bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "Disappearing messages: enabled (3 sec)")])
      -- turn off, messages are not disappearing
      bob ##> "/set disappear @alice no"
      bob <## "you updated preferences for alice:"
      bob <## "Disappearing messages: off (you allow: no, contact allows: yes (3 sec))"
      alice <## "bob updated preferences for you:"
      alice <## "Disappearing messages: off (you allow: yes (3 sec), contact allows: no)"
      alice <##> bob
      threadDelay 1500000
      alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(1, "Disappearing messages: enabled (3 sec)"), (0, "Disappearing messages: off"), (1, "hi"), (0, "hey")])
      bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "Disappearing messages: enabled (3 sec)"), (1, "Disappearing messages: off"), (0, "hi"), (1, "hey")])
      -- test api
      bob ##> "/set disappear @alice yes 30s"
      bob <## "you updated preferences for alice:"
      bob <## "Disappearing messages: enabled (you allow: yes (30 sec), contact allows: yes (3 sec))"
      alice <## "bob updated preferences for you:"
      alice <## "Disappearing messages: enabled (you allow: yes (30 sec), contact allows: yes (30 sec))"
      bob ##> "/set disappear @alice week" -- "yes" is optional
      bob <## "you updated preferences for alice:"
      bob <## "Disappearing messages: enabled (you allow: yes (1 week), contact allows: yes (3 sec))"
      alice <## "bob updated preferences for you:"
      alice <## "Disappearing messages: enabled (you allow: yes (1 week), contact allows: yes (1 week))"

testEnableTimedMessagesGroup :: HasCallStack => TestParams -> IO ()
testEnableTimedMessagesGroup =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      createGroup2 "team" alice bob
      threadDelay 1000000
      alice ##> "/_group_profile #1 {\"displayName\": \"team\", \"fullName\": \"\", \"groupPreferences\": {\"timedMessages\": {\"enable\": \"on\", \"ttl\": 3}, \"directMessages\": {\"enable\": \"on\"}, \"history\": {\"enable\": \"on\"}}}"
      alice <## "updated group preferences:"
      alice <## "Disappearing messages: on (3 sec)"
      bob <## "alice updated group #team: (signed)"
      bob <## "updated group preferences:"
      bob <## "Disappearing messages: on (3 sec)"
      threadDelay 1000000
      alice #> "#team hi"
      bob <# "#team alice> hi"
      threadDelay 500000
      alice #$> ("/_get chat #1 count=100", chat, sndGroupFeatures <> [(0, "connected"), (1, "Disappearing messages: on (3 sec)"), (1, "hi")])
      bob #$> ("/_get chat #1 count=100", chat, groupFeatures <> [(0, "connected"), (0, "Disappearing messages: on (3 sec)"), (0, "hi")])
      threadDelay 3000000
      alice <## "timed message deleted: hi"
      bob <## "timed message deleted: hi"
      alice #$> ("/_get chat #1 count=100", chat, sndGroupFeatures <> [(0, "connected"), (1, "Disappearing messages: on (3 sec)")])
      bob #$> ("/_get chat #1 count=100", chat, groupFeatures <> [(0, "connected"), (0, "Disappearing messages: on (3 sec)")])
      -- turn off, messages are not disappearing
      alice ##> "/set disappear #team off"
      alice <## "updated group preferences:"
      alice <## "Disappearing messages: off"
      bob <## "alice updated group #team: (signed)"
      bob <## "updated group preferences:"
      bob <## "Disappearing messages: off"
      threadDelay 1000000
      alice #> "#team hey"
      bob <# "#team alice> hey"
      threadDelay 1500000
      alice #$> ("/_get chat #1 count=100", chat, sndGroupFeatures <> [(0, "connected"), (1, "Disappearing messages: on (3 sec)"), (1, "Disappearing messages: off"), (1, "hey")])
      bob #$> ("/_get chat #1 count=100", chat, groupFeatures <> [(0, "connected"), (0, "Disappearing messages: on (3 sec)"), (0, "Disappearing messages: off"), (0, "hey")])
      -- test api
      alice ##> "/set disappear #team on 30s"
      alice <## "updated group preferences:"
      alice <## "Disappearing messages: on (30 sec)"
      bob <## "alice updated group #team: (signed)"
      bob <## "updated group preferences:"
      bob <## "Disappearing messages: on (30 sec)"
      alice ##> "/set disappear #team week" -- "on" is optional
      alice <## "updated group preferences:"
      alice <## "Disappearing messages: on (1 week)"
      bob <## "alice updated group #team: (signed)"
      bob <## "updated group preferences:"
      bob <## "Disappearing messages: on (1 week)"

testTimedMessagesEnabledGlobally :: HasCallStack => TestParams -> IO ()
testTimedMessagesEnabledGlobally =
  testChat2 aliceProfile bobProfile $
    \alice bob -> do
      alice ##> "/set disappear yes"
      alice <## "user profile did not change"
      connectUsers alice bob
      bob ##> "/_set prefs @2 {\"timedMessages\": {\"allow\": \"yes\", \"ttl\": 3}}"
      bob <## "you updated preferences for alice:"
      bob <## "Disappearing messages: enabled (you allow: yes (3 sec), contact allows: yes)"
      alice <## "bob updated preferences for you:"
      alice <## "Disappearing messages: enabled (you allow: yes (3 sec), contact allows: yes (3 sec))"
      alice <##> bob
      threadDelay 500000
      alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "Disappearing messages: enabled (3 sec)"), (1, "hi"), (0, "hey")])
      bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(1, "Disappearing messages: enabled (3 sec)"), (0, "hi"), (1, "hey")])
      threadDelay 3000000
      alice <### ["timed message deleted: hi", "timed message deleted: hey"]
      bob <### ["timed message deleted: hi", "timed message deleted: hey"]
      alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(0, "Disappearing messages: enabled (3 sec)")])
      bob #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(1, "Disappearing messages: enabled (3 sec)")])

testUpdateMultipleUserPrefs :: HasCallStack => TestParams -> IO ()
testUpdateMultipleUserPrefs = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> do
    connectUsers alice bob
    alice #> "@bob hi bob"
    bob <# "alice> hi bob"

    connectUsers alice cath
    alice #> "@cath hi cath"
    cath <# "alice> hi cath"

    alice ##> "/_profile 1 {\"displayName\": \"alice\", \"fullName\": \"\", \"shortDescr\": \"Alice\", \"preferences\": {\"fullDelete\": {\"allow\": \"always\"}, \"reactions\": {\"allow\": \"no\"}, \"receipts\": {\"allow\": \"yes\", \"activated\": true}}}"
    alice <## "updated preferences:"
    alice <## "Full deletion allowed: always"
    alice <## "Message reactions allowed: no"

    bob <## "alice updated preferences for you:"
    bob <## "Full deletion: enabled for you (you allow: default (no), contact allows: always)"
    bob <## "Message reactions: off (you allow: default (yes), contact allows: no)"

    cath <## "alice updated preferences for you:"
    cath <## "Full deletion: enabled for you (you allow: default (no), contact allows: always)"
    cath <## "Message reactions: off (you allow: default (yes), contact allows: no)"

    alice #$> ("/_get chat @2 count=100", chat, chatFeatures <> [(1, "hi bob"), (1, "Full deletion: enabled for contact"), (1, "Message reactions: off")])
    alice #$> ("/_get chat @3 count=100", chat, chatFeatures <> [(1, "hi cath"), (1, "Full deletion: enabled for contact"), (1, "Message reactions: off")])

testGroupPrefsDirectForRole :: HasCallStack => TestParams -> IO ()
testGroupPrefsDirectForRole = testChat4 aliceProfile bobProfile cathProfile danProfile $
  \alice bob cath dan -> do
    dan ##> "/set accept member contacts on"
    dan <## "ok"

    createGroup3 "team" alice bob cath
    threadDelay 1000000
    alice ##> "/set direct #team on owner"
    alice <## "updated group preferences:"
    alice <## "Direct messages: on for owners"
    directForOwners bob
    directForOwners cath
    threadDelay 1000000
    bob ##> "@cath hello again"
    bob <## "bad chat command: direct messages not allowed"
    (cath </)

    connectUsers cath dan
    addMember "team" cath dan GRMember
    dan ##> "/j #team"
    concurrentlyN_
      [ cath <## "#team: dan joined the group",
        do
          dan <## "#team: you joined the group"
          dan
            <### [ "#team: member alice (Alice) is connected",
                   "#team: member bob (Bob) is connected"
                 ],
        do
          alice <## "#team: cath added dan (Daniel) to the group (connecting...)"
          alice <## "#team: new member dan is connected",
        do
          bob <## "#team: cath added dan (Daniel) to the group (connecting...)"
          bob <## "#team: new member dan is connected"
      ]

    -- dan cannot send direct messages to alice
    dan ##> "@alice hello alice"
    dan <## "bad chat command: direct messages not allowed"
    (alice </)

    -- alice (owner) can send direct messages to dan
    alice `send` "@dan hello dan"
    alice
      <### [ "member #team dan does not have direct connection, creating",
             "contact for member #team dan is created",
             "sent invitation to connect directly to member #team dan",
             WithTime "@dan hello dan"
           ]
    dan
      <### [ "#team alice is creating direct contact alice with you",
             WithTime "alice> hello dan"
           ]
    dan <## "alice (Alice): you can send messages to contact"
    concurrently_
      (alice <## "dan (Daniel): contact is connected")
      (dan <## "alice (Alice): contact is connected")

    -- now dan can send messages to alice
    dan #> "@alice hi alice"
    alice <# "dan> hi alice"
  where
    directForOwners :: HasCallStack => TestCC -> IO ()
    directForOwners cc = do
      cc <## "alice updated group #team: (signed)"
      cc <## "updated group preferences:"
      cc <## "Direct messages: on for owners"

testGroupPrefsFilesForRole :: HasCallStack => TestParams -> IO ()
testGroupPrefsFilesForRole = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> withXFTPServer alice $ do
    alice #$> ("/_files_folder " <> tmpFile alice "alice", id, "ok")
    bob #$> ("/_files_folder " <> tmpFile bob "bob", id, "ok")
    createDirectoryIfMissing True $ tmpFile alice "alice"
    createDirectoryIfMissing True $ tmpFile bob "bob"
    copyFile "./tests/fixtures/test.txt" $ tmpFile alice "alice/test1.txt"
    copyFile "./tests/fixtures/test.txt" $ tmpFile bob "bob/test2.txt"
    createGroup3 "team" alice bob cath
    threadDelay 1000000
    alice ##> "/set files #team on owner"
    alice <## "updated group preferences:"
    alice <## "Files and media: on for owners"
    filesForOwners bob
    filesForOwners cath
    threadDelay 1000000
    bob ##> "/f #team test2.txt"
    bob <## "bad chat command: feature not allowed Files and media"
    (alice </)
    (cath </)
    alice #> "/f #team test1.txt"
    alice <## "use /fc 1 to cancel sending"
    alice <## "completed uploading file 1 (test1.txt) for #team"
    bob <# "#team alice> sends file test1.txt (11 bytes / 11 bytes)"
    bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
    cath <# "#team alice> sends file test1.txt (11 bytes / 11 bytes)"
    cath <## "use /fr 1 [<dir>/ | <path>] to receive it"
  where
    filesForOwners :: HasCallStack => TestCC -> IO ()
    filesForOwners cc = do
      cc <## "alice updated group #team: (signed)"
      cc <## "updated group preferences:"
      cc <## "Files and media: on for owners"

testGroupPrefsFilesLinkPreview :: HasCallStack => TestParams -> IO ()
testGroupPrefsFilesLinkPreview = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> do
    createGroupFilesForOwners alice bob cath
    bob ##> ("/_send #1 json [{\"msgContent\": " <> T.unpack (encodeJSON testLinkMC) <> "}]")
    bob <# "#team https://simplex.chat"
    [alice, cath] *<# "#team bob> https://simplex.chat"
    forM_ [alice, bob, cath] $ \cc -> lastItemIsLink cc `shouldReturn` False
    alice ##> ("/_send #1 json [{\"msgContent\": " <> T.unpack (encodeJSON testLinkMC) <> "}]")
    alice <# "#team https://simplex.chat"
    [bob, cath] *<# "#team alice> https://simplex.chat"
    forM_ [alice, bob, cath] $ \cc -> lastItemIsLink cc `shouldReturn` True

testGroupPrefsFilesLinkPreviewBlocked :: HasCallStack => TestParams -> IO ()
testGroupPrefsFilesLinkPreviewBlocked = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> do
    createGroupFilesForOwners alice bob cath
    alice ##> "/block for all #team bob"
    alice <## "#team: you blocked bob (signed)"
    cath <## "#team: alice blocked bob (signed)"
    bob <// 50000
    bob ##> ("/_send #1 json [{\"msgContent\": " <> T.unpack (encodeJSON testLinkMC) <> "}]")
    bob <# "#team https://simplex.chat"
    [alice, cath] *<# "#team bob> https://simplex.chat [blocked by admin] <muted>"
    forM_ [alice, cath] $ \cc -> lastItemIsLink cc `shouldReturn` False

testGroupPrefsFilesUpdate :: HasCallStack => TestParams -> IO ()
testGroupPrefsFilesUpdate = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> do
    createGroupFilesForOwners alice bob cath
    bob #> "#team hello"
    [alice, cath] *<# "#team bob> hello"
    bobItemId <- lastItemId bob
    bob ##> ("/_update item #1 " <> bobItemId <> " json {\"msgContent\": " <> T.unpack (encodeJSON $ MCImage "hello" testPreviewImage) <> ", \"mentions\": {}}")
    bob <# "#team [edited] hello"
    bob #> "#team ok"
    [alice, cath] *<# "#team bob> ok"
    alice #> "#team hi"
    [bob, cath] *<# "#team alice> hi"
    aliceItemId <- lastItemId alice
    alice ##> ("/_update item #1 " <> aliceItemId <> " json {\"msgContent\": " <> T.unpack (encodeJSON $ MCImage "hi" testPreviewImage) <> ", \"mentions\": {}}")
    alice <# "#team [edited] hi"
    [bob, cath] *<# "#team alice> [edited] hi"

testGroupPrefsFilesCaptionUpdate :: HasCallStack => TestParams -> IO ()
testGroupPrefsFilesCaptionUpdate = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> do
    createGroup3 "team" alice bob cath
    threadDelay 1000000
    bob ##> ("/_send #1 json [{\"msgContent\": " <> T.unpack (encodeJSON $ MCImage "photo" testPreviewImage) <> "}]")
    bob <# "#team photo"
    [alice, cath] *<# "#team bob> photo"
    bobItemId <- lastItemId bob
    alice ##> "/set files #team on owner"
    alice <## "updated group preferences:"
    alice <## "Files and media: on for owners"
    forM_ [bob, cath] $ \cc -> do
      cc <## "alice updated group #team: (signed)"
      cc <## "updated group preferences:"
      cc <## "Files and media: on for owners"
    threadDelay 1000000
    bob ##> ("/_update item #1 " <> bobItemId <> " json {\"msgContent\": " <> T.unpack (encodeJSON $ MCImage "new caption" testPreviewImage) <> ", \"mentions\": {}}")
    bob <# "#team [edited] new caption"
    [alice, cath] *<# "#team bob> [edited] new caption"

testGroupPrefsFilesLinkPreviewUpdate :: HasCallStack => TestParams -> IO ()
testGroupPrefsFilesLinkPreviewUpdate = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> do
    createGroupFilesForOwners alice bob cath
    bob #> "#team hello"
    [alice, cath] *<# "#team bob> hello"
    bobItemId <- lastItemId bob
    bob ##> ("/_update item #1 " <> bobItemId <> " json {\"msgContent\": " <> T.unpack (encodeJSON testLinkMC) <> ", \"mentions\": {}}")
    bob <# "#team [edited] https://simplex.chat"
    [alice, cath] *<# "#team bob> [edited] https://simplex.chat"
    forM_ [alice, bob, cath] $ \cc -> lastItemIsLink cc `shouldReturn` False
    alice #> "#team hi"
    [bob, cath] *<# "#team alice> hi"
    aliceItemId <- lastItemId alice
    alice ##> ("/_update item #1 " <> aliceItemId <> " json {\"msgContent\": " <> T.unpack (encodeJSON testLinkMC) <> ", \"mentions\": {}}")
    alice <# "#team [edited] https://simplex.chat"
    [bob, cath] *<# "#team alice> [edited] https://simplex.chat"
    forM_ [alice, bob, cath] $ \cc -> lastItemIsLink cc `shouldReturn` True

testGroupPrefsFilesLinkPreviewUpdateNew :: HasCallStack => TestParams -> IO ()
testGroupPrefsFilesLinkPreviewUpdateNew = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> do
    createGroupFilesForOwners alice bob cath
    sendLinkUpdate bob "alice"
    alice <# "#team bob> https://simplex.chat"
    lastItemIsLink alice `shouldReturn` False
    sendLinkUpdate alice "bob"
    bob <# "#team alice> https://simplex.chat"
    lastItemIsLink bob `shouldReturn` True
  where
    sendLinkUpdate cc toName = do
      GroupMember {groupId, activeConn = Just conn} <- getTestMember cc "team" toName
      runExceptT (sendDirectMemberMessage conn (XMsgUpdate (SharedMsgId "new_msg") testLinkMC M.empty Nothing Nothing Nothing Nothing MPNormal Nothing) groupId) `runReaderT` chatController cc
        >>= either (fail . show) (\_ -> pure ())

testGroupPrefsFilesLinkPreviewSupport :: HasCallStack => TestParams -> IO ()
testGroupPrefsFilesLinkPreviewSupport = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> do
    createGroup3' "team" alice (bob, GRMember) (cath, GRMember)
    threadDelay 1000000
    alice ##> "/set files #team on owner"
    alice <## "updated group preferences:"
    alice <## "Files and media: on for owners"
    forM_ [bob, cath] $ \cc -> do
      cc <## "alice updated group #team: (signed)"
      cc <## "updated group preferences:"
      cc <## "Files and media: on for owners"
    threadDelay 1000000
    bob ##> ("/_send #1(_support) json [{\"msgContent\": " <> T.unpack (encodeJSON testLinkMC) <> "}]")
    bob <# "#team (support) https://simplex.chat"
    alice <# "#team (support: bob) bob> https://simplex.chat"
    forM_ [alice, bob] $ \cc -> lastItemIsLink cc `shouldReturn` True

createGroupFilesForOwners :: HasCallStack => TestCC -> TestCC -> TestCC -> IO ()
createGroupFilesForOwners alice bob cath = do
  createGroup3 "team" alice bob cath
  threadDelay 1000000
  alice ##> "/set files #team on owner"
  alice <## "updated group preferences:"
  alice <## "Files and media: on for owners"
  forM_ [bob, cath] $ \cc -> do
    cc <## "alice updated group #team: (signed)"
    cc <## "updated group preferences:"
    cc <## "Files and media: on for owners"
  threadDelay 1000000

testPreviewImage :: ImageData
testPreviewImage = ImageData "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII="

testLinkMC :: MsgContent
testLinkMC = MCLink "https://simplex.chat" $ LinkPreview "https://simplex.chat" "SimpleX Chat" "" testPreviewImage Nothing

lastItemIsLink :: TestCC -> IO Bool
lastItemIsLink cc = do
  [Only itemContent] <- withCCTransaction cc $ \db -> DB.query_ db "SELECT item_content FROM chat_items ORDER BY chat_item_id DESC LIMIT 1" :: IO [Only T.Text]
  pure $ "\"type\":\"link\"" `T.isInfixOf` itemContent

testGroupPrefsSimplexLinksForRole :: HasCallStack => TestParams -> IO ()
testGroupPrefsSimplexLinksForRole = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> withXFTPServer alice $ do
    createGroup3 "team" alice bob cath
    threadDelay 1000000
    alice ##> "/set links #team on owner"
    alice <## "updated group preferences:"
    alice <## "SimpleX links: on for owners"
    linksForOwners bob
    linksForOwners cath
    threadDelay 1000000
    bob ##> "/c"
    inv <- getInvitation bob
    bob ##> ("#team \"" <> inv <> "\\ntest\"")
    bob <## "bad chat command: feature not allowed SimpleX links"
    bob ##> ("/_send #1 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"" <> inv <> "\\ntest\"}}]")
    bob <## "bad chat command: feature not allowed SimpleX links"
    -- a link split with a space or a newline is still blocked
    let (lnk1, lnk2) = splitAt 12 inv
    bob ##> ("#team \"" <> lnk1 <> " " <> lnk2 <> "\"")
    bob <## "bad chat command: feature not allowed SimpleX links"
    bob ##> ("#team \"" <> lnk1 <> "\\n" <> lnk2 <> "\"")
    bob <## "bad chat command: feature not allowed SimpleX links"
    bob ##> ("/_send #1 json [{\"msgContent\": " <> T.unpack (encodeJSON $ MCLink "test" $ LinkPreview (T.pack inv) "title" "" (ImageData "") Nothing) <> "}]")
    bob <## "bad chat command: feature not allowed SimpleX links"
    (alice </)
    (cath </)
    bob `send` ("@alice \"" <> inv <> "\\ntest\"")
    bob <# ("@alice " <> inv)
    bob <## "test"
    alice <# ("bob> " <> inv)
    alice <## "test"
    bob ##> "#team <- @alice https://simplex.chat"
    bob <## "bad chat command: feature not allowed SimpleX links"
    alice #> ("#team " <> inv)
    bob <# ("#team alice> " <> inv)
    cath <# ("#team alice> " <> inv)
  where
    linksForOwners :: HasCallStack => TestCC -> IO ()
    linksForOwners cc = do
      cc <## "alice updated group #team: (signed)"
      cc <## "updated group preferences:"
      cc <## "SimpleX links: on for owners"

testGroupPrefsSimplexLinksPreview :: HasCallStack => TestParams -> IO ()
testGroupPrefsSimplexLinksPreview = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> do
    createGroupLinksForOwners alice bob cath
    bob ##> "/c"
    inv <- getInvitation bob
    GroupMember {groupId, activeConn = Just conn} <- getTestMember bob "team" "alice"
    let linkMC = MCLink "test" $ LinkPreview (T.pack inv) "title" "" (ImageData "") Nothing
    runExceptT (sendDirectMemberMessage conn (XMsgNew $ mcSimple linkMC) groupId) `runReaderT` chatController bob
      >>= either (fail . show) (\_ -> pure ())
    bob #> "#team ok"
    [alice, cath] *<# "#team bob> ok"
    alice #$> ("/_get chat #1 count=2", chat, [(0, "SimpleX links: received, prohibited"), (0, "ok")])

testGroupPrefsSimplexLinksPreviewUpdate :: HasCallStack => TestParams -> IO ()
testGroupPrefsSimplexLinksPreviewUpdate = testChat3 aliceProfile bobProfile cathProfile $
  \alice bob cath -> do
    createGroupLinksForOwners alice bob cath
    bob #> "#team hello"
    [alice, cath] *<# "#team bob> hello"
    bobItemId <- lastItemId bob
    [Only helloMsgId] <- withCCTransaction bob $ \db ->
      DB.query_ db "SELECT shared_msg_id FROM chat_items WHERE shared_msg_id IS NOT NULL ORDER BY chat_item_id DESC LIMIT 1" :: IO [Only B.ByteString]
    bob ##> "/c"
    inv <- getInvitation bob
    GroupMember {groupId, activeConn = Just conn} <- getTestMember bob "team" "alice"
    let linkMC = MCLink "test" $ LinkPreview (T.pack inv) "title" "" (ImageData "") Nothing
    runExceptT (sendDirectMemberMessage conn (XMsgUpdate (SharedMsgId helloMsgId) linkMC M.empty Nothing Nothing Nothing Nothing MPNormal Nothing) groupId) `runReaderT` chatController bob
      >>= either (fail . show) (\_ -> pure ())
    bob #> "#team ok"
    [alice, cath] *<# "#team bob> ok"
    alice #$> ("/_get chat #1 count=2", chat, [(0, "hello"), (0, "ok")])
    bob ##> ("/_update item #1 " <> bobItemId <> " json {\"msgContent\": " <> T.unpack (encodeJSON linkMC) <> ", \"mentions\": {}}")
    bob <## "bad chat command: feature not allowed SimpleX links"

createGroupLinksForOwners :: HasCallStack => TestCC -> TestCC -> TestCC -> IO ()
createGroupLinksForOwners alice bob cath = do
  createGroup3 "team" alice bob cath
  threadDelay 1000000
  alice ##> "/set links #team on owner"
  alice <## "updated group preferences:"
  alice <## "SimpleX links: on for owners"
  forM_ [bob, cath] $ \cc -> do
    cc <## "alice updated group #team: (signed)"
    cc <## "updated group preferences:"
    cc <## "SimpleX links: on for owners"
  threadDelay 1000000

testSetUITheme :: HasCallStack => TestParams -> IO ()
testSetUITheme =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    alice ##> "/g team"
    alice <## "group #team is created"
    alice <## "to add members use /a team <name> or /create link #team"
    alice #$> ("/_set theme user 1 " <> theme UCMDark, id, "ok")
    alice #$> ("/_set theme @2 " <> theme UCMDark, id, "ok")
    alice #$> ("/_set theme #1 " <> theme UCMDark, id, "ok")
    alice ##> "/u"
    userInfo alice "alice (Alice)"
    alice <## ("UI themes: " <> theme UCMDark)
    alice ##> "/create user alice2"
    userInfo alice "alice2"
    alice ##> "/u alice"
    userInfo alice "alice (Alice)"
    alice <## ("UI themes: " <> theme UCMDark)
    alice ##> "/i @bob"
    contactInfo alice
    alice <## ("UI themes: " <> theme UCMDark)
    alice ##> "/i #team"
    groupInfo alice
    alice <## ("UI themes: " <> theme UCMDark)
    alice #$> ("/_set theme user 1", id, "ok")
    alice #$> ("/_set theme @2", id, "ok")
    alice #$> ("/_set theme #1", id, "ok")
    alice ##> "/u"
    userInfo alice "alice (Alice)"
    alice ##> "/i @bob"
    contactInfo alice
    alice ##> "/i #team"
    groupInfo alice
  where
    theme cm = T.unpack $ encodeJSON UIThemeEntityOverrides {light = Nothing, dark = Just $ UIThemeEntityOverride cm Nothing defaultUIColors, chatLayout = Just CLTerminal}
    userInfo a name = do
      a <## ("user profile: " <> name)
      a <## "use /p <name> [<bio>] to change it"
    contactInfo a = do
      a <## "contact ID: 2"
      a <## "receiving messages via: localhost"
      a <## "sending messages via: localhost"
      a <## "you've shared main profile with this contact"
      a <## "connection not verified, use /code command to see security code"
      a <## "quantum resistant end-to-end encryption"
      a <## currentChatVRangeInfo
    groupInfo a = do
      a <## "group ID: 1"
      a <## "current members: 1"

testGroupChatLayout :: HasCallStack => TestParams -> IO ()
testGroupChatLayout =
  testChat3 aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    connectUsers alice cath
    createGroupWithLayout alice "terminal"
    groupChatLayout alice "team" `shouldReturn` Just CLTerminal
    addMember "team" alice cath GRAdmin
    cath ##> "/j team"
    concurrently_
      (alice <## "#team: cath joined the group")
      (cath <## "#team: you joined the group")
    groupChatLayout cath "team" `shouldReturn` Just CLTerminal
    alice ##> "/create link #team"
    (shortLink, fullLink) <- getGroupLinks alice "team" GRMember True
    alice ##> "/set layout #team classic"
    alice <## "chat layout changed to: classic"
    cath <## "alice updated group #team: (signed)"
    cath <## "chat layout changed to: classic"
    groupChatLayout alice "team" `shouldReturn` Just CLClassic
    groupChatLayout cath "team" `shouldReturn` Just CLClassic
    alice ##> "/group_profile team"
    alice <## "#team"
    alice <## "chat layout: classic"
    alice <## "group preferences:"
    mapM_ (\((_, feature), _, _) -> alice <## feature) $ groupFeatures_ 0 False
    alice <## "Message priority: on for admins"
    bob ##> ("/_connect plan 1 " <> shortLink)
    bob <## "group link: ok to connect directly"
    groupSLinkData <- getTermLine bob
    bob ##> ("/_prepare group 1 " <> fullLink <> " " <> shortLink <> " " <> groupSLinkData)
    bob <## "#team: group is prepared"
    groupChatLayout bob "team" `shouldReturn` Just CLClassic
    alice ##> "/set layout #team default"
    alice <## "chat layout removed"
    cath <## "alice updated group #team: (signed)"
    cath <## "chat layout removed"
    groupChatLayout alice "team" `shouldReturn` Nothing
    groupChatLayout cath "team" `shouldReturn` Nothing
    bob ##> "/_connect group #1"
    bob <## "#team: connection started"
    alice <## "bob (Bob): accepting request to join group #team..."
    concurrentlyN_
      [ alice <## "#team: bob joined the group",
        do
          bob <## "#team: joining the group..."
          bob <## "#team: you joined the group"
          bob <## "#team: member cath (Catherine) is connected",
        do
          cath <## "#team: alice added bob (Bob) to the group (connecting...)"
          cath <## "#team: new member bob is connected"
      ]
    groupChatLayout bob "team" `shouldReturn` Nothing

createGroupWithLayout :: HasCallStack => TestCC -> String -> IO ()
createGroupWithLayout cc layout = do
  cc ##> ("/_group 1 {\"displayName\": \"team\", \"fullName\": \"\", \"groupPreferences\": {\"directMessages\": {\"enable\": \"on\"}, \"history\": {\"enable\": \"on\"}}, \"chatLayout\": \"" <> layout <> "\"}")
  cc <## "group #team is created"
  cc <## "to add members use /a team <name> or /create link #team"

testGroupLinkChatLayout :: HasCallStack => TestParams -> IO ()
testGroupLinkChatLayout =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    createGroupWithLayout alice "terminal"
    alice ##> "/create link #team"
    gLink <- getGroupLink alice "team" GRMember True
    bob ##> ("/c " <> gLink)
    bob <## "connection request sent!"
    alice <## "bob (Bob): accepting request to join group #team..."
    concurrentlyN_
      [ alice <## "#team: bob joined the group",
        do
          bob <## "#team: joining the group..."
          bob <## "#team: you joined the group"
      ]
    groupChatLayout bob "team" `shouldReturn` Just CLTerminal

testUnknownChatLayout :: HasCallStack => TestParams -> IO ()
testUnknownChatLayout =
  testChat aliceProfile $ \alice -> do
    createGroupWithLayout alice "wide"
    groupChatLayout alice "team" `shouldReturn` Just (CLUnknown "wide")

testAddressChatLayout :: HasCallStack => TestParams -> IO ()
testAddressChatLayout =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    alice ##> "/ad"
    (shortLink, fullLink) <- getContactLinks alice True
    alice ##> "/_address_settings 1 {\"businessAddress\": false, \"autoAccept\": {\"acceptIncognito\": false}, \"chatLayout\": \"terminal\"}"
    alice <## "auto_accept on"
    alice <## "chat layout: terminal"
    bob ##> ("/_connect plan 1 " <> shortLink)
    bob <## "contact address: ok to connect"
    contactSLinkData <- getTermLine bob
    bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
    bob <## "alice: contact is prepared"
    contactChatLayout bob "alice" `shouldReturn` Just CLTerminal
    bob ##> "/_connect contact @2 text hello"
    bob
      <### [ "alice: connection started",
             WithTime "@alice hello"
           ]
    alice <# "bob> hello"
    alice <## "bob (Bob): accepting contact request..."
    alice <## "bob (Bob): you can send messages to contact"
    concurrently_
      (bob <## "alice (Alice): contact is connected")
      (alice <## "bob (Bob): contact is connected")
    contactChatLayout bob "alice" `shouldReturn` Just CLTerminal
    contactChatLayout alice "bob" `shouldReturn` Nothing
    alice ##> "/auto_accept on layout=classic"
    alice <## "auto_accept on"
    alice <## "chat layout: classic"
    alice ##> "/auto_accept off"
    alice <## "auto_accept off"
    alice <## "chat layout: classic"
    alice ##> "/auto_accept on business"
    alice <## "auto_accept on, business"
    alice <## "chat layout: classic"
    alice ##> "/auto_accept off layout=default"
    alice <## "auto_accept off"
    alice ##> "/_address_settings 1 {\"businessAddress\": false, \"chatLayout\": \"terminal\"}"
    alice <## "auto_accept off"
    alice <## "chat layout: terminal"
    alice ##> "/_address_settings 1 {\"businessAddress\": false}"
    alice <## "auto_accept off"

testBusinessAddressChatLayout :: HasCallStack => TestParams -> IO ()
testBusinessAddressChatLayout =
  testChat3 businessProfile aliceProfile bobProfile $ \biz alice bob -> do
    biz ##> "/ad"
    (shortLink, fullLink) <- getContactLinks biz True
    biz ##> "/auto_accept on business layout=terminal"
    biz <## "auto_accept on, business"
    biz <## "chat layout: terminal"
    bob ##> ("/_connect plan 1 " <> shortLink)
    bob <## "business address: ok to connect"
    contactSLinkData <- getTermLine bob
    bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
    bob <## "#biz: group is prepared"
    groupChatLayout bob "biz" `shouldReturn` Just CLTerminal
    bob ##> "/_connect group #1"
    bob <## "#biz: connection started"
    biz <## "#bob (Bob): accepting business address request..."
    bob <## "#biz: joining the group..."
    concurrently_
      (biz <## "#bob: bob_1 joined the group")
      (bob <## "#biz: you joined the group")
    groupChatLayout bob "biz" `shouldReturn` Just CLTerminal
    groupChatLayout biz "bob" `shouldReturn` Nothing
    alice ##> ("/c " <> fullLink)
    alice <## "connection request sent!"
    biz <## "#alice (Alice): accepting business address request..."
    alice <## "#biz: joining the group..."
    concurrently_
      (biz <## "#alice: alice_1 joined the group")
      (alice <## "#biz: you joined the group")
    groupChatLayout alice "biz" `shouldReturn` Just CLTerminal

testShortLinkInvitation :: HasCallStack => TestParams -> IO ()
testShortLinkInvitation =
  testChatOpts2 testOptsNoFullLinks aliceProfile bobProfile $ \alice bob -> do
    alice ##> "/c"
    inv <- getInvitation_ alice
    alice <// 100000 -- the "invitation link for old clients" line is dropped when showFullLinks is off
    bob ##> ("/c " <> inv)
    bob <## "confirmation sent!"
    concurrently_
      (alice <## "bob (Bob): contact is connected")
      (bob <## "alice (Alice): contact is connected")
    alice #> "@bob hi"
    bob <# "alice> hi"
    bob #> "@alice hey"
    alice <# "bob> hey"

testPlanShortLinkInvitation :: HasCallStack => TestParams -> IO ()
testPlanShortLinkInvitation =
  testChat3 aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    alice ##> "/c"
    (inv, _) <- getInvitations alice
    alice ##> ("/_connect plan 1 " <> inv)
    alice <## "invitation link: own link"
    alice ##> ("/_connect plan 1 " <> slSimplexScheme inv)
    alice <## "invitation link: own link"
    bob ##> ("/_connect plan 1 " <> inv)
    bob <## "invitation link: ok to connect"
    _sLinkData <- getTermLine bob
    -- nobody else can connect
    cath ##> ("/_connect plan 1 " <> inv)
    cath <##. "error: connection authorization failed"
    cath ##> ("/c " <> inv)
    cath <##. "error: connection authorization failed"
    -- bob can retry "plan"
    bob ##> ("/_connect plan 1 " <> inv)
    bob <## "invitation link: ok to connect"
    _sLinkData <- getTermLine bob
    -- with simplex: scheme too
    bob ##> ("/_connect plan 1 " <> slSimplexScheme inv)
    bob <## "invitation link: ok to connect"
    _sLinkData <- getTermLine bob
    bob ##> ("/c " <> inv)
    bob <## "confirmation sent!"
    concurrently_
      (alice <## "bob (Bob): contact is connected")
      (bob <## "alice (Alice): contact is connected")
    alice #> "@bob hi"
    bob <# "alice> hi"
    bob #> "@alice hey"
    alice <# "bob> hey"
    bob ##> ("/_connect plan 1 " <> inv)
    bob <##. "error: connection authorization failed"
    alice ##> ("/_connect plan 1 " <> inv)
    alice <##. "error: connection authorization failed" -- short_link_inv and conn_req_inv are removed after connection

slSimplexScheme :: String -> String
slSimplexScheme sl = T.unpack $ T.replace "https://localhost/" "simplex:/" (T.pack sl) <> "?h=localhost"

connViaShortLink :: Connection -> Maybe String
connViaShortLink Connection {viaShortLink} = B.unpack . strEncode <$> viaShortLink

testShareAddressViaChat :: HasCallStack => TestParams -> IO ()
testShareAddressViaChat =
  testChat3 aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    alice ##> "/ad"
    _ <- getContactLinks alice True
    connectUsers alice bob
    connectUsers bob cath
    -- alice shares her signed address card to bob
    alice ##> "/share address @bob"
    alice <# "@bob contact address of @alice (signed):"
    _ <- getTermLine alice -- link
    _ <- getTermLine alice -- owner signature (testView)
    bob <# "alice> contact address of @alice (signed):"
    bLink <- getTermLine bob
    bSig <- getTermLine bob
    -- bob verifies alice's owner signature
    bob ##> ("/_connect plan 1 " <> bLink <> " sig=" <> bSig)
    bob <## "contact address: ok to connect"
    bob <## "owner signature: verified"
    _ <- getTermLine bob -- link data
    -- bob replays alice's signed card to cath: the binding was alice->bob, so cath strips the signature
    let sig = maybe (error "bad sig") id (decodeJSON (T.pack bSig) :: Maybe LinkOwnerSig)
        cLink = either error id $ strDecode (B.pack bLink)
        mc = MCChat (T.pack bLink) (MCLContact cLink (profileFromName "alice") False) (Just sig)
        cm = "{\"msgContent\":" <> T.unpack (encodeJSON mc) <> "}"
    bob ##> ("/_send @3 json [" <> cm <> "]")
    bob <# "@cath contact address of @alice (signed):"
    _ <- getTermLine bob -- link
    _ <- getTermLine bob -- owner signature (bob's sent view)
    cath <# "bob> contact address of @alice:"
    void $ getTermLine cath -- link (signature stripped)

testShortLinkContactAddress :: HasCallStack => TestParams -> IO ()
testShortLinkContactAddress =
  testChat4 aliceProfile bobProfile cathProfile danProfile $ \alice bob cath dan -> do
    alice ##> "/ad"
    (shortLink, fullLink) <- getContactLinks alice True
    alice ##> ("/_connect plan 1 " <> shortLink)
    alice <## "contact address: own address"
    alice ##> ("/_connect plan 1 " <> slSimplexScheme shortLink)
    alice <## "contact address: own address"
    alice ##> ("/_connect plan 1 " <> fullLink)
    alice <## "contact address: own address"
    (alice, bob) `connectVia` shortLink
    contactViaShortLink bob `shouldReturn` Just shortLink
    bob ##> ("/_connect plan 1 " <> slSimplexScheme shortLink)
    bob <## "contact address: known contact alice"
    bob <## "use @alice <message> to send messages"
    (alice, cath) `connectVia` slSimplexScheme shortLink
    contactViaShortLink cath `shouldReturn` Just shortLink
    cath ##> ("/_connect plan 1 " <> shortLink)
    cath <## "contact address: known contact alice"
    cath <## "use @alice <message> to send messages"
    (alice, dan) `connectVia` fullLink
    contactViaShortLink dan `shouldReturn` Nothing
  where
    contactViaShortLink cc = connViaShortLink <$> getCtConn cc 2
    (alice, cc) `connectVia` cLink = do
      name <- userName cc
      sName <- showName cc
      cc ##> ("/_connect plan 1 " <> cLink)
      cc <## "contact address: ok to connect"
      _sLinkData <- getTermLine cc
      cc ##> ("/c " <> cLink)
      alice <#? cc
      alice ##> ("/ac " <> name)
      alice <## (sName <> ": accepting contact request, you can send messages to contact")
      concurrently_
        (cc <## "alice (Alice): contact is connected")
        (alice <## (sName <> ": contact is connected"))
      cc ##> ("/_connect plan 1 " <> cLink)
      cc <## "contact address: known contact alice"
      cc <## "use @alice <message> to send messages"

testShortLinkJoinGroup :: HasCallStack => TestParams -> IO ()
testShortLinkJoinGroup =
  testChat4 aliceProfile bobProfile cathProfile danProfile $ \alice bob cath dan -> do
    threadDelay 100000
    alice ##> "/ad" -- create the address to test that it can co-exist with group link
    _ <- getContactLinks alice True
    alice ##> "/g team"
    alice <## "group #team is created"
    alice <## "to add members use /a team <name> or /create link #team"
    alice ##> "/create link #team"
    (shortLink, fullLink) <- getGroupLinks alice "team" GRMember True
    alice ##> ("/_connect plan 1 " <> shortLink)
    alice <## "group link: own link for group #team"
    alice ##> ("/_connect plan 1 " <> slSimplexScheme shortLink)
    alice <## "group link: own link for group #team"
    alice ##> ("/_connect plan 1 " <> fullLink)
    alice <## "group link: own link for group #team"
    joinGroup alice bob shortLink
    hostViaShortLink bob `shouldReturn` Just shortLink
    bob ##> ("/_connect plan 1 " <> shortLink)
    bob <## "group link: known group #team"
    bob <## "use #team <message> to send messages"
    bob ##> ("/_connect plan 1 " <> slSimplexScheme shortLink)
    bob <## "group link: known group #team"
    bob <## "use #team <message> to send messages"
    joinGroup alice cath $ slSimplexScheme shortLink
    concurrentlyN_
      [ do
          bob <## "#team: alice added cath (Catherine) to the group (connecting...)"
          bob <## "#team: new member cath is connected",
        cath <## "#team: member bob (Bob) is connected"
      ]
    hostViaShortLink cath `shouldReturn` Just shortLink
    cath ##> ("/_connect plan 1 " <> slSimplexScheme shortLink)
    cath <## "group link: known group #team"
    cath <## "use #team <message> to send messages"
    cath ##> ("/_connect plan 1 " <> shortLink)
    cath <## "group link: known group #team"
    cath <## "use #team <message> to send messages"
    joinGroup alice dan fullLink
    concurrentlyN_
      [ do
          bob <## "#team: alice added dan (Daniel) to the group (connecting...)"
          bob <## "#team: new member dan is connected",
        do
          cath <## "#team: alice added dan (Daniel) to the group (connecting...)"
          cath <## "#team: new member dan is connected",
        dan
          <### [ "#team: member bob (Bob) is connected",
                 "#team: member cath (Catherine) is connected"
               ]
      ]
    dan ##> ("/_connect plan 1 " <> fullLink)
    dan <## "group link: known group #team"
    dan <## "use #team <message> to send messages"
    hostViaShortLink dan `shouldReturn` Nothing
  where
    hostViaShortLink cc = do
      GroupMember {activeConn = Just conn} <- getTestMember cc "team" "alice"
      pure $ connViaShortLink conn
    joinGroup alice cc link = do
      name <- userName cc
      sName <- showName cc
      cc ##> ("/_connect plan 1 " <> link)
      cc <## "group link: ok to connect directly"
      _sLinkData <- getTermLine cc
      cc ##> ("/c " <> link)
      cc <## "connection request sent!"
      alice <## (sName <> ": accepting request to join group #team...")
      concurrentlyN_
        [ alice <## ("#team: " <> name <> " joined the group"),
          do
            cc <## "#team: joining the group..."
            cc <## "#team: you joined the group"
        ]

testGroupLinkAsType :: HasCallStack => T.Text -> String -> TestParams -> IO ()
testGroupLinkAsType linkType fixture =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    link <- setLinkType "/g#" linkType <$> createGroupWithLink alice
    bob ##> ("/_connect plan 1 " <> link)
    invalidLink bob
    apiFixture fixture bob [(link, "GROUP_LINK")] FixtureRequests {frMarkdown = [link], frUris = [], frCommands = ["/_connect plan 1 " <> link]}
    bob ##> ("/c " <> link)
    invalidLink bob

testGroupLinkAsRelay :: HasCallStack => TestParams -> IO ()
testGroupLinkAsRelay =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    link <- setLinkType "/g#" "/r#" <$> createGroupWithLink alice
    bob ##> ("/relay test " <> link)
    bob <## "relay test failed at RTSGetLink, error: ChatError {errorType = CEInvalidConnReq}"

testRelayAddressLinkTypes :: HasCallStack => TestParams -> IO ()
testRelayAddressLinkTypes ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps relayTestOpts "bob" bobProfile $ \bob ->
      withNewTestChat ps "cath" cathProfile $ \cath -> do
        bob ##> "/ad"
        (relayAddress, _) <- getContactLinks bob True
        cath ##> "/ad"
        (address, _) <- getContactLinks cath True
        alice ##> ("/relay test " <> setLinkType "/r#" "/a#" relayAddress)
        alice <## "relay test passed, profile: bob (Bob)"
        alice ##> ("/relay test " <> setLinkType "/a#" "/r#" address)
        alice <##. "relay test failed at RTSDecodeLink, error: "

testAddressAsGroupLink :: HasCallStack => TestParams -> IO ()
testAddressAsGroupLink =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    alice ##> "/ad"
    (address, _) <- getContactLinks alice True
    forM_ ["/g#", "/c#"] $ \linkType -> do
      let link = setLinkType "/a#" linkType address
      bob ##> ("/_connect plan 1 " <> link)
      invalidLink bob
      bob ##> ("/c " <> link)
      invalidLink bob

testGroupLinkInContactProfile :: HasCallStack => TestParams -> IO ()
testGroupLinkInContactProfile =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    link <- createGroupWithLink alice
    void $ withCCUser bob $ \user -> withCCTransaction bob $ \db ->
      runExceptT $ createContact db (storeCxt $ chatController bob) user aliceProfile {contactLink = either error Just $ strDecode $ B.pack link}
    bob ##> "/_connect contact 1 2"
    invalidLink bob

testContactDataInGroupLink :: HasCallStack => TestParams -> IO ()
testContactDataInGroupLink =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    link <- createGroupWithLink alice
    setTestGroupLinkData alice $ encodeShortLinkData $ ContactShortLinkData aliceProfile Nothing False Nothing Nothing
    bob ##> ("/_connect plan 1 " <> link)
    invalidLink bob

testChannelDataInInvitation :: HasCallStack => TestParams -> IO ()
testChannelDataInInvitation =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    alice ##> "/_connect 1"
    (link, _) <- getInvitations alice
    setTestInvLinkData alice $ GroupShortLinkData testGroupProfile {publicGroup = Just channel} Nothing
    bob ##> ("/_connect plan 1 " <> link)
    invalidLink bob
  where
    channel = PublicGroupProfile GTChannel channelLink (B64UrlByteString "channel") Nothing
    channelLink = either error id $ strDecode "https://localhost/c#Pz9qz7ZVljMofoRxiDDpL_w2DZSazK8IgafxqnWKv6Y"

testLinksWithTheirData :: HasCallStack => TestParams -> IO ()
testLinksWithTheirData =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    alice ##> "/_connect 1"
    (invitation, _) <- getInvitations alice
    setTestInvLinkData alice $ GroupShortLinkData testGroupProfile Nothing
    bob ##> ("/_connect plan 1 " <> invitation)
    bob <## "invitation link: ok to connect"
    _ <- getTermLine bob
    alice ##> "/ad"
    (address, _) <- getContactLinks alice True
    bob ##> ("/_connect plan 1 " <> address)
    bob <## "contact address: ok to connect"
    _ <- getTermLine bob
    link <- createGroupWithLink alice
    bob ##> ("/_connect plan 1 " <> link)
    bob <## "group link: ok to connect directly"
    _ <- getTermLine bob
    setTestGroupLinkData alice $ UserLinkData ""
    bob ##> ("/_connect plan 1 " <> link)
    bob <## "group link: ok to connect directly"
    void $ getTermLine bob

testLinksWithoutData :: HasCallStack => TestParams -> IO ()
testLinksWithoutData =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    alice ##> "/_connect 1"
    (invitation, _) <- getInvitations alice
    setTestInvLinkData alice J.Null
    bob ##> ("/_connect plan 1 " <> invitation)
    bob <## "invitation link: ok to connect"
    _ <- getTermLine bob
    link <- createGroupWithLink alice
    setTestGroupLinkData alice $ UserLinkData ""
    bob ##> ("/_connect plan 1 " <> setLinkType "/g#" "/c#" link)
    invalidLink bob

createGroupWithLink :: HasCallStack => TestCC -> IO String
createGroupWithLink cc = do
  cc ##> "/g team"
  cc <## "group #team is created"
  cc <## "to add members use /a team <name> or /create link #team"
  cc ##> "/create link #team"
  fst <$> getGroupLinks cc "team" GRMember True

setLinkType :: T.Text -> T.Text -> String -> String
setLinkType from to = T.unpack . T.replace from to . T.pack

invalidLink :: HasCallStack => TestCC -> IO ()
invalidLink cc = do
  cc <## ""
  cc <## "Connection link is invalid, possibly it was created in a previous version."
  cc <## "Please ask your contact to check /version and update if needed."
  cc <##. "To update run: "

testShortLinkInvitationPrepareContact :: HasCallStack => TestParams -> IO ()
testShortLinkInvitationPrepareContact = testChat2 aliceProfile bobProfile test
  where
    test alice bob = do
      alice ##> "/_connect 1"
      (shortLink, fullLink) <- getInvitations alice
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "invitation link: ok to connect"
      contactSLinkData <- getTermLine bob
      bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
      bob <## "alice: contact is prepared"
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "invitation link: known prepared contact alice"
      bob ##> "/_connect contact @2 text hello"
      bob
        <### [ "alice: connection started",
               WithTime "@alice hello"
             ]
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        ( alice
            <### [ WithTime "bob> hello",
                   "bob (Bob): contact is connected"
                 ]
        )
      alice <##> bob
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "invitation link: known contact alice"
      bob <## "use @alice <message> to send messages"
      alice ##> "/d bob"
      alice <## "bob: contact is deleted"
      bob <## "alice (Alice) deleted contact with you"
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "invitation link: known deleted contact alice"

testShortLinkInvitationImage :: HasCallStack => TestParams -> IO ()
testShortLinkInvitationImage = testChat2 aliceProfile bobProfile test
  where
    test alice bob = do
      bob ##> "/_connect 1"
      (shortLink, fullLink) <- getInvitations bob
      alice ##> ("/_connect plan 1 " <> shortLink)
      alice <## "invitation link: ok to connect"
      contactSLinkData <- getTermLine alice
      alice ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
      alice <## "bob: contact is prepared"
      alice ##> "/_connect contact @2 text hello"
      alice
        <### [ "bob: connection started",
                WithTime "@bob hello"
              ]
      concurrently_
        (alice <## "bob (Bob): contact is connected")
        ( bob
            <### [ WithTime "alice> hello",
                   "alice (Alice): contact is connected"
                 ]
        )
      bob <##> alice

testShortLinkInvitationConnectRetry :: HasCallStack => TestParams -> IO ()
testShortLinkInvitationConnectRetry ps = testChatCfgOpts2 cfg' opts' aliceProfile bobProfile test ps
  where
    cfg' = testCfg {agentConfig = testAgentCfg {persistErrorInterval = 0}}
    test alice bob = do
      shortLink <- withSmpServer' serverCfg' $ do
        alice ##> "/_connect 1"
        (shortLink, fullLink) <- getInvitations alice
        bob ##> ("/_connect plan 1 " <> shortLink)
        bob <## "invitation link: ok to connect"
        contactSLinkData <- getTermLine bob
        bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
        bob <## "alice: contact is prepared"
        pure shortLink
      alice <## "disconnected 1 connections on server localhost"
      bob ##> "/_connect contact @2 text hello"
      bob <##. "smp agent error: BROKER"
      withSmpServer' serverCfg' $ do
        alice <## "subscribed 1 connections on server localhost"
        threadDelay 250000
        bob ##> ("/_connect plan 1 " <> shortLink)
        bob <## "invitation link: known prepared contact alice"
        bob ##> "/_connect contact @2 text hello"
        bob
          <### [ "alice: connection started",
                WithTime "@alice hello"
              ]
        concurrently_
          (bob <## "alice (Alice): contact is connected")
          ( alice
              <### [ WithTime "bob> hello",
                     "bob (Bob): contact is connected"
                   ]
          )
        alice <##> bob
      alice <## "disconnected 1 connections on server localhost"
      bob <## "disconnected 1 connections on server localhost"
    tmp = tmpPath ps
    serverCfg' =
      (smpServerCfg ps)
        { transports = [(smpTestPort2 ps, transport @TLS, False)],
          serverStoreCfg = persistentServerStoreCfg tmp
        }
    opts' =
      testOpts
        { coreOptions =
            testCoreOpts
              { smpServers = ["smp://LcJUMfVhwD8yxjAiSaDzzGF3-kLG4Uh0Fl_ZIjrRwjI=:server_password@localhost:7003"]
              }
        }

testShortLinkAddressPrepareContact :: HasCallStack => TestParams -> IO ()
testShortLinkAddressPrepareContact = testChat2 aliceProfile bobProfile test
  where
    test alice bob = do
      alice ##> "/ad"
      (shortLink, fullLink) <- getContactLinks alice True
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "contact address: ok to connect"
      contactSLinkData <- getTermLine bob
      bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
      bob <## "alice: contact is prepared"
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "contact address: known prepared contact alice"
      bob ##> "/_connect contact @2 text hello"
      bob
        <### [ "alice: connection started",
               WithTime "@alice hello"
             ]
      alice
        <### [ "bob (Bob) wants to connect to you!",
               WithTime "bob> hello"
             ]
      alice <## "to accept: /ac bob"
      alice <## "to reject: /rc bob (the sender will NOT be notified)"
      alice ##> "/ac i bob"
      alice <## "bad chat command: incognito not allowed for address with short link data"
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob): contact is connected")
      alice <##> bob
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "contact address: known contact alice"
      bob <## "use @alice <message> to send messages"
      alice ##> "/d bob"
      alice <## "bob: contact is deleted"
      bob <## "alice (Alice) deleted contact with you"
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "contact address: ok to connect"
      void $ getTermLine bob

testShortLinkAddressDeleteContact :: HasCallStack => TestParams -> IO ()
testShortLinkAddressDeleteContact = testChat2 aliceProfile bobProfile test
  where
    test alice bob = do
      alice ##> "/ad"
      (shortLink, fullLink) <- getContactLinks alice True
      alice ##> "/pa on"
      alice <## "new contact address set"
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "contact address: ok to connect"
      contactSLinkData <- getTermLine bob
      bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
      bob <## "alice: contact is prepared"
      bob ##> "/_connect contact @2 text hello"
      bob
        <### [ "alice: connection started",
               WithTime "@alice hello"
             ]
      alice
        <### [ "bob (Bob) wants to connect to you!",
               WithTime "bob> hello"
             ]
      alice <## "to accept: /ac bob"
      alice <## "to reject: /rc bob (the sender will NOT be notified)"
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob): contact is connected")
      alice <##> bob
      threadDelay 250000
      bob ##> "/d alice entity"
      bob <## "alice: contact is deleted"
      alice <## "bob (Bob) deleted contact with you"
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "contact address: ok to connect"
      void $ getTermLine bob

testShortLinkDeletedInvitation :: HasCallStack => TestParams -> IO ()
testShortLinkDeletedInvitation = testChat2 aliceProfile bobProfile test
  where
    test alice bob = do
      alice ##> "/_connect 1"
      (shortLink, fullLink) <- getInvitations alice
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "invitation link: ok to connect"
      contactSLinkData <- getTermLine bob
      bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
      bob <## "alice: contact is prepared"
      alice @@@ [(":1","")]
      alice ##> "/_delete :1"
      alice <## "connection :1 deleted"
      (withCCAgentTransaction alice $ \db -> DB.query_ db "SELECT count(1) FROM connections" :: IO [[Int]]) `shouldEventuallyReturn` [[0]]
      bob ##> "/_connect contact @2"
      bob <##. "error: connection authorization failed"
      bob ##> "/_connect contact @2"
      bob <##. "error: connection authorization failed"

testShortLinkDeletedAddress :: HasCallStack => TestParams -> IO ()
testShortLinkDeletedAddress = testChat2 aliceProfile bobProfile test
  where
    test alice bob = do
      alice ##> "/ad"
      (shortLink, fullLink) <- getContactLinks alice True
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "contact address: ok to connect"
      contactSLinkData <- getTermLine bob
      bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
      bob <## "alice: contact is prepared"
      alice ##> "/da"
      alice <## "Your chat address is deleted - accepted contacts will remain connected."
      alice <## "To create a new chat address use /ad"
      (withCCAgentTransaction alice $ \db -> DB.query_ db "SELECT count(1) FROM connections" :: IO [[Int]]) `shouldEventuallyReturn` [[0]]
      bob ##> "/_connect contact @2"
      bob <##. "error: connection authorization failed"
      bob ##> "/_connect contact @2"
      bob <##. "error: connection authorization failed"

testShortLinkAddressConnectRetry :: HasCallStack => TestParams -> IO ()
testShortLinkAddressConnectRetry ps =
  withNewTestChatCfgOpts ps cfg' opts' "alice" aliceProfile $ \alice ->
    withNewTestChatCfgOpts ps cfg' opts' "bob" bobProfile $ \bob -> do
      shortLink <- withSmpServer' serverCfg' $ do
        alice ##> "/ad"
        (shortLink, fullLink) <- getContactLinks alice True
        bob ##> ("/_connect plan 1 " <> shortLink)
        bob <## "contact address: ok to connect"
        contactSLinkData <- getTermLine bob
        bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
        bob <## "alice: contact is prepared"
        pure shortLink
      alice <## "disconnected 1 connections on server localhost"
      bob ##> "/_connect contact @2 text hello"
      bob <##. "smp agent error: BROKER"
      withSmpServer' serverCfg' $ do
        alice <## "subscribed 1 connections on server localhost"
        threadDelay 250000
        bob ##> ("/_connect plan 1 " <> shortLink)
        bob <## "contact address: known prepared contact alice"
        bob ##> "/_connect contact @2 text hello"
        bob
          <### [ "alice: connection started",
                WithTime "@alice hello"
              ]
        alice
          <### [ "bob (Bob) wants to connect to you!",
                WithTime "bob> hello"
              ]
        alice <## "to accept: /ac bob"
        alice <## "to reject: /rc bob (the sender will NOT be notified)"
        alice ##> "/ac bob"
        alice <## "bob (Bob): accepting contact request, you can send messages to contact"
        concurrently_
          (bob <## "alice (Alice): contact is connected")
          (alice <## "bob (Bob): contact is connected")
        alice <##> bob
      alice <## "disconnected 2 connections on server localhost"
      bob <## "disconnected 1 connections on server localhost"
  where
    tmp = tmpPath ps
    serverCfg' =
      (smpServerCfg ps)
        { transports = [(smpTestPort2 ps, transport @TLS, False)],
          serverStoreCfg = persistentServerStoreCfg tmp
        }
    cfg' = testCfg {agentConfig = testAgentCfg {persistErrorInterval = 0}}
    opts' =
      testOpts
        { coreOptions =
            testCoreOpts
              { smpServers = ["smp://LcJUMfVhwD8yxjAiSaDzzGF3-kLG4Uh0Fl_ZIjrRwjI=:server_password@localhost:7003"]
              }
        }

testShortLinkAddressConnectRetryIncognito :: HasCallStack => TestParams -> IO ()
testShortLinkAddressConnectRetryIncognito ps =
  withNewTestChatCfgOpts ps cfg' opts' "alice" aliceProfile $ \alice ->
    withNewTestChatCfgOpts ps cfg' opts' "bob" bobProfile $ \bob -> do
      shortLink <- withSmpServer' serverCfg' $ do
        alice ##> "/ad"
        (shortLink, fullLink) <- getContactLinks alice True
        bob ##> ("/_connect plan 1 " <> shortLink)
        bob <## "contact address: ok to connect"
        contactSLinkData <- getTermLine bob
        bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
        bob <## "alice: contact is prepared"
        pure shortLink
      alice <## "disconnected 1 connections on server localhost"
      bob ##> "/_connect contact @2 incognito=on text hello"
      bob <##. "smp agent error: BROKER"
      withSmpServer' serverCfg' $ do
        alice <## "subscribed 1 connections on server localhost"
        threadDelay 250000
        bob ##> ("/_connect plan 1 " <> shortLink)
        bob <## "contact address: known prepared contact alice"
        bob ##> "/_connect contact @2 incognito=on text hello"
        line <- getTermLine bob
        let helloFirst = dropTime_ line == Just "i @alice hello"
        bobIncognito <- if helloFirst then getTermLine bob else pure line
        bob <## "alice: connection started incognito"
        unless helloFirst $ bob <# "i @alice hello"
        alice
          <### [ ConsoleString (bobIncognito <> " wants to connect to you!"),
                 WithTime (bobIncognito <> "> hello")
               ]
        alice <## ("to accept: /ac " <> bobIncognito)
        alice <## ("to reject: /rc " <> bobIncognito <> " (the sender will NOT be notified)")
        alice ##> ("/ac " <> bobIncognito)
        alice <## (bobIncognito <> ": accepting contact request, you can send messages to contact")
        concurrentlyN_
          [ do
              _ <- getTermLine bob
              bob <## ("alice (Alice): contact is connected, your incognito profile for this contact is " <> bobIncognito)
              bob <## "use /i alice to print out this incognito profile again",
            alice <## (bobIncognito <> ": contact is connected")
          ]
        alice #> ("@" <> bobIncognito <> " hi")
        bob ?<# "alice> hi"
        bob ?#> "@alice hey"
        alice <# (bobIncognito <> "> hey")
      alice <## "disconnected 2 connections on server localhost"
      bob <## "disconnected 1 connections on server localhost"
  where
    tmp = tmpPath ps
    serverCfg' =
      (smpServerCfg ps)
        { transports = [(smpTestPort2 ps, transport @TLS, False)],
          serverStoreCfg = persistentServerStoreCfg tmp
        }
    cfg' = testCfg {agentConfig = testAgentCfg {persistErrorInterval = 0}}
    opts' =
      testOpts
        { coreOptions =
            testCoreOpts
              { smpServers = ["smp://LcJUMfVhwD8yxjAiSaDzzGF3-kLG4Uh0Fl_ZIjrRwjI=:server_password@localhost:7003"]
              }
        }

testShortLinkAddressPrepareBusiness :: HasCallStack => TestParams -> IO ()
testShortLinkAddressPrepareBusiness = testChat3 businessProfile aliceProfile {fullName = "Alice @ Biz"} bobProfile test
  where
    test biz alice bob = do
      biz ##> "/ad"
      (shortLink, fullLink) <- getContactLinks biz True
      biz ##> "/auto_accept on business"
      biz <## "auto_accept on, business"
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "business address: ok to connect"
      contactSLinkData <- getTermLine bob
      bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
      bob <## "#biz: group is prepared"
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "business address: known prepared business #biz"
      bob ##> "/_connect group #1"
      bob <## "#biz: connection started"
      biz <## "#bob (Bob): accepting business address request..."
      bob <## "#biz: joining the group..."
      checkBusinessPlanWhileJoining bob shortLink
      biz <## "#bob: bob_1 joined the group"
      biz #> "#bob hi"
      bob <# "#biz biz_1> hi"
      bob #> "#biz hello"
      biz <# "#bob bob_1> hello"

      connectUsers biz alice
      biz <##> alice
      biz ##> "/a #bob alice"
      biz <## "invitation to join the group #bob sent to alice"
      alice <## "#bob (Bob): biz invites you to join the group as member"
      alice <## "use /j bob to accept"
      alice ##> "/j bob"
      concurrentlyN_
        [ do
            alice <## "#bob: you joined the group"
            alice <### [WithTime "#bob biz> hi [>>]", WithTime "#bob bob_1> hello [>>]"]
            alice <## "#bob: member bob_1 (Bob) is connected",
          biz <## "#bob: alice joined the group",
          do
            bob <## "#biz: biz_1 added alice (Alice @ Biz) to the group (connecting...)"
            bob <## "#biz: new member alice is connected"
        ]
      alice #> "#bob hey"
      concurrently_
        (bob <# "#biz alice> hey")
        (biz <# "#bob alice> hey")
      bob #> "#biz hey there"
      concurrently_
        (alice <# "#bob bob_1> hey there")
        (biz <# "#bob bob_1> hey there")
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "business address: known business #biz"
      bob <## "use #biz <message> to send messages"
      biz ##> "/d #bob"
      biz <## "#bob: you deleted the group (signed)"
      alice <## "#bob: biz deleted the group (signed)"
      alice <## "use /d #bob to delete the local copy of the group"
      bob <## "#biz: biz_1 deleted the group (signed)"
      bob <## "use /d #biz to delete the local copy of the group"
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "business address: ok to connect"
      void $ getTermLine bob

testBusinessAddressRequestMessage :: HasCallStack => TestParams -> IO ()
testBusinessAddressRequestMessage = testChat3 businessProfile aliceProfile {fullName = "Alice @ Biz"} bobProfile test
  where
    test biz alice bob = do
      biz ##> "/ad"
      (shortLink, fullLink) <- getContactLinks biz True
      biz ##> "/auto_accept on business text Welcome!"
      biz <## "auto_accept on, business"
      biz <## "auto reply:"
      biz <## "Welcome!"
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "business address: ok to connect"
      contactSLinkData <- getTermLine bob
      bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
      bob <## "#biz: group is prepared"
      bob #$> ("/_get chat #1 count=100", chat, businessGroupFeatures <> [(0, "Welcome!")])
      bob ##> "/_connect group #1 text Hello!"
      bob
        <###
          [ "#biz: connection started",
            WithTime "#biz Hello!"
          ]
      biz <# "#bob bob_1> Hello!"
      biz <## "#bob (Bob): accepting business address request..."
      bob <## "#biz: joining the group..."
      biz <### ["#bob: bob_1 joined the group"]
      bob <### ["#biz: you joined the group"]
      -- Another member should receive history
      connectUsers biz alice
      biz ##> "/a bob alice"
      biz <## "invitation to join the group #bob sent to alice"
      alice <## "#bob (Bob): biz invites you to join the group as member"
      alice <## "use /j bob to accept"
      alice ##> "/j bob"
      concurrentlyN_
        [ alice
            <###
              [ "#bob: you joined the group",
                WithTime "#bob biz> Welcome! [>>]",
                WithTime "#bob bob_1> Hello! [>>]",
                "#bob: member bob_1 (Bob) is connected"
              ],
          biz <## "#bob: alice joined the group",
          do
            bob <## "#biz: biz_1 added alice (Alice @ Biz) to the group (connecting...)"
            bob <## "#biz: new member alice is connected"
        ]

testBusinessWelcomeUpdatedLate :: HasCallStack => TestParams -> IO ()
testBusinessWelcomeUpdatedLate = testChat2 businessProfile bobProfile $ \biz bob -> do
  biz ##> "/ad"
  (shortLink, fullLink) <- getContactLinks biz True
  biz ##> "/auto_accept on business text Welcome!"
  biz <## "auto_accept on, business"
  biz <## "auto reply:"
  biz <## "Welcome!"
  bob ##> ("/_connect plan 1 " <> shortLink)
  bob <## "business address: ok to connect"
  contactSLinkData <- getTermLine bob
  bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
  bob <## "#biz: group is prepared"
  welcomeId <- lastItemId bob
  setItemAge bob welcomeId (80 * 3600)
  biz ##> "/auto_accept on business text Welcome again!"
  biz <## "auto_accept on, business"
  biz <## "auto reply:"
  biz <## "Welcome again!"
  bob ##> "/_connect group #1"
  bob <## "#biz: connection started"
  biz <## "#bob (Bob): accepting business address request..."
  bob <### ["#biz: joining the group...", "#biz: you joined the group", WithTime "#biz biz_1> [edited] Welcome again!"]
  biz <## "#bob: bob_1 joined the group"
  getItemText bob welcomeId `shouldReturn` "Welcome again!"

testShortLinkPrepareGroup :: HasCallStack => TestParams -> IO ()
testShortLinkPrepareGroup = testChat3 aliceProfile bobProfile cathProfile test
  where
    test alice bob cath = do
      createGroup2 "team" alice cath
      alice ##> "/create link #team"
      (shortLink, fullLink) <- getGroupLinks alice "team" GRMember True
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "group link: ok to connect directly"
      groupSLinkData <- getTermLine bob
      bob ##> ("/_prepare group 1 " <> fullLink <> " " <> shortLink <> " " <> groupSLinkData)
      bob <## "#team: group is prepared"
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "group link: known prepared group #team"
      bob ##> "/_connect group #1"
      bob <## "#team: connection started"
      alice <## "bob (Bob): accepting request to join group #team..."
      concurrentlyN_
        [ alice <## "#team: bob joined the group",
          do
            bob <## "#team: joining the group..."
            bob <## "#team: you joined the group"
            bob <## "#team: member cath (Catherine) is connected",
          do
            cath <## "#team: alice added bob (Bob) to the group (connecting...)"
            cath <## "#team: new member bob is connected"
        ]
      alice #> "#team 1"
      [bob, cath] *<# "#team alice> 1"
      bob #> "#team 2"
      [alice, cath] *<# "#team bob> 2"
      cath #> "#team 3"
      [alice, bob] *<# "#team cath> 3"
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "group link: known group #team"
      bob <## "use #team <message> to send messages"
      bob ##> "/l #team"
      bob <## "#team: you left the group"
      bob <## "use /d #team to delete the group"
      alice <## "#team: bob left the group (signed)"
      cath <## "#team: bob left the group (signed)"
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "group link: ok to connect directly"
      void $ getTermLine bob

testShortLinkPrepareGroupMemberIds :: HasCallStack => TestParams -> IO ()
testShortLinkPrepareGroupMemberIds =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    alice ##> ("/g " <> gName)
    alice <## ("group #" <> gName <> " is created")
    alice <## ("to add members use /a " <> gName <> " <name> or /create link #" <> gName)
    alice ##> ("/create link #" <> gName)
    (shortLink, fullLink) <- getGroupLinks alice gName GRMember True
    bob ##> ("/_connect plan 1 " <> shortLink)
    bob <## "group link: ok to connect directly"
    groupSLinkData <- getTermLine bob
    bob ##> ("/_prepare group 1 " <> fullLink <> " " <> shortLink <> " " <> groupSLinkData)
    bob <## ("#" <> gName <> ": group is prepared")
    withCCTransaction bob (\db -> DB.query_ db "SELECT length(member_id) FROM group_members") `shouldReturn` [Only (24 :: Int), Only 24]
  where
    gName = replicate 50 'g'

testShortLinkPrepareGroupReject :: HasCallStack => TestParams -> IO ()
testShortLinkPrepareGroupReject = testChatCfg3 cfg aliceProfile bobProfile cathProfile test
  where
    test alice bob cath = do
      createGroup2 "team" alice cath
      alice ##> "/create link #team"
      (shortLink, fullLink) <- getGroupLinks alice "team" GRMember True
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "group link: ok to connect directly"
      groupSLinkData <- getTermLine bob
      bob ##> ("/_prepare group 1 " <> fullLink <> " " <> shortLink <> " " <> groupSLinkData)
      bob <## "#team: group is prepared"
      bob ##> "/_connect group #1"
      bob <## "#team: connection started"
      alice <## "bob (Bob): rejecting request to join group #team, reason: GRRBlockedName"
      bob <## "#team: joining the group..."
      bob <## "#team: join rejected, reason: GRRBlockedName"

      alice #> "#team 1"
      cath <# "#team alice> 1"
      cath #> "#team 2"
      alice <# "#team cath> 2"

      -- rejected member can't send messages to group
      bob ##> "#team hello"
      bob <## "bad chat command: not current member"
    cfg = testCfg {chatHooks = defaultChatHooks {acceptMember = Just (\_ _ _ -> pure $ Left GRRBlockedName)}}

testGroupShortLinkWelcome :: HasCallStack => TestParams -> IO ()
testGroupShortLinkWelcome = testChat2 aliceProfile bobProfile test
  where
    test alice bob = do
      alice ##> "/g team"
      alice <## "group #team is created"
      alice <## "to add members use /a team <name> or /create link #team"
      alice ##> "/set welcome #team Welcome!"
      alice <## "welcome message changed to:"
      alice <## "Welcome!"
      alice ##> "/create link #team"
      (shortLink, fullLink) <- getGroupLinks alice "team" GRMember True
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "group link: ok to connect directly"
      groupSLinkData <- getTermLine bob
      bob ##> ("/_prepare group 1 " <> fullLink <> " " <> shortLink <> " " <> groupSLinkData)
      bob <## "#team: group is prepared"
      bob #$> ("/_get chat #1 count=100", chat, groupFeaturesNoE2E <> [(0, "Welcome!")])
      threadDelay 1000000 -- TODO [short links] to compensate for rounding of timestamps of received messages
      bob ##> "/_connect group #1"
      bob <## "#team: connection started"
      alice <## "bob (Bob): accepting request to join group #team..."
      concurrentlyN_
        [ alice <## "#team: bob joined the group",
          do
            bob <## "#team: joining the group..."
            bob <### ["#team: you joined the group"]
        ]
      bob #$> ("/_get chat #1 count=100", chat, groupFeaturesNoE2E <> [(0, "Welcome!"), (0, e2eeInfoNoPQStr), (0, "connected")])
      alice #> "#team 1"
      bob <# "#team alice> 1"
      bob #> "#team 2"
      alice <# "#team bob> 2"

testShortLinkGroupRetry :: HasCallStack => TestParams -> IO ()
testShortLinkGroupRetry ps = testChatOpts2 opts' aliceProfile bobProfile test ps
  where
    test alice bob = do
      shortLink <- withSmpServer' serverCfg' $ do
        connectUsers alice bob
        alice ##> "/g team"
        alice <## "group #team is created"
        alice <## "to add members use /a team <name> or /create link #team"
        alice ##> "/create link #team"
        (shortLink, fullLink) <- getGroupLinks alice "team" GRMember True
        bob ##> ("/_connect plan 1 " <> shortLink)
        bob <## "group link: ok to connect directly"
        groupSLinkData <- getTermLine bob
        bob ##> ("/_prepare group 1 " <> fullLink <> " " <> shortLink <> " " <> groupSLinkData)
        bob <## "#team: group is prepared"
        pure shortLink
      alice <## "disconnected 2 connections on server localhost"
      bob <## "disconnected 1 connections on server localhost"
      bob ##> "/_connect group #1"
      bob <##. "smp agent error: BROKER"
      withSmpServer' serverCfg' $ do
        alice <## "subscribed 2 connections on server localhost"
        bob <## "subscribed 1 connections on server localhost"
        bob ##> ("/_connect plan 1 " <> shortLink)
        bob <## "group link: known prepared group #team"
        threadDelay 250000
        bob ##> "/_connect group #1"
        bob <## "#team: connection started"
        alice <## "bob_1 (Bob): accepting request to join group #team..."
        concurrentlyN_
          [ alice <## "#team: bob_1 joined the group",
            do
              bob <## "#team: joining the group..."
              bob <## "#team: you joined the group"
          ]
        alice <## "contact and member are merged: bob, #team bob_1"
        alice <## "use @bob <message> to send messages"
        bob <## "contact and member are merged: alice, #team alice_1"
        bob <## "use @alice <message> to send messages"
        alice #> "#team 1"
        bob <# "#team alice> 1"
        bob #> "#team 2"
        alice <# "#team bob> 2"
      alice <## "disconnected 3 connections on server localhost"
      bob <## "disconnected 2 connections on server localhost"
    tmp = tmpPath ps
    serverCfg' =
      (smpServerCfg ps)
        { transports = [(smpTestPort2 ps, transport @TLS, False)],
          serverStoreCfg = persistentServerStoreCfg tmp
        }
    opts' =
      testOpts
        { coreOptions =
            testCoreOpts
              { smpServers = ["smp://LcJUMfVhwD8yxjAiSaDzzGF3-kLG4Uh0Fl_ZIjrRwjI=:server_password@localhost:7003"]
              }
        }

testShortLinkInvitationConnectPreparedContactIncognito :: HasCallStack => TestParams -> IO ()
testShortLinkInvitationConnectPreparedContactIncognito = testChat2 aliceProfile bobProfile test
  where
    test alice bob = do
      alice ##> "/_connect 1"
      (shortLink, fullLink) <- getInvitations alice
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "invitation link: ok to connect"
      contactSLinkData <- getTermLine bob
      bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
      bob <## "alice: contact is prepared"
      bob ##> "/_connect contact @2 incognito=on"
      bobIncognito <- getTermLine bob
      bob <## "alice: connection started incognito"
      _ <- getTermLine bob
      concurrentlyN_
        [ alice <## (bobIncognito <> ": contact is connected"),
          do
            bob <## ("alice (Alice): contact is connected, your incognito profile for this contact is " <> bobIncognito)
            bob <## ("use /i alice to print out this incognito profile again")
        ]
      alice #> ("@" <> bobIncognito <> " hi")
      bob ?<# "alice> hi"
      bob ?#> "@alice hey"
      alice <# (bobIncognito <> "> hey")

testShortLinkAddressConnectPreparedContactIncognito :: HasCallStack => TestParams -> IO ()
testShortLinkAddressConnectPreparedContactIncognito = testChat2 aliceProfile bobProfile test
  where
    test alice bob = do
      alice ##> "/ad"
      (shortLink, fullLink) <- getContactLinks alice True
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "contact address: ok to connect"
      contactSLinkData <- getTermLine bob
      bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
      bob <## "alice: contact is prepared"
      bob ##> "/_connect contact @2 incognito=on"
      bobIncognito <- getTermLine bob
      bob <## "alice: connection started incognito"
      alice <## (bobIncognito <> " wants to connect to you!")
      alice <## ("to accept: /ac " <> bobIncognito)
      alice <## ("to reject: /rc " <> bobIncognito <> " (the sender will NOT be notified)")
      alice ##> ("/ac " <> bobIncognito)
      alice <## (bobIncognito <> ": accepting contact request, you can send messages to contact")
      _ <- getTermLine bob
      concurrentlyN_
        [ alice <## (bobIncognito <> ": contact is connected"),
          do
            bob <## ("alice (Alice): contact is connected, your incognito profile for this contact is " <> bobIncognito)
            bob <## ("use /i alice to print out this incognito profile again")
        ]
      alice #> ("@" <> bobIncognito <> " hi")
      bob ?<# "alice> hi"
      bob ?#> "@alice hey"
      alice <# (bobIncognito <> "> hey")

testShortLinkChangePreparedContactUser :: HasCallStack => TestParams -> IO ()
testShortLinkChangePreparedContactUser = testChat2 aliceProfile bobProfile test
  where
    test alice bob = do
      bob ##> "/create user robert"
      showActiveUser bob "robert"
      bob ##> "/user bob"
      showActiveUser bob "bob (Bob)"

      alice ##> "/_connect 1"
      (shortLink, fullLink) <- getInvitations alice
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "invitation link: ok to connect"
      contactSLinkData <- getTermLine bob
      bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
      bob <## "alice: contact is prepared"

      -- 2 ids are for "user contacts", 1 id is for second user contact card, so alice is id 4
      bob ##> "/_set contact user @4 2"
      bob <## "contact alice changed from user bob to user robert"

      bob ##> "/user robert"
      showActiveUser bob "robert"

      bob ##> "/_connect contact @4 text hello"
      bob
        <### [ "alice: connection started",
               WithTime "@alice hello"
             ]
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        ( alice
            <### [ WithTime "robert> hello",
                   "robert: contact is connected"
                 ]
        )

      alice <##> bob

      alice @@@ [("@robert", "hey")]
      alice `hasContactProfiles` ["alice", "robert"]
      bob #$> ("/_get chats 2 pcc=on", chats, [("@alice", "hey"), ("@Ask SimpleX Team", ""), ("*", "")])
      bob `hasContactProfiles` ["robert", "alice", "Ask SimpleX Team"]
      bob ##> "/user bob"
      showActiveUser bob "bob (Bob)"
      bob @@@ []
      bob `hasContactProfiles` ["bob"]

testShortLinkChangePreparedContactUserDuplicate :: HasCallStack => TestParams -> IO ()
testShortLinkChangePreparedContactUserDuplicate = testChat2 aliceProfile bobProfile test
  where
    test alice bob = do
      bob ##> "/create user robert"
      showActiveUser bob "robert"

      connectUsers alice bob
      alice <##> bob

      bob ##> "/user bob"
      showActiveUser bob "bob (Bob)"

      alice ##> "/_connect 1"
      (shortLink, fullLink) <- getInvitations alice
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "invitation link: ok to connect"
      contactSLinkData <- getTermLine bob
      bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
      bob <## "alice: contact is prepared"

      -- 2 ids are for "user contacts"
      -- 1 id is for second user contact card
      -- 1 for second user's alice
      -- so this alice is id 5
      bob ##> "/_set contact user @5 2"
      bob <## "contact alice changed from user bob to user robert, new local name: alice_1"

      bob ##> "/user robert"
      showActiveUser bob "robert"

      bob ##> "/_connect contact @5 text hello"
      bob
        <### [ "alice_1: connection started",
               WithTime "@alice_1 hello"
             ]
      concurrently_
        (bob <## "alice_1 (Alice): contact is connected")
        ( alice
            <### [ WithTime "robert_1> hello",
                   "robert_1: contact is connected"
                 ]
        )

      alice #> "@robert_1 hi"
      bob <# "alice_1> hi"
      bob #> "@alice_1 hey"
      alice <# "robert_1> hey"

      alice <##> bob

      alice @@@ [("@robert", "hey"), ("@robert_1", "hey")]
      alice `hasContactProfiles` ["alice", "robert", "robert"]
      bob #$> ("/_get chats 2 pcc=on", chats, [("@alice", "hey"), ("@alice_1", "hey"), ("@Ask SimpleX Team", ""), ("*", "")])
      bob `hasContactProfiles` ["robert", "alice", "alice", "Ask SimpleX Team"]
      bob ##> "/user bob"
      showActiveUser bob "bob (Bob)"
      bob @@@ []
      bob `hasContactProfiles` ["bob"]

testShortLinkConnectPreparedGroupIncognito :: HasCallStack => TestParams -> IO ()
testShortLinkConnectPreparedGroupIncognito = testChat3 aliceProfile bobProfile cathProfile test
  where
    test alice bob cath = do
      createGroup2 "team" alice cath
      alice ##> "/create link #team"
      (shortLink, fullLink) <- getGroupLinks alice "team" GRMember True
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "group link: ok to connect directly"
      groupSLinkData <- getTermLine bob
      bob ##> ("/_prepare group 1 " <> fullLink <> " " <> shortLink <> " " <> groupSLinkData)
      bob <## "#team: group is prepared"
      bob ##> "/_connect group #1 incognito=on"
      bobIncognito <- getTermLine bob
      bob <## "#team: connection started incognito"
      alice <## (bobIncognito <> ": accepting request to join group #team...")
      concurrentlyN_
        [ alice <## ("#team: " <> bobIncognito <> " joined the group"),
          do
            bob <## "#team: joining the group..."
            bob <## ("#team: you joined the group incognito as " <> bobIncognito)
            bob <## "#team: member cath (Catherine) is connected",
          do
            cath <## ("#team: alice added " <> bobIncognito <> " to the group (connecting...)")
            cath <## ("#team: new member " <> bobIncognito <> " is connected")
        ]

      alice #> "#team 1"
      bob ?<# "#team alice> 1"
      cath <# "#team alice> 1"

      bob ?#> "#team 2"
      [alice, cath] *<# ("#team " <> bobIncognito <> "> 2")

      cath #> "#team 3"
      alice <# "#team cath> 3"
      bob ?<# "#team cath> 3"

testJoinGroupIncognitoPeerType :: HasCallStack => Maybe ChatPeerType -> TestParams -> IO ()
testJoinGroupIncognitoPeerType peerType_ = testChat3 aliceProfile bobProfile {peerType = peerType_} cathProfile test
  where
    test alice bob cath = do
      createGroup2 "team" alice cath
      alice ##> "/create link #team"
      (shortLink, fullLink) <- getGroupLinks alice "team" GRMember True
      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "group link: ok to connect directly"
      groupSLinkData <- getTermLine bob
      bob ##> ("/_prepare group 1 " <> fullLink <> " " <> shortLink <> " " <> groupSLinkData)
      bob <## "#team: group is prepared"
      bob ##> "/_connect group #1 incognito=on"
      bobIncognito <- getTermLine bob
      bob <## "#team: connection started incognito"
      alice <## (bobIncognito <> ": accepting request to join group #team...")
      concurrentlyN_
        [ alice <## ("#team: " <> bobIncognito <> " joined the group"),
          do
            bob <## "#team: joining the group..."
            bob <## ("#team: you joined the group incognito as " <> bobIncognito)
            bob <## "#team: member cath (Catherine) is connected",
          do
            cath <## ("#team: alice added " <> bobIncognito <> " to the group (connecting...)")
            cath <## ("#team: new member " <> bobIncognito <> " is connected")
        ]
      forM_ [alice, cath] $ \cc -> do
        GroupMember {memberProfile} <- getTestMember cc "team" (T.pack bobIncognito)
        peerType (fromLocalProfile memberProfile) `shouldBe` peerType_

testShortLinkChangePreparedGroupUser :: HasCallStack => TestParams -> IO ()
testShortLinkChangePreparedGroupUser = testChat3 aliceProfile bobProfile cathProfile test
  where
    test alice bob cath = do
      createGroup2 "team" alice cath
      alice ##> "/create link #team"
      (shortLink, fullLink) <- getGroupLinks alice "team" GRMember True

      bob ##> "/create user robert"
      showActiveUser bob "robert"
      bob ##> "/user bob"
      showActiveUser bob "bob (Bob)"

      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "group link: ok to connect directly"
      groupSLinkData <- getTermLine bob
      bob ##> ("/_prepare group 1 " <> fullLink <> " " <> shortLink <> " " <> groupSLinkData)
      bob <## "#team: group is prepared"

      bob ##> "/_set group user #1 2"
      bob <## "group #team changed from user bob to user robert"

      bob ##> "/user robert"
      showActiveUser bob "robert"

      bob ##> "/_connect group #1"
      bob <## "#team: connection started"
      alice <## "robert: accepting request to join group #team..."
      concurrentlyN_
        [ alice <## "#team: robert joined the group",
          do
            bob <## "#team: joining the group..."
            bob <## "#team: you joined the group"
            bob <## "#team: member cath (Catherine) is connected",
          do
            cath <## "#team: alice added robert to the group (connecting...)"
            cath <## "#team: new member robert is connected"
        ]

      alice #> "#team 1"
      [bob, cath] *<# "#team alice> 1"
      bob #> "#team 2"
      [alice, cath] *<# "#team robert> 2"
      threadDelay 1000000
      cath #> "#team 3"
      [alice, bob] *<# "#team cath> 3"

      alice @@@ [("#team", "3"), ("@cath","sent invitation to join group team as admin")]
      alice `hasContactProfiles` ["alice", "cath", "robert"]
      bob #$> ("/_get chats 2 pcc=on", chats, [("#team", "3"), ("@Ask SimpleX Team", ""), ("*", "")])
      bob `hasContactProfiles` ["robert", "alice", "cath", "Ask SimpleX Team"]
      cath @@@ [("#team", "3"), ("@alice","received invitation to join group team as admin")]
      cath `hasContactProfiles` ["cath", "alice", "robert"]
      bob ##> "/user bob"
      showActiveUser bob "bob (Bob)"
      bob @@@ []
      bob `hasContactProfiles` ["bob"]

testShortLinkChangePreparedGroupUserDuplicate :: HasCallStack => TestParams -> IO ()
testShortLinkChangePreparedGroupUserDuplicate = testChat3 aliceProfile bobProfile cathProfile test
  where
    test alice bob cath = do
      createGroup2 "team" alice cath
      alice ##> "/create link #team"
      (shortLink, fullLink) <- getGroupLinks alice "team" GRMember True

      bob ##> "/create user robert"
      showActiveUser bob "robert"

      bob ##> ("/_connect plan 2 " <> shortLink)
      bob <## "group link: ok to connect directly"
      groupSLinkData1 <- getTermLine bob
      bob ##> ("/_prepare group 2 " <> fullLink <> " " <> shortLink <> " " <> groupSLinkData1)
      bob <## "#team: group is prepared"

      bob ##> "/user bob"
      showActiveUser bob "bob (Bob)"

      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "group link: ok to connect directly"
      groupSLinkData2 <- getTermLine bob
      bob ##> ("/_prepare group 1 " <> fullLink <> " " <> shortLink <> " " <> groupSLinkData2)
      bob <## "#team: group is prepared"

      bob ##> "/_set group user #2 2"
      bob <## "group #team changed from user bob to user robert, new local name: #team_1"

      bob ##> "/user robert"
      showActiveUser bob "robert"

      bob ##> "/_connect group #2"
      bob <## "#team_1: connection started"
      alice <## "robert: accepting request to join group #team..."
      concurrentlyN_
        [ alice <## "#team: robert joined the group",
          do
            bob <## "#team_1: joining the group..."
            bob <## "#team_1: you joined the group"
            bob <## "#team_1: member cath (Catherine) is connected",
          do
            cath <## "#team: alice added robert to the group (connecting...)"
            cath <## "#team: new member robert is connected"
        ]

      alice #> "#team 1"
      bob <# "#team_1 alice> 1"
      cath <# "#team alice> 1"

      bob #> "#team_1 2"
      [alice, cath] *<# "#team robert> 2"

      cath #> "#team 3"
      alice <# "#team cath> 3"
      bob <# "#team_1 cath> 3"

      -- also connect to the first prepared instance of group
      bob ##> "/_connect group #1"
      bob <## "#team: connection started"
      alice <## "robert_1: accepting request to join group #team..."
      concurrentlyN_
        [ alice <## "#team: robert_1 joined the group",
          bob
            <### [ "#team: joining the group...",
                   "#team: you joined the group",
                   "#team: member cath_1 (Catherine) is connected",
                   "#team: member robert_2 is connected",
                   WithTime "#team alice_1> 1 [>>]",
                   WithTime "#team robert_2> 2 [>>]",
                   WithTime "#team cath_1> 3 [>>]",
                   -- for previously joined instance of group:
                   "#team_1: alice added robert_1 to the group (connecting...)",
                   "#team_1: new member robert_1 is connected"
                 ],
          do
            cath <## "#team: alice added robert_1 to the group (connecting...)"
            cath <## "#team: new member robert_1 is connected"
        ]

      alice #> "#team 4"
      bob
        <### [ WithTime "#team_1 alice> 4",
               WithTime "#team alice_1> 4"
             ]
      cath <# "#team alice> 4"

      bob `send` "#team_1 5"
      bob <### [WithTime "#team_1 5", WithTime "#team robert_2> 5"]
      [alice, cath] *<# "#team robert> 5"

      bob `send` "#team 6"
      bob <### [WithTime "#team 6", WithTime "#team_1 robert_1> 6"]
      [alice, cath] *<# "#team robert_1> 6"

      threadDelay 1000000
      cath #> "#team 7"
      alice <# "#team cath> 7"
      bob
        <### [ WithTime "#team_1 cath> 7",
               WithTime "#team cath_1> 7"
             ]

      alice @@@ [("#team", "7"), ("@cath","sent invitation to join group team as admin")]
      alice `hasContactProfiles` ["alice", "cath", "robert", "robert"]
      bob `hasContactProfiles` ["robert", "robert", "robert", "alice", "alice", "cath", "cath", "Ask SimpleX Team"]
      cath @@@ [("#team", "7"), ("@alice","received invitation to join group team as admin")]
      cath `hasContactProfiles` ["cath", "alice", "robert", "robert"]
      bob ##> "/user bob"
      showActiveUser bob "bob (Bob)"
      bob @@@ []
      bob `hasContactProfiles` ["bob"]

testShortLinkInvitationSetIncognito :: HasCallStack => TestParams -> IO ()
testShortLinkInvitationSetIncognito = testChat2 aliceProfile bobProfile test
  where
    test alice bob = do
      alice ##> "/_connect 1"
      (shortLink, fullLink) <- getInvitations alice

      alice ##> "/_set incognito :1 on"
      aliceIncognito <- getTermLine alice
      alice <## "connection 1 changed to incognito"

      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "invitation link: ok to connect"
      contactSLinkData <- getTermLine bob
      bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
      bob <## (aliceIncognito <> ": contact is prepared")
      bob ##> "/_connect contact @2 text hello"
      bob
        <### [ ConsoleString (aliceIncognito <> ": connection started"),
               WithTime ("@" <> aliceIncognito <> " hello")
             ]
      concurrentlyN_
        [ bob <## (aliceIncognito <> ": contact is connected"),
          alice
            <### [ WithTime "i bob> hello",
                   ConsoleString aliceIncognito,
                   ConsoleString ("bob (Bob): contact is connected, your incognito profile for this contact is " <> aliceIncognito),
                   "use /i bob to print out this incognito profile again"
                 ]
        ]
      alice ?#> ("@bob hi")
      bob <# (aliceIncognito <> "> hi")
      bob #> ("@" <> aliceIncognito <> " hey")
      alice ?<# ("bob> hey")

testShortLinkInvitationChangeUser :: HasCallStack => TestParams -> IO ()
testShortLinkInvitationChangeUser = testChat2 aliceProfile bobProfile test
  where
    test alice bob = do
      alice ##> "/create user alisa"
      showActiveUser alice "alisa"
      alice ##> "/user alice"
      showActiveUser alice "alice (Alice)"

      alice ##> "/_connect 1"
      _ <- getInvitations alice

      alice ##> "/_set conn user :1 2"
      alice <## "connection 1 changed from user alice to user alisa, new link:"
      alice <## ""
      shortLink <- getTermLine alice
      alice <## ""
      alice <## "The invitation link for old clients:"
      fullLink <- getTermLine alice
      alice ##> "/user alisa"
      showActiveUser alice "alisa"

      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "invitation link: ok to connect"
      contactSLinkData <- getTermLine bob
      bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
      bob <## "alisa: contact is prepared"
      bob ##> "/_connect contact @2 text hello"
      bob
        <### [ "alisa: connection started",
               WithTime "@alisa hello"
             ]
      (_, connectedFirst) <-
        concurrently
          (bob <## "alisa: contact is connected")
          ( getTermLine alice >>= \case
              "bob (Bob): contact is connected" -> do
                alice <## "bob: standard end-to-end encryption enabled"
                alice <# "bob> hello"
                pure True
              l -> do
                dropTime l `shouldBe` "bob> hello"
                alice <## "bob (Bob): contact is connected"
                pure False
          )
      alice #> "@bob hi"
      bob <# "alisa> hi"
      bob #> "@alisa hey"
      when connectedFirst $ alice <## "bob: quantum resistant end-to-end encryption enabled"
      alice <# "bob> hey"

testShortLinkAddressChangeProfile :: HasCallStack => TestParams -> IO ()
testShortLinkAddressChangeProfile = testChat2 aliceProfile bobProfile test
  where
    test alice bob = do
      alice ##> "/ad"
      (shortLink, fullLink) <- getContactLinks alice True

      alice ##> "/p alisa"
      alice <## "user profile is changed to alisa (your 0 contacts are notified)"

      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "contact address: ok to connect"
      contactSLinkData <- getTermLine bob
      bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
      bob <## "alisa: contact is prepared"
      bob ##> "/_connect contact @2 text hello"
      bob
        <### [ "alisa: connection started",
               WithTime "@alisa hello"
             ]
      alice
        <### [ "bob (Bob) wants to connect to you!",
               WithTime "bob> hello"
             ]
      alice <## "to accept: /ac bob"
      alice <## "to reject: /rc bob (the sender will NOT be notified)"
      alice ##> "/ac i bob"
      alice <## "bad chat command: incognito not allowed for address with short link data"
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alisa: contact is connected")
        (alice <## "bob (Bob): contact is connected")
      alice <##> bob

testShortLinkAddressChangeAutoReply :: HasCallStack => TestParams -> IO ()
testShortLinkAddressChangeAutoReply = testChat3 aliceProfile bobProfile cathProfile test
  where
    test alice bob cath = do
      alice ##> "/ad"
      (shortLink, fullLink) <- getContactLinks alice True

      alice ##> "/auto_accept on incognito=off text welcome!"
      alice <## "auto_accept on"
      alice <## "auto reply:"
      alice <## "welcome!"

      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "contact address: ok to connect"
      bobContactSLinkData <- getTermLine bob
      bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> bobContactSLinkData)
      bob <## "alice: contact is prepared"
      bob ##> "/_connect contact @2 text hello"
      bob
        <### [ "alice: connection started",
               WithTime "@alice hello"
             ]
      alice <# "bob> hello"
      alice <## "bob (Bob): accepting contact request..."
      alice <## "bob (Bob): you can send messages to contact"
      concurrently_
        (bob <### ["alice (Alice): contact is connected"])
        (alice <### ["bob (Bob): contact is connected"])
      alice <##> bob
      alice ##> "/auto_accept on incognito=off"
      alice <## "auto_accept on"

      cath ##> ("/_connect plan 1 " <> shortLink)
      cath <## "contact address: ok to connect"
      cathContactSLinkData <- getTermLine cath
      cath ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> cathContactSLinkData)
      cath <## "alice: contact is prepared"
      cath ##> "/_connect contact @2 text hello"
      cath
        <### [ "alice: connection started",
               WithTime "@alice hello"
             ]
      alice <# "cath> hello"
      alice <## "cath (Catherine): accepting contact request..."
      alice <## "cath (Catherine): you can send messages to contact"
      concurrently_
        (cath <## "alice (Alice): contact is connected")
        (alice <## "cath (Catherine): contact is connected")
      alice <##> cath

testShortLinkGroupChangeProfile :: HasCallStack => TestParams -> IO ()
testShortLinkGroupChangeProfile = testChat3 aliceProfile bobProfile cathProfile test
  where
    test alice bob cath = do
      createGroup2 "team" alice cath
      alice ##> "/create link #team"
      (shortLink, fullLink) <- getGroupLinks alice "team" GRMember True

      alice ##> "/gp team club"
      alice <## "changed to #club"
      cath <## "alice updated group #team: (signed)"
      cath <## "changed to #club"

      bob ##> ("/_connect plan 1 " <> shortLink)
      bob <## "group link: ok to connect directly"
      groupSLinkData <- getTermLine bob
      bob ##> ("/_prepare group 1 " <> fullLink <> " " <> shortLink <> " " <> groupSLinkData)
      bob <## "#club: group is prepared"
      bob ##> "/_connect group #1"
      bob <## "#club: connection started"
      alice <## "bob (Bob): accepting request to join group #club..."
      concurrentlyN_
        [ alice <## "#club: bob joined the group",
          do
            bob <## "#club: joining the group..."
            bob <## "#club: you joined the group"
            bob <## "#club: member cath (Catherine) is connected",
          do
            cath <## "#club: alice added bob (Bob) to the group (connecting...)"
            cath <## "#club: new member bob is connected"
        ]
      alice #> "#club 1"
      [bob, cath] *<# "#club alice> 1"
      bob #> "#club 2"
      [alice, cath] *<# "#club bob> 2"
      cath #> "#club 3"
      [alice, bob] *<# "#club cath> 3"

testShortLinkGroupChangeProfileReceived :: HasCallStack => TestParams -> IO ()
testShortLinkGroupChangeProfileReceived = testChat3 aliceProfile bobProfile cathProfile test
  where
    test alice bob cath = do
      createGroup2' "team" alice (cath, GROwner) True
      alice ##> "/create link #team"
      (shortLink, fullLink) <- getGroupLinks alice "team" GRMember True

      cath ##> "/gp team club"
      cath <## "changed to #club"
      alice <## "cath updated group #team: (signed)"
      alice <## "changed to #club"

      let planGroupLinkData = do
            bob ##> ("/_connect plan 1 " <> shortLink)
            bob <## "group link: ok to connect directly"
            getTermLine bob
      (T.isInfixOf "\"displayName\":\"club\"" . T.pack <$> planGroupLinkData) `shouldEventuallyReturn` True
      groupSLinkData <- planGroupLinkData
      bob ##> ("/_prepare group 1 " <> fullLink <> " " <> shortLink <> " " <> groupSLinkData)
      bob <## "#club: group is prepared"
      bob ##> "/_connect group #1"
      bob <## "#club: connection started"
      alice <## "bob (Bob): accepting request to join group #club..."
      concurrentlyN_
        [ alice <## "#club: bob joined the group",
          do
            bob <## "#club: joining the group..."
            bob <## "#club: you joined the group"
            bob <## "#club: member cath (Catherine) is connected",
          do
            cath <## "#club: alice added bob (Bob) to the group (connecting...)"
            cath <## "#club: new member bob is connected"
        ]
      alice #> "#club 1"
      [bob, cath] *<# "#club alice> 1"
      bob #> "#club 2"
      [alice, cath] *<# "#club bob> 2"
      cath #> "#club 3"
      [alice, bob] *<# "#club cath> 3"

testClientService :: HasCallStack => TestParams -> IO ()
testClientService ps =
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChat ps "bob" bobProfile $ \bob -> do
      -- create user as service
      withNewTestChat_ ps "service" True serviceProfile $ \service -> do
        connectUsers alice service
        alice <##> service
        service ##> "/set client service 1:service_user off"
        service <## "error: chat not stopped"
        service ##> "/users"
        service <## "service_user (Service user) (active, service)"
      -- connect as service
      withTestChat ps "service" $ \service -> do
        subscribeClientService service 1
        alice <##> service
      setClientService ps "off"
      -- connect without service
      withTestChat ps "service" $ \service -> do
        service <## "subscribed 1 connections on server localhost"
        alice <##> service
        connectUsers bob service
        bob <##> service
      setClientService ps "on"
      -- connect as service, queue associated
      withTestChat ps "service" $ \service -> do
        service <## "subscribed 2 connections on server localhost"
        alice <##> service
        bob <##> service
      -- connect as service
      withTestChat ps "service" $ \service -> do
        subscribeClientService service 2
        alice <##> service
        bob <##> service

testSwitchClientService :: HasCallStack => TestParams -> IO ()
testSwitchClientService ps =
  withNewTestChat ps "user" aliceProfile $ \alice ->
    withNewTestChat ps "bob" bobProfile $ \bob -> do
      -- create user without service
      withNewTestChat_ ps "service" False serviceProfile $ \service -> do
        connectUsers alice service
        alice <##> service
      -- connect without service
      withTestChat ps "service" $ \service -> do
        service <## "subscribed 1 connections on server localhost"
        alice <##> service
      setClientService ps "on"
      -- connect as service, queue associated
      withTestChat ps "service" $ \service -> do
        service <## "subscribed 1 connections on server localhost"
        alice <##> service
        connectUsers bob service
        bob <##> service
      -- connect as service
      withTestChat ps "service" $ \service -> do
        subscribeClientService service 2
        alice <##> service
        bob <##> service
      -- connect without service
      setClientService ps "off"
      withTestChat ps "service" $ \service -> do
        service <## "subscribed 2 connections on server localhost"
        alice <##> service
        bob <##> service

setClientService :: TestParams -> String -> IO ()
setClientService ps onOff =
  withTestChatCfgOpts ps testCfg testOpts {coreOptions = testCoreOpts {maintenance = True}} "service" $ \service -> do
    service ##> ("/set client service 1:service_user " <> onOff)
    service <## "ok"
    
subscribeClientService :: TestCC -> Int -> IO ()
subscribeClientService service n =
  service
    <###
      [ ConsoleString $ "subscribed service (" <> show n <> " connections) on server localhost: ok",
        "received messages from service on server localhost"
      ]
