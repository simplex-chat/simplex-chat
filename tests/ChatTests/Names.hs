{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PostfixOperators #-}

module ChatTests.Names where

import ChatClient
import ChatTests.DBUtils
import ChatTests.Groups (memberJoinChannel, memberJoinChannel', prepareChannel', prepareChannel1Relay, waitConnectedContactsSettled, waitQueuedLinkUpdates, waitRosterApplied)
import ChatTests.Utils
import Control.Concurrent.Async (concurrently_)
import Control.Concurrent.STM (atomically)
import Control.Monad (forM_, void)
import Control.Monad.Except (runExceptT)
import Control.Monad.Reader (runReaderT)
import qualified Data.ByteString.Char8 as B
import Data.Int (Int64)
import Data.List (find)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import NameResolver
import Simplex.Chat.Badges (ProofPresHeader (..))
import Simplex.Chat.Controller (NamePrice (..), NameWarning (..), storeCxt)
import Simplex.Chat.Library.Commands (nameRecordOrWarning)
import Simplex.Chat.Library.Internal (groupMemberKey, groupPresHeader, sendDirectContactMessage, sendGroupMessage')
import Simplex.Chat.Names (SimplexDomainClaim (..), SimplexDomainProof (..))
import Simplex.Chat.Protocol (ChatBinding (..), ChatMsgEvent (XInfo), encodeChatBinding)
import Simplex.Chat.Store (migrations)
import Simplex.Chat.Store.Groups (getGroupMembers)
import Simplex.Chat.Store.Shared (getGroupInfoKeys)
import Simplex.Chat.Types (GroupInfoKeys (..), Profile (..), userProfileDirect)
import Simplex.Chat.Types.Shared (GroupMemberRole (..))
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Messaging.Agent.Store.Interface (execSQL)
import Simplex.Messaging.Agent.Store.Shared (Migration (Migration))
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Encoding.String (buildBytes)
import Simplex.Messaging.Names.Record (NamePricing (..), NameRecord, NameRegistration (..), NameReservedReason (..), USDCents (..))
import Simplex.Messaging.SimplexName (SimplexDomain (..), SimplexNameInfo (..), SimplexNameType (..), SimplexTLD (..))
import Simplex.Messaging.SystemTime (RoundedSystemTime (..), roundedToUTCTime)
import Simplex.Messaging.Util (encodeJSON)
import Test.Hspec hiding (it)

chatNamesTests :: SpecWith TestParams
chatNamesTests = do
  it "connect by resolved name" testConnectByName
  it "profile update without the name keeps the name" testUpdateProfileKeepsName
  it "name changed in a member profile is not verified" testMemberProfileNameChanged
  it "name with a changed address is not verified" testNameAddressChanged
  it "contact name is verified again by its address" testContactDomainVerify
  it "contact name is verified by its proof" testContactNameProof
  it "name with a changed address is verified by its proof" testNameAddressChangedProof
  it "name proof from another chat is not stored" testNameProofOtherChat
  it "name proof from a group member is not stored" testMemberNameProof
  it "stored name proofs are cleared by the migration" testNameProofsMigration
  it "stopping address sharing removes the name" testAddressSharingOffRemovesName
  it "deleting the address removes the name" testAddressDeleteRemovesName
  it "connect by name not claimed in link profile is rejected" testConnectByNameNotClaimed
  it "prepare with a name not claimed in link profile is not verified" testPrepareNameNotClaimed
  it "prepared chat moved to another user sets the user's other chat with the name moved" testPrepareNameChangeUser
  it "connect by name to a known contact not claimed in profile is rejected" testConnectByNameKnownContactNotClaimed
  it "connect by unregistered name reports it is available" testConnectByNameNotFound
  it "set name not resolving to own address is rejected" testSetNameNotOwnAddress
  it "channel name is not verified just by joining via link" testChannelDomainLinkJoinUnverified
  it "verify channel name, fail on re-point, retain status on refresh" testChannelDomainVerify
  it "channel name is verified by the link of the channel" testChannelDomainVerifyChannelLink
  it "connect by channel name" testConnectByChannelName
  it "channel name is verified when the channel is prepared with it" testPrepareChannelWithName
  it "name proofs in link data are not stored" testLinkDataNameProofs
  it "connect by name resolving to channel (primary) and direct contact" testConnectByNameChannelAndContact
  it "connect by name resolving to direct contact (primary) and channel" testConnectByNameContactAndChannel
  it "connect by name resolving to business (primary) and channel" testConnectByNameBusinessAndChannel
  describe "connection plan: the name lookup answers" $ do
    it "reserved for another reason" testPlanNameReservedOther
    it "registered with no usable link" testPlanNameNoValidLink
    it "known chat and own name, name moved to a new address" testPlanKnownNameAddressChanged
    it "known chat, name moved, new chat opened" testPlanKnownNameNewChatOpened
    it "known chat and own name, name moved to another known chat" testPlanKnownNameMovedToKnownChat
    it "known chat, name moved to a known business chat" testPlanKnownNameMovedToBusinessChat
    it "known chat, name now available" testPlanKnownNameAvailable
    it "known chat and own name, name without link or reserved" testPlanKnownNameReserved
    it "known chat and own name, the request failed" testPlanKnownNameResolverFailed
    it "known chat and own name, the name's new link cannot be fetched" testPlanKnownNameLinkFailed
    it "own channel expired, joined channel moved to a new channel, new channel joined" testPlanChannelNameMoved
    it "joined channel moved to a channel with no relays" testPlanChannelNameMovedNoRelays
    it "no local chat, the channel has no relays" testPlanNameChannelNoRelays
    it "no local chat, removed from the channel with a notice" testPlanChannelNameNotice
    it "known chats, the name's link differs only in its key hash" testPlanNameLinkKeyHash
    it "known chats, the name's link differs only in its server address" testPlanNameLinkServer
    it "local chats, before and after the name expired" testPlanLocalChats
    it "bare name, the other kind's chat moved, offered" testPlanNameOtherKindMoved
    it "bare name, the other kind is a business chat" testPlanNameOtherKindBusiness
    it "known chat, resolved on every call" testPlanKnownNameStale
    it "no local chat, resolved on every call" testPlanNameResolvedEveryCall
    it "own name, expired" testPlanOwnNameExpired
    it "own name, now available" testPlanOwnNameAvailable
    it "the request failed" testPlanNameResolverFailed
    it "resolve=never: local hit and miss" testPlanNameResolveNever
  describe "name warnings" $ do
    it "registration record or warning" $ \_ -> testNameRecordOrWarning

testConnectByName :: HasCallStack => TestParams -> IO ()
testConnectByName ps = withSmpServerAndNames ps $ \reg ->
  testChat2 aliceProfile bobProfile (test reg) ps
  where
    aliceName = SimplexNameInfo NTContact (SimplexDomain TLDSimplex "alice" [])
    test reg alice bob = do
      mapM_ enableNamesRole [alice, bob]
      alice ##> "/ad"
      (shortLink, _) <- getContactLinks alice True
      registerName reg aliceName (contactNameRecord "alice.simplex" (T.pack shortLink))
      alice ##> "/_set domain 1 alice.simplex"
      alice <## "new contact address set"
      bob ##> "/c @alice.simplex"
      bob <## "alice: connection started"
      alice <## "bob (Bob) wants to connect to you!"
      alice <## "to accept: /ac bob"
      alice <## "to reject: /rc bob (the sender will NOT be notified)"
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob): contact is connected")
      alice <##> bob
      bob ##> "/i alice"
      bob <## "contact ID: 2"
      bob <## "receiving messages via: localhost"
      bob <## "sending messages via: localhost"
      _ <- getTermLine bob
      bob <## "SimpleX name: @alice.simplex (verified)"
      bob <## "you've shared main profile with this contact"
      bob <## "connection not verified, use /code command to see security code"
      bob <## "quantum resistant end-to-end encryption"
      _ <- getTermLine bob
      pure ()

testUpdateProfileKeepsName :: HasCallStack => TestParams -> IO ()
testUpdateProfileKeepsName ps = withSmpServerAndNames ps $ \reg ->
  testChat2 aliceProfile bobProfile (test reg) ps
  where
    aliceName = SimplexNameInfo NTContact (SimplexDomain TLDSimplex "alice" [])
    test reg alice bob = do
      mapM_ enableNamesRole [alice, bob]
      alice ##> "/ad"
      (shortLink, _) <- getContactLinks alice True
      registerName reg aliceName (contactNameRecord "alice.simplex" (T.pack shortLink))
      alice ##> "/_set domain 1 alice.simplex"
      alice <## "new contact address set"
      bob ##> "/c @alice.simplex"
      bob <## "alice: connection started"
      alice <## "bob (Bob) wants to connect to you!"
      alice <## "to accept: /ac bob"
      alice <## "to reject: /rc bob (the sender will NOT be notified)"
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob): contact is connected")
      alice ##> ("/_profile 1 {\"displayName\": \"alice\", \"fullName\": \"\", \"shortDescr\": \"new bio\", \"contactLink\": \"" <> shortLink <> "\"}")
      alice <## "user bio changed to new bio (your 1 contacts are notified)"
      bob <## "contact alice updated bio: new bio"
      bob ##> "/i alice"
      bob <## "contact ID: 2"
      bob <## "receiving messages via: localhost"
      bob <## "sending messages via: localhost"
      _ <- getTermLine bob
      bob <## "SimpleX name: @alice.simplex (verified)"
      bob <## "you've shared main profile with this contact"
      bob <## "connection not verified, use /code command to see security code"
      bob <## "quantum resistant end-to-end encryption"
      _ <- getTermLine bob
      pure ()

testMemberProfileNameChanged :: HasCallStack => TestParams -> IO ()
testMemberProfileNameChanged = withAliceName $ \reg (shortLink, _) alice bob -> do
  connectBobByName "@alice.simplex" alice bob
  createGroup2' "team" alice (bob, GRAdmin) False
  alice ##> "/d bob"
  alice <## "bob: contact is deleted"
  bob <## "alice (Alice) deleted contact with you"
  registerName reg alisaName (contactNameRecord "alisa.simplex" (T.pack shortLink))
  alice ##> "/_set domain 1 alisa.simplex"
  alice ##> "/p alisa"
  alice <## "user profile is changed to alisa (your 0 contacts are notified)"
  alice #> "#team hello"
  bob <## "contact alice changed to alisa"
  bob <## "use @alisa <message> to send messages"
  bob <# "#team alisa> hello"
  withCCTransaction bob (\db -> DB.query_ db "SELECT contact_domain, contact_domain_verified FROM contact_profiles WHERE contact_domain IS NOT NULL")
    `shouldReturn` [(Just "alisa.simplex" :: Maybe String, Nothing :: Maybe Int)]
  where
    alisaName = SimplexNameInfo NTContact (SimplexDomain TLDSimplex "alisa" [])

testNameAddressChanged :: HasCallStack => TestParams -> IO ()
testNameAddressChanged = withAliceName $ \_reg (shortLink, _) alice bob -> do
  connectBobByName "@alice.simplex" alice bob
  alice ##> ("/_profile 1 {\"displayName\": \"alice\", \"fullName\": \"\", \"shortDescr\": \"Alice\", \"contactLink\": \"" <> otherLink shortLink <> "\"}")
  alice <## "new contact address set"
  bob <## "alice set new contact address, use /info alice to view"
  withCCTransaction bob (\db -> DB.query_ db "SELECT contact_domain_verified FROM contact_profiles WHERE contact_domain IS NOT NULL")
    `shouldReturn` [[Nothing :: Maybe Int]]
  storedNameProof bob `shouldReturn` [Nothing]

testContactDomainVerify :: HasCallStack => TestParams -> IO ()
testContactDomainVerify = withAliceName $ \reg (shortLink, _) alice bob -> do
  connectBobByName "@alice.simplex" alice bob
  bob ##> "/_verify domain @2"
  bob <## "SimpleX name @alice.simplex verified"
  registerName reg aliceSimplexName (aliceRecord $ otherLink shortLink)
  bob ##> "/_verify domain @2"
  bob <## "SimpleX name @alice.simplex not verified: the name does not resolve to this address"
  bob ##> "/_connect plan 1 @alice.simplex resolve=never"
  bob <## "no matching chat found, name resolution is disabled"
  registerName reg acmeName (contactNameRecord "acme.simplex" (T.pack shortLink))
  withCCTransaction bob $ \db -> DB.execute_ db "UPDATE contact_profiles SET contact_domain = 'acme.simplex' WHERE contact_domain = 'alice.simplex'"
  bob ##> "/_verify domain @2"
  bob <## "SimpleX name @acme.simplex not verified: the name is not included in this address's profile"
  where
    acmeName = SimplexNameInfo NTContact (SimplexDomain TLDSimplex "acme" [])

testContactNameProof :: HasCallStack => TestParams -> IO ()
testContactNameProof = withAliceName $ \_reg _ alice bob -> do
  connectUsers alice bob
  bob ##> "/_verify domain @2"
  bob <## "SimpleX name @alice.simplex verified"
  otherProof <- randomNameProof $ PHTest ""
  withCCTransaction bob $ \db -> DB.execute db "UPDATE contact_profiles SET contact_domain_proof = ? WHERE contact_domain IS NOT NULL" [encodeJSON otherProof]
  bob ##> "/_verify domain @2"
  bob <## "SimpleX name @alice.simplex not verified: the name proof was not signed by this address's owner"

testNameAddressChangedProof :: HasCallStack => TestParams -> IO ()
testNameAddressChangedProof = withAliceName $ \reg _ alice bob -> do
  connectBobByName "@alice.simplex" alice bob
  alice ##> "/da"
  alice <## "Your chat address is deleted - accepted contacts will remain connected."
  alice <## "To create a new chat address use /ad"
  bob <## "alice removed contact address"
  _ <- setAliceName reg alice
  bob <## "alice set new contact address, use /info alice to view"
  bob ##> "/_verify domain @2"
  bob <## "SimpleX name @alice.simplex verified"

testNameProofOtherChat :: HasCallStack => TestParams -> IO ()
testNameProofOtherChat = withAliceName $ \_reg _ alice bob -> do
  connectUsers alice bob
  proof <- storedNameProof bob
  proof `shouldNotBe` [Nothing]
  otherProof <- randomNameProof . PHChat . buildBytes $ encodeChatBinding CBDirect "other chat"
  withCCUser alice $ \user -> do
    ct <- getTestCCContact alice 2
    let p@Profile {contactDomain = claim_} = userProfileDirect user Nothing (Just ct) True
        p' = p {contactDomain = (\c -> c {proof = Just otherProof}) <$> claim_}
    runExceptT (sendDirectContactMessage user ct (XInfo p' Nothing)) `runReaderT` chatController alice
      >>= either (fail . show) (\_ -> pure ())
  alice #> "@bob hi"
  bob <# "alice> hi"
  storedNameProof bob `shouldReturn` proof

testMemberNameProof :: HasCallStack => TestParams -> IO ()
testMemberNameProof = withAliceName $ \_reg _ alice bob -> do
  connectUsers alice bob
  createGroup2' "team" alice (bob, GRAdmin) False
  alice ##> "/d bob"
  alice <## "bob: contact is deleted"
  bob <## "alice (Alice) deleted contact with you"
  proof <- storedNameProof bob
  proof `shouldNotBe` [Nothing]
  withCCUser alice $ \user -> do
    let cxt = storeCxt $ chatController alice
    (g@(GIK gInfo gks), members) <- withCCTransaction alice $ \db -> do
      g@(GIK gInfo _) <- runExceptT (getGroupInfoKeys db cxt user 1) >>= either (fail . show) pure
      members <- getGroupMembers db cxt user gInfo
      pure (g, members)
    Just ph <- pure $ groupPresHeader gInfo
    memberProof <- randomNameProof ph
    let p@Profile {contactDomain = claim_} = userProfileDirect user Nothing Nothing True
    Just claim <- pure claim_
    let p' = p {fullName = "Alice Smith", contactDomain = Just claim {proof = Just memberProof}}
    runExceptT (sendGroupMessage' user g members (XInfo p' (Just $ groupMemberKey gks))) `runReaderT` chatController alice
      >>= either (fail . show) (\_ -> pure ())
  bob <## "contact alice updated full name: Alice Smith"
  alice #> "#team hi"
  bob <# "#team alice> hi"
  storedNameProof bob `shouldReturn` proof

testNameProofsMigration :: HasCallStack => TestParams -> IO ()
testNameProofsMigration = withAliceName $ \_reg _ alice bob -> do
  connectUsers alice bob
  storedNameProof bob >>= (`shouldNotBe` [Nothing])
  Just (Migration _ up _) <- pure $ find (\(Migration n _ _) -> n == "20261230_name_proofs") migrations
  withCCTransaction bob $ \db -> void $ execSQL db up
  storedNameProof bob `shouldReturn` [Nothing]

storedNameProof :: TestCC -> IO [Maybe String]
storedNameProof cc = concat <$> withCCTransaction cc (\db -> DB.query_ db "SELECT contact_domain_proof FROM contact_profiles WHERE contact_domain IS NOT NULL")

testAddressSharingOffRemovesName :: HasCallStack => TestParams -> IO ()
testAddressSharingOffRemovesName ps = withSmpServerAndNames ps $ \reg ->
  testChat2 aliceProfile bobProfile (test reg) ps
  where
    aliceName = SimplexNameInfo NTContact (SimplexDomain TLDSimplex "alice" [])
    test reg alice bob = do
      mapM_ enableNamesRole [alice, bob]
      alice ##> "/ad"
      (shortLink, _) <- getContactLinks alice True
      registerName reg aliceName (contactNameRecord "alice.simplex" (T.pack shortLink))
      alice ##> "/_set domain 1 alice.simplex"
      alice <## "new contact address set"
      bob ##> "/c @alice.simplex"
      bob <## "alice: connection started"
      alice <## "bob (Bob) wants to connect to you!"
      alice <## "to accept: /ac bob"
      alice <## "to reject: /rc bob (the sender will NOT be notified)"
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob): contact is connected")
      alice ##> "/pa off"
      alice <## "contact address removed"
      bob <## "alice removed contact address"
      checkNoName bob
      alice ##> "/pa on"
      alice <## "new contact address set"
      bob <## "alice set new contact address, use /info alice to view"
      bob ##> "/i alice"
      bob <## "contact ID: 2"
      bob <## "receiving messages via: localhost"
      bob <## "sending messages via: localhost"
      _ <- getTermLine bob
      bob <## "you've shared main profile with this contact"
      bob <## "connection not verified, use /code command to see security code"
      bob <## "quantum resistant end-to-end encryption"
      _ <- getTermLine bob
      pure ()

testAddressDeleteRemovesName :: HasCallStack => TestParams -> IO ()
testAddressDeleteRemovesName ps = withSmpServerAndNames ps $ \reg ->
  testChat2 aliceProfile bobProfile (test reg) ps
  where
    aliceName = SimplexNameInfo NTContact (SimplexDomain TLDSimplex "alice" [])
    test reg alice bob = do
      mapM_ enableNamesRole [alice, bob]
      alice ##> "/ad"
      (shortLink, _) <- getContactLinks alice True
      registerName reg aliceName (contactNameRecord "alice.simplex" (T.pack shortLink))
      alice ##> "/_set domain 1 alice.simplex"
      alice <## "new contact address set"
      bob ##> "/c @alice.simplex"
      bob <## "alice: connection started"
      alice <## "bob (Bob) wants to connect to you!"
      alice <## "to accept: /ac bob"
      alice <## "to reject: /rc bob (the sender will NOT be notified)"
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob): contact is connected")
      alice ##> "/da"
      alice <## "Your chat address is deleted - accepted contacts will remain connected."
      alice <## "To create a new chat address use /ad"
      bob <## "alice removed contact address"
      checkNoName bob

checkNoName :: HasCallStack => TestCC -> IO ()
checkNoName bob = do
  bob ##> "/i alice"
  bob <## "contact ID: 2"
  bob <## "receiving messages via: localhost"
  bob <## "sending messages via: localhost"
  bob <## "you've shared main profile with this contact"
  bob <## "connection not verified, use /code command to see security code"
  bob <## "quantum resistant end-to-end encryption"
  _ <- getTermLine bob
  pure ()

testConnectByNameNotClaimed :: HasCallStack => TestParams -> IO ()
testConnectByNameNotClaimed ps = withSmpServerAndNames ps $ \reg ->
  testChat2 aliceProfile bobProfile (test reg) ps
  where
    aliceName = SimplexNameInfo NTContact (SimplexDomain TLDSimplex "alice" [])
    test reg alice bob = do
      mapM_ enableNamesRole [alice, bob]
      alice ##> "/ad"
      (shortLink, _) <- getContactLinks alice True
      registerName reg aliceName (contactNameRecord "alice.simplex" (T.pack shortLink))
      bob ##> "/c @alice.simplex"
      bob <## "SimpleX name alice.simplex is not included in the connection link's profile"

testConnectByNameKnownContactNotClaimed :: HasCallStack => TestParams -> IO ()
testConnectByNameKnownContactNotClaimed ps = withSmpServerAndNames ps $ \reg ->
  testChat2 aliceProfile bobProfile (test reg) ps
  where
    aliceName = SimplexNameInfo NTContact (SimplexDomain TLDSimplex "alice" [])
    test reg alice bob = do
      mapM_ enableNamesRole [alice, bob]
      alice ##> "/ad"
      (shortLink, _) <- getContactLinks alice True
      bob ##> ("/c " <> shortLink)
      bob <## "connection request sent!"
      alice <## "bob (Bob) wants to connect to you!"
      alice <## "to accept: /ac bob"
      alice <## "to reject: /rc bob (the sender will NOT be notified)"
      alice ##> "/ac bob"
      alice <## "bob (Bob): accepting contact request, you can send messages to contact"
      concurrently_
        (bob <## "alice (Alice): contact is connected")
        (alice <## "bob (Bob): contact is connected")
      registerName reg aliceName (contactNameRecord "alice.simplex" (T.pack shortLink))
      bob ##> "/c @alice.simplex"
      bob <## "SimpleX name alice.simplex is not included in the connection link's profile"

testConnectByNameNotFound :: HasCallStack => TestParams -> IO ()
testConnectByNameNotFound ps = withSmpServerAndNames ps $ \_reg ->
  testChat2 aliceProfile bobProfile test ps
  where
    test _alice bob = do
      enableNamesRole bob
      bob ##> "/c @nobody.simplex"
      bob <## "SimpleX name nobody.simplex is available: $20 for 2 years"
      nameFixture "error-available" bob "@nobody.simplex"

testSetNameNotOwnAddress :: HasCallStack => TestParams -> IO ()
testSetNameNotOwnAddress ps = withSmpServerAndNames ps $ \reg ->
  testChat2 aliceProfile bobProfile (test reg) ps
  where
    aliceName = SimplexNameInfo NTContact (SimplexDomain TLDSimplex "alice" [])
    test reg alice bob = do
      mapM_ enableNamesRole [alice, bob]
      bob ##> "/ad"
      (bobShortLink, _) <- getContactLinks bob True
      registerName reg aliceName (contactNameRecord "alice.simplex" (T.pack bobShortLink))
      alice ##> "/ad"
      _ <- getContactLinks alice True
      alice ##> "/_set domain 1 alice.simplex"
      alice <## "SimpleX name alice.simplex has no valid connection link"

-- a self-claimed name is never auto-verified from link data: the claim is not proof of ownership
testChannelDomainLinkJoinUnverified :: HasCallStack => TestParams -> IO ()
testChannelDomainLinkJoinUnverified ps = withSmpServerAndNames ps $ \reg ->
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps relayTestOpts "cath" cathProfile $ \cath ->
      withNewTestChat ps "bob" bobProfile $ \bob -> do
        mapM_ enableNamesRole [alice, cath, bob]
        (shortLink, fullLink) <- prepareChannel1Relay "team" alice cath
        registerName reg teamName (channelNameRecord "team.simplex" (T.pack shortLink))
        alice ##> "/public group access #team domain=team.simplex"
        alice <## "updated public group access: domain=team.simplex"
        cath <## "alice updated group #team: (signed)"
        cath <## "updated public group access: domain=team.simplex"
        memberJoinChannel "team" [cath] [alice] shortLink fullLink bob
        -- a link-data refresh must not mark the self-claimed name verified
        bob ##> ("/_connect plan 1 " <> shortLink <> " resolve=allGroups")
        bob <## "group link: known group #team"
        bob <## "use #team <message> to send messages" -- no "SimpleX name" line: status stays unknown
        bob ##> "/_connect plan 1 #team.simplex"
        knownGroupPlan "team" "team" bob
        bob ##> "/_connect plan 1 #team.simplex resolve=never"
        knownGroupPlan "team" "team" bob
  where
    teamName = SimplexNameInfo NTPublicGroup (SimplexDomain TLDSimplex "team" [])

testChannelDomainVerify :: HasCallStack => TestParams -> IO ()
testChannelDomainVerify ps = withSmpServerAndNames ps $ \reg ->
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps relayTestOpts "cath" cathProfile $ \cath ->
      withNewTestChat ps "bob" bobProfile $ \bob -> do
        mapM_ enableNamesRole [alice, cath, bob]
        (shortLink, fullLink) <- prepareChannel1Relay "team" alice cath
        registerName reg teamName (channelNameRecord "team.simplex" (T.pack shortLink))
        alice ##> "/public group access #team domain=team.simplex"
        alice <## "updated public group access: domain=team.simplex"
        cath <## "alice updated group #team: (signed)"
        cath <## "updated public group access: domain=team.simplex"
        -- setting the name resolved it, so the owner's channel is verified
        alice ##> "/_verify domain #1"
        alice <## "SimpleX name #team verified"
        memberJoinChannel "team" [cath] [alice] shortLink fullLink bob
        waitRosterApplied bob
        waitQueuedLinkUpdates alice
        settleTeamJoin alice cath bob
        bob ##> "/_verify domain #1"
        bob <## "SimpleX name #team verified"
        -- the name is re-pointed to a different link: verification fails
        registerName reg teamName (channelNameRecord "team.simplex" "https://simplex.chat/other")
        bob ##> "/_verify domain #1"
        bob <## "SimpleX name #team not verified: the name does not resolve to this channel"
        -- a link-data refresh keeps the failed status, not overwritten with verified
        bob ##> ("/_connect plan 1 " <> shortLink <> " resolve=allGroups")
        bob <## "group link: known group #team"
        bob <## "SimpleX name: #team (verification failed)"
        bob <## "use #team <message> to send messages"
        apiFixture "names/plan-known-failed" bob [(shortLink, "TEAM_LINK")] FixtureRequests {frMarkdown = [shortLink], frUris = [], frCommands = ["/_connect plan 1 " <> shortLink]}
  where
    teamName = SimplexNameInfo NTPublicGroup (SimplexDomain TLDSimplex "team" [])

testChannelDomainVerifyChannelLink :: HasCallStack => TestParams -> IO ()
testChannelDomainVerifyChannelLink = withChannelChats $ \reg alice cath bob -> do
  shortLink <- joinVerifiedTeam reg alice cath bob
  let profileLink = otherLink shortLink
  registerName reg teamSimplexName (channelNameRecord "team.simplex" (T.pack profileLink))
  forM_ [alice, bob] $ \cc -> do
    withCCTransaction cc $ \db -> DB.execute db "UPDATE group_profiles SET group_link = ?" [DB.Binary $ B.pack profileLink]
    cc ##> "/_verify domain #1"
    cc <## "SimpleX name #team not verified: the name does not resolve to this channel"
  registerName reg team2Name (channelNameRecord "team2.simplex" (T.pack profileLink))
  alice ##> "/public group access #team domain=team2.simplex"
  alice <## "SimpleX name team2.simplex has no valid connection link"
  where
    team2Name = SimplexNameInfo NTPublicGroup (SimplexDomain TLDSimplex "team2" [])

testConnectByChannelName :: HasCallStack => TestParams -> IO ()
testConnectByChannelName ps = withSmpServerAndNames ps $ \reg ->
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps relayTestOpts "cath" cathProfile $ \cath ->
      withNewTestChat ps "bob" bobProfile $ \bob -> do
        mapM_ enableNamesRole [alice, cath, bob]
        (shortLink, _) <- prepareChannel1Relay "team" alice cath
        registerName reg teamName (channelNameRecord "team.simplex" (T.pack shortLink))
        alice ##> "/public group access #team domain=team.simplex"
        alice <## "updated public group access: domain=team.simplex"
        cath <## "alice updated group #team: (signed)"
        cath <## "updated public group access: domain=team.simplex"
        bob ##> "/c #team.simplex"
        bob <## "#team: connection started"
        concurrentlyN_
          [ bob
              <### [ "#team: joining the group (connecting to relay cath)...",
                     "#team: you joined the group (connected to relay cath)"
                   ]
          , do
              cath <## "bob (Bob): accepting request to join group #team..."
              cath <## "#team: bob joined the group"
          , alice <### [EndsWith "introduced bob (Bob) in the channel"]
          ]
        bob ##> ("/_connect plan 1 " <> shortLink)
        bob <## "group link: known group #team"
        bob <## "SimpleX name: #team (verified)"
        bob <## "use #team <message> to send messages"
  where
    teamName = SimplexNameInfo NTPublicGroup (SimplexDomain TLDSimplex "team" [])

testPrepareChannelWithName :: HasCallStack => TestParams -> IO ()
testPrepareChannelWithName ps = withSmpServerAndNames ps $ \reg ->
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps relayTestOpts "cath" cathProfile $ \cath ->
      withNewTestChat ps "bob" bobProfile $ \bob -> do
        mapM_ enableNamesRole [alice, cath, bob]
        (shortLink, fullLink) <- prepareChannel1Relay "team" alice cath
        registerName reg teamName (channelNameRecord "team.simplex" (T.pack shortLink))
        alice ##> "/public group access #team domain=team.simplex"
        alice <## "updated public group access: domain=team.simplex"
        cath <## "alice updated group #team: (signed)"
        cath <## "updated public group access: domain=team.simplex"
        bob ##> ("/_connect plan 1 " <> shortLink)
        bob <## "group link: ok to connect via relays"
        groupSLinkData <- getTermLine bob
        bob ##> ("/_prepare group 1 " <> fullLink <> " " <> shortLink <> " direct=off domain=team.simplex " <> groupSLinkData)
        bob <## "#team: group is prepared"
        bob ##> ("/_connect plan 1 " <> shortLink)
        bob <## "group link: known prepared group #team"
        bob <## "SimpleX name: #team (verified)"
  where
    teamName = SimplexNameInfo NTPublicGroup (SimplexDomain TLDSimplex "team" [])

testLinkDataNameProofs :: HasCallStack => TestParams -> IO ()
testLinkDataNameProofs = withChannelChats $ \reg alice cath bob -> do
  (channelLink, channelFullLink) <- prepareChannel1Relay "team" alice cath
  alice ##> "/ad"
  (contactLink, contactFullLink) <- getContactLinks alice True
  registerName reg teamSimplexName (contactAndChannelNameRecord "team.simplex" (T.pack contactLink) (T.pack channelLink))
  setChannelDomain alice cath "alice" "team" "team.simplex"
  alice ##> "/_set domain 1 team.simplex"
  alice <## "new contact address set"
  bob ##> ("/_connect plan 1 " <> contactLink)
  bob <## "contact address: ok to connect"
  contactSLinkData <- addNameProof "team.simplex" =<< getTermLine bob
  bob ##> ("/_prepare contact 1 " <> contactFullLink <> " " <> contactLink <> " " <> contactSLinkData)
  bob <## "alice: contact is prepared"
  bob ##> ("/_connect plan 1 " <> contactLink)
  bob <## "contact address: known prepared contact alice"
  bob ##> ("/_connect plan 1 " <> channelLink)
  bob <## "group link: ok to connect via relays"
  groupSLinkData <- addNameProof "team.simplex" =<< getTermLine bob
  bob ##> ("/_prepare group 1 " <> channelFullLink <> " " <> channelLink <> " direct=off " <> groupSLinkData)
  bob <## "#team: group is prepared"
  bob ##> ("/_connect plan 1 " <> channelLink)
  bob <## "group link: known prepared group #team"
  withCCTransaction bob (\db -> DB.query_ db "SELECT contact_domain_proof FROM contact_profiles WHERE contact_domain IS NOT NULL")
    `shouldReturn` [[Nothing :: Maybe String]]
  withCCTransaction bob (\db -> DB.query_ db "SELECT group_domain_proof FROM group_profiles WHERE group_domain IS NOT NULL")
    `shouldReturn` [[Nothing :: Maybe String]]

-- The bare name "team.simplex" resolves to both a channel and a direct contact. The channel is tried
-- first and succeeds (bob has joined #team), so it is the primary (planSimplexName); otherSimplexName
-- is the direct contact @team.simplex, shown as "You can also connect to @team.simplex in direct chat".
testConnectByNameChannelAndContact :: HasCallStack => TestParams -> IO ()
testConnectByNameChannelAndContact ps = withSmpServerAndNames ps $ \reg ->
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps relayTestOpts "cath" cathProfile $ \cath ->
      withNewTestChat ps "bob" bobProfile $ \bob -> do
        mapM_ enableNamesRole [alice, cath, bob]
        (channelLink, _) <- prepareChannel1Relay "team" alice cath
        alice ##> "/ad"
        (contactLink, _) <- getContactLinks alice True
        registerName reg teamName (contactAndChannelNameRecord "team.simplex" (T.pack contactLink) (T.pack channelLink))
        alice ##> "/public group access #team domain=team.simplex"
        alice <## "updated public group access: domain=team.simplex"
        cath <## "alice updated group #team: (signed)"
        cath <## "updated public group access: domain=team.simplex"
        alice ##> "/_set domain 1 team.simplex"
        alice <## "new contact address set"
        alice ##> "/_connect plan 1 team.simplex"
        alice <## "group link: own link for group #team"
        alice <## "You can also connect to @team.simplex in direct chat"
        bob ##> "/_connect plan 1 team.simplex"
        bob <## "group link: ok to connect via relays"
        _ <- getTermLine bob
        bob <## "You can also connect to @team.simplex in direct chat"
        bob ##> "/c #team.simplex"
        bob <## "#team: connection started"
        concurrentlyN_
          [ bob
              <### [ "#team: joining the group (connecting to relay cath)...",
                     "#team: you joined the group (connected to relay cath)"
                   ]
          , do
              cath <## "bob (Bob): accepting request to join group #team..."
              cath <## "#team: bob joined the group"
          , alice <### [EndsWith "introduced bob (Bob) in the channel"]
          ]
        bob ##> "/_connect plan 1 team.simplex"
        bob <## "group link: known group #team"
        bob <## "SimpleX name: #team (verified)"
        bob <## "use #team <message> to send messages"
        bob <## "You can also connect to @team.simplex in direct chat"
        bob ##> "/_connect plan 1 #team.simplex"
        knownGroupPlan "team" "team" bob
        registerName reg teamName (contactNameRecord "team.simplex" (T.pack contactLink))
        bob ##> "/_connect plan 1 team.simplex"
        bob <## "contact address: ok to connect"
        _ <- getTermLine bob
        bob ##> "/_connect plan 1 #team.simplex resolve=never"
        knownGroupPlan "team" "team" bob
  where
    teamName = SimplexNameInfo NTPublicGroup (SimplexDomain TLDSimplex "team" [])

-- The bare name "acme.simplex" resolves to both a channel and a direct contact. The channel is tried
-- first but its group profile does not claim the domain, so the channel side of the plan fails; the
-- plan falls back to the direct contact as primary (planSimplexName) while otherSimplexName is the
-- channel #acme, shown as "You can also join channel #acme". The channel link is a real, fetchable
-- #acme channel, so the failure is the faithful "channel does not claim this domain" case, not a broken link.
testConnectByNameContactAndChannel :: HasCallStack => TestParams -> IO ()
testConnectByNameContactAndChannel ps = withSmpServerAndNames ps $ \reg ->
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps relayTestOpts "cath" cathProfile $ \cath ->
      withNewTestChat ps "bob" bobProfile $ \bob -> do
        mapM_ enableNamesRole [alice, cath, bob]
        (channelLink, _) <- prepareChannel1Relay "acme" alice cath
        alice ##> "/ad"
        (contactLink, _) <- getContactLinks alice True
        registerName reg acmeName (contactAndChannelNameRecord "acme.simplex" (T.pack $ otherLink contactLink) (T.pack channelLink))
        bob ##> "/_connect plan 1 acme.simplex"
        bob <## "SimpleX name acme.simplex is not included in the connection link's profile"
        registerName reg acmeName (contactAndChannelNameRecord "acme.simplex" (T.pack contactLink) (T.pack channelLink))
        alice ##> "/_set domain 1 acme.simplex"
        alice <## "new contact address set"
        bob ##> "/_connect plan 1 acme.simplex"
        bob <## "contact address: ok to connect"
        _ <- getTermLine bob -- contact short link data (JSON, printed in test view)
        bob <## "You can also join channel #acme"
        alice ##> "/_connect plan 1 acme.simplex"
        alice <## "contact address: own address"
        alice <## "You can also join channel #acme"
  where
    acmeName = SimplexNameInfo NTContact (SimplexDomain TLDSimplex "acme" [])

testConnectByNameBusinessAndChannel :: HasCallStack => TestParams -> IO ()
testConnectByNameBusinessAndChannel ps = withSmpServerAndNames ps $ \reg ->
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps relayTestOpts "cath" cathProfile $ \cath ->
      withNewTestChat ps "bob" bobProfile $ \bob -> do
        mapM_ enableNamesRole [alice, cath, bob]
        (channelLink, _) <- prepareChannel1Relay "biz" alice cath
        alice ##> "/ad"
        (contactLink, fullLink) <- getContactLinks alice True
        registerName reg bizName (contactAndChannelNameRecord "biz.simplex" (T.pack contactLink) (T.pack channelLink))
        alice ##> "/auto_accept on business"
        alice <## "auto_accept on, business"
        alice ##> "/_set domain 1 biz.simplex"
        alice <## "new contact address set"
        bob ##> "/_connect plan 1 biz.simplex"
        bob <## "business address: ok to connect"
        contactSLinkData <- getTermLine bob -- contact short link data (JSON, printed in test view)
        bob <## "You can also join channel #biz"
        -- preparing the business by name saves its domain on the group, so it is then found by local name search
        bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> contactLink <> " domain=biz.simplex " <> contactSLinkData)
        bob <## "#alice: group is prepared"
        -- host changes its profile so the handshake's group-profile write fires; it must not wipe the saved domain
        alice ##> "/p alice Alice Biz"
        alice <## "user bio changed to Alice Biz (your 0 contacts are notified)"
        bob ##> "/_connect plan 1 @biz.simplex resolve=never"
        bob <## "business address: known prepared business #alice"
        bob ##> "/_connect group #1"
        bob <## "#alice: connection started"
        alice <## "#bob (Bob): accepting business address request..."
        bob <## "#alice: joining the group..."
        alice <## "#bob: bob_1 joined the group"
        bob <## "#alice: you joined the group"
        -- after fully connecting, the business must still be found by local name search
        bob ##> "/_connect plan 1 @biz.simplex resolve=never"
        bob <## "business address: known business #alice"
        bob <## "use #alice <message> to send messages"
        registerExpiredName reg bizName (contactAndChannelNameRecord "biz.simplex" (T.pack contactLink) (T.pack channelLink))
        bob ##> "/_connect plan 1 @biz.simplex"
        bob <## "business address: known business #alice"
        bob <## "use #alice <message> to send messages"
        bob <##. "SimpleX name biz.simplex expired on "
        -- the business's verified domain survives the handshake and is shown in group info
        bob ##> "/i #alice"
        bob <## "group ID: 1"
        bob <## "current members: 2"
        bob <## "SimpleX name: @biz.simplex (verified)"
  where
    bizName = SimplexNameInfo NTContact (SimplexDomain TLDSimplex "biz" [])

aliceSimplexName :: SimplexNameInfo
aliceSimplexName = SimplexNameInfo NTContact (SimplexDomain TLDSimplex "alice" [])

withAliceName :: HasCallStack => (NameRegistry -> (String, String) -> TestCC -> TestCC -> IO ()) -> TestParams -> IO ()
withAliceName test ps = withSmpServerAndNames ps $ \reg ->
  testChat2 aliceProfile bobProfile (setup reg) ps
  where
    setup reg alice bob = do
      mapM_ enableNamesRole [alice, bob]
      links <- setAliceName reg alice
      test reg links alice bob

setAliceName :: HasCallStack => NameRegistry -> TestCC -> IO (String, String)
setAliceName reg alice = do
  alice ##> "/ad"
  links@(shortLink, _) <- getContactLinks alice True
  registerName reg aliceSimplexName (aliceRecord shortLink)
  alice ##> "/_set domain 1 alice.simplex"
  alice <## "new contact address set"
  pure links

aliceRecord :: String -> NameRecord
aliceRecord = contactNameRecord "alice.simplex" . T.pack

knownAlicePlan :: HasCallStack => TestCC -> IO ()
knownAlicePlan = knownContactPlan "alice" "alice.simplex"

knownContactPlan :: HasCallStack => String -> String -> TestCC -> IO ()
knownContactPlan c name cc = do
  cc <## ("contact address: known contact " <> c)
  cc <## ("SimpleX name: @" <> name <> " (verified)")
  cc <## ("use @" <> c <> " <message> to send messages")

withKnownAliceName :: HasCallStack => (NameRegistry -> TestCC -> TestCC -> TestCC -> IO ()) -> TestParams -> IO ()
withKnownAliceName test ps = withSmpServerAndNames ps $ \reg ->
  testChat3 aliceProfile bobProfile cathProfile (setup reg) ps
  where
    setup reg alice bob cath = do
      mapM_ enableNamesRole [alice, bob, cath]
      _ <- setAliceName reg alice
      connectBobByName "@alice.simplex" alice bob
      test reg alice bob cath

connectBobByName :: HasCallStack => String -> TestCC -> TestCC -> IO ()
connectBobByName name alice bob = do
  bob ##> ("/c " <> name)
  bob <## "alice: connection started"
  alice <## "bob (Bob) wants to connect to you!"
  alice <## "to accept: /ac bob"
  alice <## "to reject: /rc bob (the sender will NOT be notified)"
  alice ##> "/ac bob"
  alice <## "bob (Bob): accepting contact request, you can send messages to contact"
  concurrently_
    (bob <## "alice (Alice): contact is connected")
    (alice <## "bob (Bob): contact is connected")

testPrepareNameNotClaimed :: HasCallStack => TestParams -> IO ()
testPrepareNameNotClaimed = withAliceName $ \_reg (shortLink, fullLink) _alice bob -> do
  bob ##> ("/_connect plan 1 " <> shortLink)
  bob <## "contact address: ok to connect"
  contactSLinkData <- getTermLine bob
  bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " domain=bob.simplex " <> contactSLinkData)
  bob <## "alice: contact is prepared"
  bob ##> "/_connect plan 1 @alice.simplex resolve=never"
  bob <## "no matching chat found, name resolution is disabled"

testPrepareNameChangeUser :: HasCallStack => TestParams -> IO ()
testPrepareNameChangeUser = withAliceName $ \_reg (shortLink, fullLink) alice bob -> do
  connectBobByName "@alice.simplex" alice bob
  bob ##> "/create user robert"
  showActiveUser bob "robert"
  bob ##> ("/_connect plan 2 " <> shortLink)
  bob <## "contact address: ok to connect"
  contactSLinkData <- getTermLine bob
  bob ##> ("/_prepare contact 2 " <> fullLink <> " " <> shortLink <> " domain=alice.simplex " <> contactSLinkData)
  bob <## "alice: contact is prepared"
  bob ##> "/_set contact user @5 1"
  bob <## "contact alice changed from user robert to user bob, new local name: alice_1"
  bob ##> "/user bob"
  showActiveUser bob "bob (Bob)"
  bob ##> "/_connect plan 1 @alice.simplex resolve=never"
  bob <## "contact address: known prepared contact alice_1"
  bob <## "SimpleX name: @alice.simplex (verified)"
  bob ##> "/i alice"
  bob <## "contact ID: 2"
  bob <## "receiving messages via: localhost"
  bob <## "sending messages via: localhost"
  _ <- getTermLine bob
  bob <## "SimpleX name: @alice.simplex (moved)"
  bob <## "you've shared main profile with this contact"
  bob <## "connection not verified, use /code command to see security code"
  bob <## "quantum resistant end-to-end encryption"
  _ <- getTermLine bob
  pure ()

testPlanNameReservedOther :: HasCallStack => TestParams -> IO ()
testPlanNameReservedOther = withAliceName $ \reg _r _alice bob -> do
  registerReservedName reg acmeName NRRTrademark
  bob ##> "/_connect plan 1 acme.simplex"
  bob <## "SimpleX name acme.simplex is not registered"
  nameFixture "error-not-registered" bob "acme.simplex"
  where
    acmeName = SimplexNameInfo NTContact (SimplexDomain TLDSimplex "acme" [])

testPlanNameNoValidLink :: HasCallStack => TestParams -> IO ()
testPlanNameNoValidLink = withAliceName $ \reg _r _alice bob -> do
  registerName reg boogalooName (channelNameRecord "boogaloo.simplex" "simplex:/c#AQIDBAUGBwgBAgMEBQYHCAECAwQFBgcIAQIDBAUGBwg?h=smp.simplex.im&p=5223&c=1234-w")
  bob ##> "/_connect plan 1 @boogaloo.simplex"
  bob <## "SimpleX name boogaloo.simplex has no valid connection link"
  where
    boogalooName = SimplexNameInfo NTContact (SimplexDomain TLDSimplex "boogaloo" [])

testPlanKnownNameAvailable :: HasCallStack => TestParams -> IO ()
testPlanKnownNameAvailable = withAliceName $ \reg _r alice bob -> do
  connectBobByName "@alice.simplex" alice bob
  unregisterName reg aliceSimplexName
  bob ##> "/_connect plan 1 @alice.simplex"
  knownAlicePlan bob
  bob <## "SimpleX name alice.simplex is no longer registered, available: $20 for 2 years"
  apiFixture "names/plan-known-available" bob [] FixtureRequests {frMarkdown = ["@alice.simplex"], frUris = [nameHowToUri], frCommands = ["/_connect plan 1 @alice.simplex"]}

testPlanKnownNameReserved :: HasCallStack => TestParams -> IO ()
testPlanKnownNameReserved = withAliceName $ \reg _r alice bob -> do
  connectBobByName "@alice.simplex" alice bob
  registerName reg aliceSimplexName (emptyRecord "alice.simplex")
  bob ##> "/_connect plan 1 @alice.simplex"
  knownAlicePlan bob
  alice ##> "/_connect plan 1 @alice.simplex"
  alice <## "contact address: own address"
  registerExpiredName reg aliceSimplexName (emptyRecord "alice.simplex")
  bob ##> "/_connect plan 1 @alice.simplex"
  knownAlicePlan bob
  bob <##. "SimpleX name alice.simplex expired on "
  registerReservedName reg aliceSimplexName NRRTrademark
  bob ##> "/_connect plan 1 @alice.simplex"
  knownAlicePlan bob
  alice ##> "/_connect plan 1 @alice.simplex"
  alice <## "contact address: own address"
  registerReservedName reg aliceSimplexName NRRCommunity
  bob ##> "/_connect plan 1 @alice.simplex"
  knownAlicePlan bob
  bob <## "SimpleX name alice.simplex is reserved for community"
  apiFixture "names/plan-known-reserved" bob [] FixtureRequests {frMarkdown = ["@alice.simplex", simplexTeamUri], frUris = [], frCommands = ["/_connect plan 1 @alice.simplex"]}
  alice ##> "/_connect plan 1 @alice.simplex"
  alice <## "contact address: own address"
  alice <## "SimpleX name alice.simplex is reserved for community"

testPlanKnownNameResolverFailed :: HasCallStack => TestParams -> IO ()
testPlanKnownNameResolverFailed = withAliceName $ \reg _r alice bob -> do
  connectBobByName "@alice.simplex" alice bob
  failNameResolution reg aliceSimplexName
  bob ##> "/_connect plan 1 @alice.simplex"
  knownAlicePlan bob
  bob ##> "/_connect plan 1 alice.simplex"
  knownAlicePlan bob
  alice ##> "/_connect plan 1 @alice.simplex"
  alice <## "contact address: own address"

testPlanKnownNameStale :: HasCallStack => TestParams -> IO ()
testPlanKnownNameStale = withAliceName $ \reg (shortLink, _) alice bob -> do
  connectBobByName "@alice.simplex" alice bob
  registerExpiredName reg aliceSimplexName (aliceRecord shortLink)
  bob ##> "/_connect plan 1 @alice.simplex"
  knownAlicePlan bob
  bob <##. "SimpleX name alice.simplex expired on "
  nameFixture "plan-known-expired" bob "@alice.simplex"
  registerExpiredName' reg aliceSimplexName Nothing (aliceRecord shortLink)
  bob ##> "/_connect plan 1 @alice.simplex"
  knownAlicePlan bob
  bob <##. "SimpleX name alice.simplex expired on "
  nameFixture "plan-known-expired-no-grace" bob "@alice.simplex"
  registerName reg aliceSimplexName (aliceRecord shortLink)
  bob ##> "/_connect plan 1 @alice.simplex"
  knownAlicePlan bob
  nameFixture "plan-known" bob "@alice.simplex"
  apiFixture "names/plan-known-link" bob [] FixtureRequests {frMarkdown = nameLinks, frUris = [], frCommands = map ("/_connect plan 1 " <>) nameLinks}
  where
    nameLinks = ["simplex:/name@alice.simplex", "simplex:name@alice.simplex"]

testPlanNameResolvedEveryCall :: HasCallStack => TestParams -> IO ()
testPlanNameResolvedEveryCall = withAliceName $ \reg (shortLink, _) _alice bob -> do
  bob ##> "/_connect plan 1 @alice.simplex"
  bob <## "contact address: ok to connect"
  _ <- getTermLine bob
  bob ##> "/_connect plan 1 alice.simplex"
  bob <## "contact address: ok to connect"
  _ <- getTermLine bob
  registerExpiredName reg aliceSimplexName (aliceRecord shortLink)
  bob ##> "/_connect plan 1 @alice.simplex"
  bob <##. "SimpleX name alice.simplex expired on "

testPlanOwnNameExpired :: HasCallStack => TestParams -> IO ()
testPlanOwnNameExpired = withAliceName $ \reg (shortLink, _) alice _bob -> do
  registerExpiredName reg aliceSimplexName (aliceRecord shortLink)
  alice ##> "/_connect plan 1 @alice.simplex"
  alice <## "contact address: own address"
  alice <##. "your SimpleX name alice.simplex expired on "
  apiFixture "names/plan-own-expired" alice [] FixtureRequests {frMarkdown = ["@alice.simplex"], frUris = [nameHowToUri], frCommands = ["/_connect plan 1 @alice.simplex"]}
  registerExpiredName' reg aliceSimplexName Nothing (aliceRecord shortLink)
  alice ##> "/_connect plan 1 @alice.simplex"
  alice <## "contact address: own address"
  alice <##. "your SimpleX name alice.simplex expired on "
  nameFixture "plan-own-expired-no-grace" alice "@alice.simplex"

testPlanOwnNameAvailable :: HasCallStack => TestParams -> IO ()
testPlanOwnNameAvailable = withAliceName $ \reg _r alice _bob -> do
  unregisterName reg aliceSimplexName
  alice ##> "/_connect plan 1 @alice.simplex"
  alice <## "contact address: own address"
  alice <## "your SimpleX name alice.simplex is no longer registered, available: $20 for 2 years"
  apiFixture "names/plan-own-available" alice [] FixtureRequests {frMarkdown = ["@alice.simplex"], frUris = [nameHowToUri], frCommands = ["/_connect plan 1 @alice.simplex"]}

testPlanNameResolveNever :: HasCallStack => TestParams -> IO ()
testPlanNameResolveNever = withAliceName $ \reg _r alice bob -> do
  connectBobByName "@alice.simplex" alice bob
  unregisterName reg aliceSimplexName
  bob ##> "/_connect plan 1 alice.simplex resolve=never"
  knownAlicePlan bob
  alice ##> "/_connect plan 1 @alice.simplex resolve=never"
  alice <## "contact address: own address"
  bob ##> "/_connect plan 1 @nobody.simplex resolve=never"
  bob <## "no matching chat found, name resolution is disabled"
  bob ##> "/_connect plan 1 nobody.simplex resolve=never"
  bob <## "no matching chat found, name resolution is disabled"

testPlanKnownNameAddressChanged :: HasCallStack => TestParams -> IO ()
testPlanKnownNameAddressChanged = withKnownAliceName $ \reg alice bob cath -> do
  cath ##> "/ad"
  (cathLink, _) <- getContactLinks cath True
  registerName reg aliceSimplexName (contactNameRecord "alice.simplex" (T.pack cathLink))
  bob ##> "/_connect plan 1 @alice.simplex"
  knownAlicePlan bob
  alice ##> "/_connect plan 1 @alice.simplex"
  alice <## "contact address: own address"
  cath ##> "/_set domain 1 alice.simplex"
  cath <## "new contact address set"
  alice ##> "/_connect plan 1 @alice.simplex"
  alice <## "contact address: ok to connect"
  _ <- getTermLine alice
  (alice </)
  bob ##> "/_connect plan 1 @alice.simplex"
  bob <## "contact address: ok to connect"
  _ <- getTermLine bob
  bob <## "known contact @alice"
  nameFixture "plan-known-moved" bob "@alice.simplex"
  bob ##> "/_connect plan 1 @alice.simplex resolve=never"
  knownAlicePlan bob
  bob ##> "/c @alice.simplex"
  bob <## "cath: connection started"
  cath <## "bob (Bob) wants to connect to you!"
  cath <## "to accept: /ac bob"
  cath <## "to reject: /rc bob (the sender will NOT be notified)"

testPlanKnownNameNewChatOpened :: HasCallStack => TestParams -> IO ()
testPlanKnownNameNewChatOpened = withKnownAliceName $ \reg _alice bob cath -> do
  (cathLink, cathFullLink) <- setAliceName reg cath
  bob ##> "/_connect plan 1 @alice.simplex"
  bob <## "contact address: ok to connect"
  contactSLinkData <- getTermLine bob
  bob <## "known contact @alice"
  bob ##> ("/_prepare contact 1 " <> cathFullLink <> " " <> cathLink <> " domain=alice.simplex " <> contactSLinkData)
  bob <## "cath: contact is prepared"
  bob ##> "/_connect plan 1 @alice.simplex resolve=never"
  bob <## "contact address: known prepared contact cath"
  bob <## "SimpleX name: @alice.simplex (verified)"

testPlanKnownNameMovedToKnownChat :: HasCallStack => TestParams -> IO ()
testPlanKnownNameMovedToKnownChat = withKnownAliceName $ \reg alice bob cath -> do
  (cathLink, _) <- setAliceName reg cath
  bob ##> ("/c " <> cathLink)
  cath <#? bob
  cath ##> "/ac bob"
  cath <## "bob (Bob): accepting contact request, you can send messages to contact"
  concurrently_
    (bob <## "cath (Catherine): contact is connected")
    (cath <## "bob (Bob): contact is connected")
  waitConnectedContactsSettled bob
  bob ##> "/_connect plan 1 @alice.simplex"
  knownContactPlan "cath" "alice.simplex" bob
  bob <## "known contact @alice"
  nameFixture "plan-moved-known" bob "@alice.simplex"
  alice ##> ("/c " <> cathLink)
  cath <#? alice
  cath ##> "/ac alice"
  cath <## "alice (Alice): accepting contact request, you can send messages to contact"
  concurrently_
    (alice <## "cath (Catherine): contact is connected")
    (cath <## "alice (Alice): contact is connected")
  alice ##> "/_connect plan 1 @alice.simplex"
  knownContactPlan "cath" "alice.simplex" alice
  (alice </)

testPlanKnownNameMovedToBusinessChat :: HasCallStack => TestParams -> IO ()
testPlanKnownNameMovedToBusinessChat = withKnownAliceName $ \reg _alice bob cath -> do
  (cathLink, cathFullLink) <- setAliceName reg cath
  cath ##> "/auto_accept on business"
  cath <## "auto_accept on, business"
  bob ##> ("/_connect plan 1 " <> cathLink)
  bob <## "business address: ok to connect"
  contactSLinkData <- getTermLine bob
  bob ##> ("/_prepare contact 1 " <> cathFullLink <> " " <> cathLink <> " " <> contactSLinkData)
  bob <## "#cath: group is prepared"
  bob ##> "/_connect group #1"
  bob <## "#cath: connection started"
  cath <## "#bob (Bob): accepting business address request..."
  cath <## "#bob: bob_1 joined the group"
  bob <## "#cath: joining the group..."
  bob <## "#cath: you joined the group"
  bob ##> "/_connect plan 1 @alice.simplex"
  bob <## "business address: known business #cath"
  bob <## "use #cath <message> to send messages"
  bob <## "known contact @alice"
  nameFixture "plan-moved-business" bob "@alice.simplex"
  nameMovedFixture "event-name-moved" bob ["alice"] ["cath"]
  bob ##> "/_connect plan 1 @alice.simplex resolve=never"
  bob <## "business address: known business #cath"
  bob <## "use #cath <message> to send messages"

testPlanNameResolverFailed :: HasCallStack => TestParams -> IO ()
testPlanNameResolverFailed = withAliceName $ \reg _r _alice bob -> do
  failNameResolution reg brokenName
  bob ##> "/_connect plan 1 broken.simplex"
  bob .<## "smpErr = NAME {nameErr = RESOLVER {resolverErr = \"HTTP 500\"}}}"
  where
    brokenName = SimplexNameInfo NTContact (SimplexDomain TLDSimplex "broken" [])

testPlanKnownNameLinkFailed :: HasCallStack => TestParams -> IO ()
testPlanKnownNameLinkFailed = withKnownAliceName $ \reg alice bob cath -> do
  _ <- setAliceName reg cath
  cath ##> "/da"
  cath <## "Your chat address is deleted - accepted contacts will remain connected."
  cath <## "To create a new chat address use /ad"
  (withCCAgentTransaction cath $ \db -> DB.query_ db "SELECT count(1) FROM connections" :: IO [[Int]]) `shouldEventuallyReturn` [[0]]
  bob ##> "/_connect plan 1 @alice.simplex"
  knownAlicePlan bob
  alice ##> "/_connect plan 1 @alice.simplex"
  alice <## "contact address: own address"
  cath ##> "/_connect plan 1 @alice.simplex"
  cath <## "error: connection authorization failed - this could happen if connection was deleted, secured with different credentials, or due to a bug - please re-create the connection"

testPlanChannelNameMoved :: HasCallStack => TestParams -> IO ()
testPlanChannelNameMoved = withChannelChats $ \reg alice cath bob -> do
  shortLink <- joinVerifiedTeam reg alice cath bob
  bob ##> "/_connect plan 1 #team.simplex resolve=never"
  knownGroupPlan "team" "team" bob
  registerExpiredName reg teamSimplexName (channelNameRecord "team.simplex" (T.pack shortLink))
  alice ##> "/_connect plan 1 #team.simplex"
  alice <## "group link: own link for group #team"
  alice <##. "your SimpleX name team.simplex expired on "
  apiFixture "names/plan-own-channel-expired" alice [] FixtureRequests {frMarkdown = ["#team.simplex"], frUris = [nameHowToUri], frCommands = ["/_connect plan 1 #team.simplex"]}
  (shortLink2, fullLink2) <- prepareChannel' 2 "teamv2" alice cath
  registerName reg teamSimplexName (channelNameRecord "team.simplex" (T.pack shortLink2))
  setChannelDomain alice cath "alice_1" "teamv2" "team.simplex"
  bob ##> "/_connect plan 1 #team.simplex"
  bob <## "group link: ok to connect via relays"
  _ <- getTermLine bob
  bob <## "known channel #team"
  apiFixture "names/plan-channel-moved" bob [] FixtureRequests {frMarkdown = ["#team.simplex"], frUris = [], frCommands = ["/_connect plan 1 #team.simplex"]}
  memberJoinChannel' "teamv2" 2 1 1 1 [cath] [alice] shortLink2 fullLink2 bob
  bob ##> "/_verify domain #2"
  bob <## "SimpleX name #team verified"
  bob ##> "/_connect plan 1 #team.simplex resolve=never"
  knownGroupPlan "teamv2" "team" bob
  alice ##> "/_connect plan 1 #team.simplex resolve=never"
  alice <## "group link: own link for group #teamv2"
  apiFixture "names/plan-old-channel" bob [(shortLink, "TEAM_LINK")] FixtureRequests {frMarkdown = [shortLink], frUris = [], frCommands = ["/_connect plan 1 " <> shortLink]}

testPlanChannelNameMovedNoRelays :: HasCallStack => TestParams -> IO ()
testPlanChannelNameMovedNoRelays = withChannelChats $ \reg alice cath bob -> do
  _ <- joinVerifiedTeam reg alice cath bob
  (shortLink2, _) <- prepareChannel' 2 "team2" alice cath
  registerName reg teamSimplexName (channelNameRecord "team.simplex" (T.pack shortLink2))
  setChannelDomain alice cath "alice_1" "team2" "team.simplex"
  cath ##> "/leave #team2"
  cath <## "#team2: you left the group (future invitations will be rejected)"
  cath <## "use /group allow #team2 to allow future invitations"
  cath <## "use /d #team2 to delete the group (also clears the rejection)"
  alice <## "#team2: cath_1 left the group (signed)"
  waitQueuedLinkUpdates alice
  bob ##> ("/_connect plan 1 " <> shortLink2)
  bob <## "group link: channel has no active relays, please try to join later"
  bob ##> "/_connect plan 1 #team.simplex"
  bob <## "group link: channel has no active relays, please try to join later"
  bob <## "known channel #team"

testPlanNameChannelNoRelays :: HasCallStack => TestParams -> IO ()
testPlanNameChannelNoRelays = withChannelChats $ \reg alice cath bob -> do
  (channelLink, _) <- prepareChannel1Relay "team" alice cath
  alice ##> "/ad"
  (contactLink, _) <- getContactLinks alice True
  registerName reg teamSimplexName (contactAndChannelNameRecord "team.simplex" (T.pack contactLink) (T.pack channelLink))
  cath ##> "/leave #team"
  cath <## "#team: you left the group (future invitations will be rejected)"
  cath <## "use /group allow #team to allow future invitations"
  cath <## "use /d #team to delete the group (also clears the rejection)"
  alice <## "#team: cath left the group (signed)"
  waitQueuedLinkUpdates alice
  bob ##> "/_connect plan 1 #team.simplex"
  bob <## "SimpleX name team.simplex is not included in the connection link's profile"
  bob ##> "/_connect plan 1 team.simplex"
  bob <## "SimpleX name team.simplex is not included in the connection link's profile"
  alice ##> "/public group access #team domain=team.simplex"
  alice <## "updated public group access: domain=team.simplex"
  waitQueuedLinkUpdates alice
  bob ##> "/_connect plan 1 #team.simplex"
  bob <## "group link: channel has no active relays, please try to join later"
  bob ##> "/_connect plan 1 team.simplex"
  bob <## "group link: channel has no active relays, please try to join later"
  bob <## "You can also connect to @team.simplex in direct chat"
  apiFixture "names/plan-channel-no-relays" bob [] FixtureRequests {frMarkdown = ["team.simplex", "@team.simplex"], frUris = [], frCommands = ["/_connect plan 1 team.simplex", "/_connect plan 1 @team.simplex"]}
  alice ##> "/_set domain 1 team.simplex"
  alice <## "new contact address set"
  bob ##> "/_connect plan 1 @team.simplex"
  bob <## "contact address: ok to connect"
  _ <- getTermLine bob
  bob ##> "/_connect plan 1 @nobody.simplex resolve=never"
  bob <## "no matching chat found, name resolution is disabled"

testPlanChannelNameNotice :: HasCallStack => TestParams -> IO ()
testPlanChannelNameNotice = withChannelChats $ \reg alice cath bob -> do
  (shortLink, fullLink) <- prepareChannel1Relay "team" alice cath
  alice ##> "/ad"
  (contactLink, _) <- getContactLinks alice True
  registerName reg teamSimplexName (contactAndChannelNameRecord "team.simplex" (T.pack contactLink) (T.pack shortLink))
  setChannelDomain alice cath "alice" "team" "team.simplex"
  alice ##> "/_set domain 1 team.simplex"
  alice <## "new contact address set"
  memberJoinChannel "team" [cath] [alice] shortLink fullLink bob
  alice ##> "/rm #team bob notice={\"ttl\":86400}"
  alice <## "#team: you removed bob from the group (signed)"
  cath <## "#team: alice removed bob from the group (signed)"
  linkNoticesCount bob `shouldEventuallyReturn` 1
  bob <// 50000
  leaveDeleteGroup bob "team"
  bob ##> "/_connect plan 1 team.simplex"
  bob <##. "group link: blocked until "
  bob <## "You can also connect to @team.simplex in direct chat"
  apiFixture "names/plan-channel-notice" bob [] FixtureRequests {frMarkdown = ["team.simplex", "@team.simplex"], frUris = [], frCommands = ["/_connect plan 1 team.simplex", "/_connect plan 1 @team.simplex"]}

testPlanNameLinkKeyHash :: HasCallStack => TestParams -> IO ()
testPlanNameLinkKeyHash = withTeamChats $ \reg contactLink channelLink _alice bob -> do
  registerName reg teamSimplexName (contactAndChannelNameRecord "team.simplex" (T.pack contactLink <> "?c=LcJUMfVhwD8yxjAiSaDzzGF3-kLG4Uh0Fl_ZIjrRwjI") (T.pack channelLink))
  bob ##> "/_connect plan 1 team.simplex"
  knownGroupPlan "team" "team" bob
  bob <## "You can also connect to @team.simplex in direct chat"
  bob ##> "/_connect plan 1 #team.simplex resolve=never"
  knownGroupPlan "team" "team" bob
  bob ##> "/_connect plan 1 @team.simplex"
  knownContactPlan "alice" "team.simplex" bob
  (bob </)

testPlanNameLinkServer :: HasCallStack => TestParams -> IO ()
testPlanNameLinkServer ps = flip withTeamChats ps $ \reg contactLink channelLink _alice bob -> do
  let withPort l = T.pack $ l <> "?p=" <> smpTestPort ps <> "&c=LcJUMfVhwD8yxjAiSaDzzGF3-kLG4Uh0Fl_ZIjrRwjI"
  registerName reg teamSimplexName (contactAndChannelNameRecord "team.simplex" (withPort contactLink) (withPort channelLink))
  bob ##> "/_connect plan 1 @team.simplex"
  knownContactPlan "alice" "team.simplex" bob
  (bob </)
  bob ##> "/_connect plan 1 #team.simplex"
  knownGroupPlan "team" "team" bob
  (bob </)

testPlanLocalChats :: HasCallStack => TestParams -> IO ()
testPlanLocalChats = withTeamChats $ \reg contactLink channelLink alice bob -> do
  apiFixture "names/search-team" bob [] FixtureRequests {frMarkdown = ["", "team.simplex"], frUris = [], frCommands = ["/_connect plan 1 @team.simplex resolve=never", "/_connect plan 1 #team.simplex resolve=never"]}
  apiFixture "names/plan-own-channel" alice [] FixtureRequests {frMarkdown = ["#team.simplex"], frUris = [], frCommands = ["/_connect plan 1 #team.simplex"]}
  bob ##> "/_connect plan 1 team.simplex resolve=never"
  knownGroupPlan "team" "team" bob
  bob ##> "/_connect plan 1 #team.simplex resolve=never"
  knownGroupPlan "team" "team" bob
  bob ##> "/_connect plan 1 @team.simplex resolve=never"
  knownContactPlan "alice" "team.simplex" bob
  bob ##> "/_connect plan 1 team.simplex"
  knownGroupPlan "team" "team" bob
  bob <## "You can also connect to @team.simplex in direct chat"
  bob ##> "/_connect plan 1 @team.simplex"
  knownContactPlan "alice" "team.simplex" bob
  registerExpiredName reg teamSimplexName (contactAndChannelNameRecord "team.simplex" (T.pack contactLink) (T.pack channelLink))
  bob ##> "/_connect plan 1 team.simplex"
  knownGroupPlan "team" "team" bob
  bob <##. "SimpleX name team.simplex expired on "
  bob ##> "/_connect plan 1 team.simplex resolve=never"
  knownGroupPlan "team" "team" bob
  alice ##> "/_connect plan 1 team.simplex resolve=never"
  alice <## "group link: own link for group #team"
  alice ##> "/_connect plan 1 @team.simplex resolve=never"
  alice <## "contact address: own address"

otherLink :: String -> String
otherLink l = case break (== '#') l of
  (pre, '#' : c : rest) -> pre <> "#" <> [if c == 'A' then 'B' else 'A'] <> rest
  _ -> error "no link key"

addNameProof :: String -> String -> IO String
addNameProof claimedName linkData = do
  nameProof <- randomNameProof $ PHTest ""
  let claim = "{\"domain\":\"" <> T.pack claimedName <> "\""
  pure . T.unpack $ T.replace (claim <> "}") (claim <> ",\"proof\":" <> encodeJSON nameProof <> "}") (T.pack linkData)

randomNameProof :: ProofPresHeader -> IO SimplexDomainProof
randomNameProof ph = do
  (_, pk) <- atomically . C.generateKeyPair =<< C.newRandom
  pure SimplexDomainProof {linkOwnerId = Nothing, presHeader = ph, signature = C.sign' pk ""}

teamSimplexName :: SimplexNameInfo
teamSimplexName = SimplexNameInfo NTPublicGroup (SimplexDomain TLDSimplex "team" [])

setChannelDomain :: HasCallStack => TestCC -> TestCC -> String -> String -> String -> IO ()
setChannelDomain owner relay ownerName g domain = do
  owner ##> ("/public group access #" <> g <> " domain=" <> domain)
  owner <## ("updated public group access: domain=" <> domain)
  relay <## (ownerName <> " updated group #" <> g <> ": (signed)")
  relay <## ("updated public group access: domain=" <> domain)

joinVerifiedTeam :: HasCallStack => NameRegistry -> TestCC -> TestCC -> TestCC -> IO String
joinVerifiedTeam reg alice cath bob = do
  (shortLink, fullLink) <- prepareChannel1Relay "team" alice cath
  registerName reg teamSimplexName (channelNameRecord "team.simplex" (T.pack shortLink))
  setChannelDomain alice cath "alice" "team" "team.simplex"
  memberJoinChannel "team" [cath] [alice] shortLink fullLink bob
  waitRosterApplied bob
  waitQueuedLinkUpdates alice
  settleTeamJoin alice cath bob
  bob ##> "/_verify domain #1"
  bob <## "SimpleX name #team verified"
  pure shortLink

settleTeamJoin :: HasCallStack => TestCC -> TestCC -> TestCC -> IO ()
settleTeamJoin alice cath bob = do
  alice #> "#team hi"
  cath <# "#team> hi"
  bob <# "#team> hi [>>]"
  waitQueuedLinkUpdates alice

knownGroupPlan :: HasCallStack => String -> String -> TestCC -> IO ()
knownGroupPlan g name cc = do
  cc <## ("group link: known group #" <> g)
  cc <## ("SimpleX name: #" <> name <> " (verified)")
  cc <## ("use #" <> g <> " <message> to send messages")

testPlanNameOtherKindMoved :: HasCallStack => TestParams -> IO ()
testPlanNameOtherKindMoved = withTeamChats $ \reg _contactLink channelLink alice bob -> do
  bob ##> "/_connect plan 1 @team.simplex"
  knownContactPlan "alice" "team.simplex" bob
  alice ##> "/create user alisa"
  showActiveUser alice "alisa"
  alice ##> "/ad"
  (contactLink2, _) <- getContactLinks alice True
  registerName reg teamSimplexName (contactAndChannelNameRecord "team.simplex" (T.pack contactLink2) (T.pack channelLink))
  alice ##> "/_set domain 2 team.simplex"
  alice <## "new contact address set"
  bob ##> "/_connect plan 1 team.simplex"
  knownGroupPlan "team" "team" bob
  bob <## "You can also connect to @team.simplex in direct chat"
  apiFixture "names/plan-other-kind" bob [] FixtureRequests {frMarkdown = ["team.simplex", "@team.simplex"], frUris = [], frCommands = ["/_connect plan 1 team.simplex", "/_connect plan 1 @team.simplex"]}
  bob ##> "/_connect plan 1 @team.simplex"
  bob <## "contact address: ok to connect"
  _ <- getTermLine bob
  bob <## "known contact @alice"

testPlanNameOtherKindBusiness :: HasCallStack => TestParams -> IO ()
testPlanNameOtherKindBusiness = withChannelChats $ \reg alice cath bob -> do
  (channelLink, _) <- prepareChannel1Relay "biz" alice cath
  alice ##> "/ad"
  (contactLink, fullLink) <- getContactLinks alice True
  registerName reg bizName (contactAndChannelNameRecord "biz.simplex" (T.pack contactLink) (T.pack channelLink))
  alice ##> "/auto_accept on business"
  alice <## "auto_accept on, business"
  setChannelDomain alice cath "alice" "biz" "biz.simplex"
  alice ##> "/_set domain 1 biz.simplex"
  alice <## "new contact address set"
  bob ##> "/_connect plan 1 @biz.simplex"
  bob <## "business address: ok to connect"
  contactSLinkData <- getTermLine bob
  bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> contactLink <> " domain=biz.simplex " <> contactSLinkData)
  bob <## "#alice: group is prepared"
  bob ##> "/_connect group #1"
  bob <## "#alice: connection started"
  alice <## "#bob (Bob): accepting business address request..."
  bob <## "#alice: joining the group..."
  alice <## "#bob: bob_1 joined the group"
  bob <## "#alice: you joined the group"
  joinChannelByName "biz" alice cath bob
  bob ##> "/_connect plan 1 biz.simplex resolve=never"
  knownGroupPlan "biz" "biz" bob
  bob ##> "/_connect plan 1 biz.simplex"
  knownGroupPlan "biz" "biz" bob
  bob <## "You can also connect to @biz.simplex in direct chat"
  where
    bizName = SimplexNameInfo NTPublicGroup (SimplexDomain TLDSimplex "biz" [])

withChannelChats :: HasCallStack => (NameRegistry -> TestCC -> TestCC -> TestCC -> IO ()) -> TestParams -> IO ()
withChannelChats test ps = withSmpServerAndNames ps $ \reg ->
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatOpts ps relayTestOpts "cath" cathProfile $ \cath ->
      withNewTestChat ps "bob" bobProfile $ \bob -> do
        mapM_ enableNamesRole [alice, cath, bob]
        test reg alice cath bob

joinChannelByName :: HasCallStack => String -> TestCC -> TestCC -> TestCC -> IO ()
joinChannelByName g alice cath bob = do
  bob ##> ("/c #" <> g <> ".simplex")
  bob <## ("#" <> g <> ": connection started")
  concurrentlyN_
    [ bob <### [ConsoleString ("#" <> g <> ": joining the group (connecting to relay cath)..."), ConsoleString ("#" <> g <> ": you joined the group (connected to relay cath)")],
      do
        cath <## ("bob (Bob): accepting request to join group #" <> g <> "...")
        cath <## ("#" <> g <> ": bob joined the group"),
      alice <### [EndsWith "(Bob) in the channel"]
    ]
  waitRosterApplied bob
  waitQueuedLinkUpdates alice

withTeamChats :: HasCallStack => (NameRegistry -> String -> String -> TestCC -> TestCC -> IO ()) -> TestParams -> IO ()
withTeamChats test = withChannelChats $ \reg alice cath bob -> do
  (channelLink, _) <- prepareChannel1Relay "team" alice cath
  alice ##> "/ad"
  (contactLink, _) <- getContactLinks alice True
  registerName reg teamSimplexName (contactAndChannelNameRecord "team.simplex" (T.pack contactLink) (T.pack channelLink))
  setChannelDomain alice cath "alice" "team" "team.simplex"
  alice ##> "/_set domain 1 team.simplex"
  alice <## "new contact address set"
  connectBobByName "@team.simplex" alice bob
  joinChannelByName "team" alice cath bob
  settleTeamJoin alice cath bob
  test reg contactLink channelLink alice bob

testNameRecordOrWarning :: IO ()
testNameRecordOrWarning = do
  recordOrWarning (registered Nothing Nothing record) `shouldBe` Right record
  recordOrWarning (registered (Just 1100) Nothing record) `shouldBe` Right record
  recordOrWarning (NRRegistered Nothing Nothing (Just NRRCommunity) record) `shouldBe` Right record
  recordOrWarning (registered (Just 900) (Just 2000) record) `shouldBe` Left (NWExpired (utc 900) (Just $ utc 2000))
  recordOrWarning (registered (Just 900) Nothing record) `shouldBe` Left (NWExpired (utc 900) Nothing)
  recordOrWarning (registered (Just 800) (Just 900) record) `shouldBe` Left (NWExpired (utc 800) Nothing)
  recordOrWarning (NRAvailable (pricing 5 M.empty) Nothing) `shouldBe` Left (NWAvailable $ NamePrice (USDCents 2000) 2)
  recordOrWarning (NRAvailable (pricing 3 (M.fromList [(5, USDCents 5000)])) Nothing) `shouldBe` Left (NWAvailable $ NamePrice (USDCents 10000) 2)
  recordOrWarning (NRAvailable (pricing 6 M.empty) Nothing) `shouldBe` Left NWNotRegistered
  recordOrWarning (NRReserved NRRCommunity) `shouldBe` Left NWReservedForCommunity
  recordOrWarning (NRReserved NRRTrademark) `shouldBe` Left NWNotRegistered
  where
    recordOrWarning = nameRecordOrWarning (RoundedSystemTime 1000) (SimplexDomain TLDSimplex "alice" [])
    registered expires graceUntil = NRRegistered (RoundedSystemTime <$> expires) (RoundedSystemTime <$> graceUntil) Nothing
    pricing minLabelLength registrationPrices = NamePricing {registrationPrices, basePrice = USDCents 1000, minLabelLength}
    record = contactNameRecord "alice.simplex" "https://smp4.simplex.im/a#lXUjJW5vHYQzoLYgmi8GbxkGP41_kjefFvBrdwg-0Ok"

utc :: Int64 -> UTCTime
utc = roundedToUTCTime . RoundedSystemTime

nameHowToUri :: String
nameHowToUri = "https://simplex.domains"

simplexTeamUri :: String
simplexTeamUri = "simplex:/a#lrdvu2d8A1GumSmoKb2krQmtKhWXq-tyGpHuM7aMwsw?h=smp6.simplex.im"
