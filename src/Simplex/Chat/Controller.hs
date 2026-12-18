{-# LANGUAGE CPP #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -fno-warn-implicit-lift #-}

module Simplex.Chat.Controller where

import Control.Concurrent (ThreadId)
import Control.Concurrent.Async (Async)
import Control.Exception (Exception)
import qualified Control.Exception as E
import Control.Monad (forM_, unless)
import Control.Monad.Except
import Control.Monad.IO.Unlift
import Control.Monad.Reader
import Crypto.Random (ChaChaDRG)
import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.:?))
import qualified Data.Aeson as J
import qualified Data.Aeson.TH as JQ
import qualified Data.Aeson.Types as JT
import qualified Data.Attoparsec.ByteString.Char8 as A
import Data.Bifunctor (first)
import Data.ByteArray (ScrubbedBytes)
import qualified Data.ByteArray as BA
import Data.ByteString.Char8 (ByteString)
import qualified Data.ByteString.Char8 as B
import Data.Char (ord)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.String
import Data.Text (Text)
import Data.Text.Encoding (decodeLatin1)
import Data.Time (NominalDiffTime, UTCTime)
import Data.Time.Clock.System (SystemTime (..), systemToUTCTime)
import Data.Version (showVersion)
import Data.Word (Word16)
import Language.Haskell.TH (Exp, Q, runIO)
import Network.Socket (HostName)
import Numeric.Natural
import qualified Paths_simplex_chat as SC
import Simplex.Chat.AppSettings
import Simplex.Chat.Call
import Simplex.Chat.Delivery
import Simplex.Chat.Messages
import Simplex.Chat.Messages.CIContent
import Simplex.Chat.Operators
import Simplex.Chat.Protocol
import Simplex.Chat.Remote.AppVersion
import Simplex.Chat.Remote.Types
import Simplex.Chat.Stats (PresentedServersSummary)
import Simplex.Chat.Store (AddressSettings, ChatLockEntity, GroupLinkInfo, StoreError (..), UserContactLink, UserMsgReceiptSettings (..))
import Simplex.Chat.Types
import Simplex.Chat.Types.Preferences
import Simplex.Chat.Types.Shared
import Simplex.Chat.Types.UITheme
import Simplex.Chat.Util (liftIOEither)
import Simplex.Chat.Window (ChatKey (ChatKey), Dirty, Frame, Touched (TAll), UIVersion (..), WindowId, WindowState, aChatChats, aInfoChats, contactChats, entityChats, groupChats, hostChats, itemChats, itemUpdateChats, markDirty, newItemsChats, pccChats, profileChats, reactionChats, requestChats, touchChats, touchProfile)
import Simplex.FileTransfer.Description (FileDescriptionURI)
import Simplex.Messaging.Server.Information (ServerPublicInfo)
import Simplex.Messaging.Agent (AgentClient, DatabaseDiff, SubscriptionsInfo)
import Simplex.Messaging.Agent.Client (AgentLocks, AgentQueuesInfo (..), AgentWorkersDetails (..), AgentWorkersSummary (..), ProtocolTestFailure, SMPServerSubs, ServerQueueInfo, UserNetworkInfo)
import Simplex.Messaging.Agent.Env.SQLite (AgentConfig, NetworkConfig, ServerCfg, Worker)
import Simplex.Messaging.Agent.Lock
import Simplex.Messaging.Agent.RetryInterval (RetryInterval (..))
import Simplex.Messaging.Agent.Protocol
import Simplex.Messaging.Agent.Store.Common (DBStore, IsolationLevel, withTransaction, withTransactionIsolation, withTransactionPriority)
import Simplex.Messaging.Agent.Store.Shared (MigrationConfirmation, UpMigration)
import Simplex.Messaging.Agent.Store.DB (SQLError)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Messaging.Client (HostMode (..), SMPProxyFallback (..), SMPProxyMode (..), SMPWebPortServers (..), SocksMode (..))
import qualified Simplex.Messaging.Crypto as C
import Simplex.Chat.Badges (BadgeCredential, FileSizeLimits, LocalBadge)
import Simplex.Chat.StoreService (StoreServiceErrorCode, StatementEntry)
import Simplex.Chat.Badges.Types (BadgeAlert (..), BadgeAlertKind, BadgeIssueFailure, BadgeState (..), OpenStorePurchase (..), StoreReceiptOrigin, SubscriptionState)
import Simplex.Chat.PaymentService (ServicePayment)
import Simplex.Messaging.Crypto.BBS (BBSPublicKey)
import Simplex.Messaging.Crypto.File (CryptoFile (..))
import qualified Simplex.Messaging.Crypto.File as CF
import Simplex.Messaging.Crypto.Ratchet (PQEncryption)
import Simplex.Messaging.Encoding.String
import Simplex.Messaging.Notifications.Protocol (DeviceToken (..), NtfTknStatus)
import Simplex.Messaging.Parsers (defaultJSON, dropPrefix, enumJSON, parseAll, parseString, sumTypeJSON)
import Simplex.Messaging.Protocol (AProtoServerWithAuth, AProtocolType (..), MsgId, NMsgMeta (..), NtfServer, ProtocolType (..), QueueId, SMPMsgMeta (..), SubscriptionMode (..), USDCents, XFTPServer)
import Simplex.Messaging.Session (SessionVar)
import Simplex.Messaging.TMap (TMap)
import Simplex.Messaging.Transport (TLS, TransportPeer (..), simplexMQVersion)
import Simplex.Messaging.Transport.Client (SocksProxyWithAuth, TransportHost)
import Simplex.Messaging.Util (AnyError (..), catchAllErrors, catchOwn', (<$$>))
import Simplex.RemoteControl.Client
import Simplex.RemoteControl.Invitation (RCSignedInvitation, RCVerifiedInvitation)
import Simplex.RemoteControl.Types
import System.IO (Handle)
import System.Mem.Weak (Weak)
import UnliftIO.STM
#if !defined(dbPostgres)
import qualified Database.SQLite.Simple as SQL
import Simplex.Messaging.Agent.Store.SQLite.DB (SlowQueryStats (..))
#endif

versionNumber :: String
versionNumber = showVersion SC.version

versionString :: String -> String
versionString ver = "SimpleX Chat v" <> ver

updateStr :: String
updateStr = "To update run: curl -o- https://raw.githubusercontent.com/simplex-chat/simplex-chat/master/install.sh | bash"

simplexmqCommitQ :: Q Exp
simplexmqCommitQ = do
  s <- either (const "") B.unpack . A.parseOnly commitHashP <$> runIO (B.readFile "./cabal.project")
  [|fromString s|]
  where
    commitHashP :: A.Parser ByteString
    commitHashP =
      A.manyTill' A.anyChar "location: https://github.com/simplex-chat/simplexmq.git"
        *> A.takeWhile (== ' ')
        *> A.endOfLine
        *> A.takeWhile (== ' ')
        *> "tag: "
        *> A.takeWhile (A.notInClass " \r\n")

coreVersionInfo :: String -> CoreVersionInfo
coreVersionInfo simplexmqCommit =
  CoreVersionInfo
    { version = versionNumber,
      simplexmqVersion = simplexMQVersion,
      simplexmqCommit
    }

data ChatConfig = ChatConfig
  { agentConfig :: AgentConfig,
    chatVRange :: VersionRangeChat,
    callVRange :: VersionRangeCall,
    -- issuer public keys by index: credentials and proofs name the key that signed them, for rotation
    badgePublicKeys :: Map Int BBSPublicKey,
    -- Nothing until the store service is deployed
    storeServiceAddress :: Maybe (ConnectTarget 'CMContact),
    -- the only clock badge code reads, so tests can shift it; production arithmetic is unchanged
    badgeCurrentTime :: IO UTCTime,
    -- how long a badge worker waits before repeating a renewal that failed for a passing reason
    badgeRetryInterval :: RetryInterval,
    -- attempts a store receipt gets in one turn before its next one waits for the stored schedule
    badgeConsecutiveRetries :: Int,
    -- set only by builds for a dev store service: allows /_badge request, sent off the shared schedule
    badgeDevRequests :: Bool,
    -- Local testing only: the badge worker treats a request as due this often, instead of near the
    -- credential's expiry, so a renewal can be watched without waiting weeks.
    badgeDevRequestInterval :: Maybe NominalDiffTime,
    confirmMigrations :: MigrationConfirmation,
    presetServers :: PresetServers,
    shortLinkPresetServers :: NonEmpty SMPServer,
    presetDomains :: [HostName],
    tbqSize :: Natural,
    maxChats :: Int,
    fileChunkSize :: Integer,
    xftpDescrPartSize :: Int,
    inlineFiles :: InlineFilesConfig,
    autoAcceptFileSize :: Integer,
    fileSizeLimits :: FileSizeLimits,
    showReactions :: Bool,
    showFullLinks :: Bool,
    showReceipts :: Bool,
    subscriptionEvents :: Bool,
    hostEvents :: Bool,
    logLevel :: ChatLogLevel,
    testView :: Bool,
    initialCleanupManagerDelay :: Int64,
    cleanupManagerInterval :: NominalDiffTime,
    cleanupManagerStepDelay :: Int64,
    linkNoticeEndTimeRounding :: NominalDiffTime,
    ciExpirationInterval :: Int64, -- microseconds
    callInvitationTTL :: NominalDiffTime,
    deliveryWorkerDelay :: Int64, -- microseconds
    deliveryBucketSize :: Int,
    webPreviewConfig :: Maybe WebPreviewConfig,
    channelSubscriberRole :: GroupMemberRole, -- TODO [relays] starting role should be communicated in protocol from owner to relays
    relayChecksInterval :: NominalDiffTime,
    relayInactiveTTL :: NominalDiffTime,
    relayRequestRetryInterval :: RetryInterval,
    relayRequestExpiry :: (Int, NominalDiffTime),
    highlyAvailable :: Bool,
    deviceNameForRemote :: Text,
    remoteCompression :: Bool,
    updateGroupLinksFromApp :: Bool,
    chatHooks :: ChatHooks
  }

data WebPreviewConfig = WebPreviewConfig
  { webDomain :: Text,
    webJsonDir :: FilePath,
    webCorsFile :: Maybe FilePath,
    webUpdateInterval :: Int, -- seconds
    webPreviewItemCount :: Int
  }

data PublishableGroup = PublishableGroup
  { pgFileName :: FilePath,
    pgCorsEntry :: Maybe (Text, CorsOrigin)
  }

data CorsOrigin = CorsAny | CorsOrigins [Text]
  deriving (Show)

data WebPreviewState = WebPreviewState
  { publishableGroupIds :: TVar (Map Int64 PublishableGroup),
    priorityRender :: TQueue Int64,
    filesToRemove :: TQueue FilePath,
    corsNeeded :: TVar Bool,
    routinePending :: TVar (Set Int64),
    wakeSignal :: TMVar (),
    webPreviewWorkerAsync :: TVar (Maybe (Async ()))
  }

newWebPreviewState :: IO WebPreviewState
newWebPreviewState = do
  publishableGroupIds <- newTVarIO mempty
  priorityRender <- newTQueueIO
  filesToRemove <- newTQueueIO
  corsNeeded <- newTVarIO False
  routinePending <- newTVarIO mempty
  wakeSignal <- newEmptyTMVarIO
  webPreviewWorkerAsync <- newTVarIO Nothing
  pure WebPreviewState {publishableGroupIds, priorityRender, filesToRemove, corsNeeded, routinePending, wakeSignal, webPreviewWorkerAsync}

-- | Builds the read-only context threaded through store functions from chat config.
-- The single construction point, so new store-wide config (e.g. server keys) is added in one place.
storeCxt :: ChatController -> StoreCxt
storeCxt ChatController {config = ChatConfig {chatVRange, badgePublicKeys}, random} = StoreCxt chatVRange badgePublicKeys random
{-# INLINE storeCxt #-}

data RandomAgentServers = RandomAgentServers
  { smpServers :: NonEmpty (ServerCfg 'PSMP),
    xftpServers :: NonEmpty (ServerCfg 'PXFTP)
  }
  deriving (Show)

-- The hooks can be used to extend or customize chat core in mobile or CLI clients.
data ChatHooks = ChatHooks
  { -- preStartHook can be used to verify some data,
    -- It is called before chat controller is started, unless the core is started in maintenance mode.
    preStartHook :: Maybe (ChatController -> IO ()),
    -- postStartHook can be used to update some data after start (e.g. commands in bot or group profiles),
    -- It is called after chat controller is started.
    postStartHook :: Maybe (ChatController -> IO ()),
    -- preCmdHook can be used to process or modify the commands before they are processed.
    -- This hook should be used to process CustomChatCommand.
    -- if this hook returns ChatResponse, the command processing will be skipped.
    preCmdHook :: Maybe (ChatController -> ChatCommand -> IO (Either (Either ChatError ChatResponse) ChatCommand)),
    -- eventHook can be used to additionally process or modify events,
    -- it is called before the event is sent to the user (or to the UI).
    eventHook :: Maybe (ChatController -> Either ChatError ChatEvent -> IO (Either ChatError ChatEvent)),
    -- acceptMember hook can be used to accept or reject member connecting via group link without API calls
    acceptMember :: Maybe (GroupInfo -> GroupLinkInfo -> Profile -> IO (Either GroupRejectionReason (GroupAcceptance, GroupMemberRole)))
  }

defaultChatHooks :: ChatHooks
defaultChatHooks = ChatHooks Nothing Nothing Nothing Nothing Nothing

data PresetServers = PresetServers
  { operators :: NonEmpty PresetOperator,
    ntf :: [NtfServer],
    netCfg :: NetworkConfig
  }
  deriving (Show)

data InlineFilesConfig = InlineFilesConfig
  { offerChunks :: Integer,
    sendChunks :: Integer,
    totalSendChunks :: Integer,
    receiveChunks :: Integer,
    receiveInstant :: Bool
  }

defaultInlineFilesConfig :: InlineFilesConfig
defaultInlineFilesConfig =
  InlineFilesConfig
    { offerChunks = 15, -- max when chunks are offered / received with the option - limited to 255 on the encoding level
      sendChunks = 6, -- max per file when chunks will be sent inline without acceptance
      totalSendChunks = 30, -- max per conversation when chunks will be sent inline without acceptance
      receiveChunks = 8, -- max when chunks are accepted
      receiveInstant = True -- allow receiving instant files, within receiveChunks limit
    }

data ChatDatabase = ChatDatabase {chatStore :: DBStore, agentStore :: DBStore}

-- | Signalling badgeWork wakes the worker from its own wait; a full var means it has work to do.
data BadgeWorker = BadgeWorker
  { badgeWorkerAsync :: Async (),
    badgeWork :: TMVar ()
  }

data ChatController = ChatController
  { currentUser :: TVar (Maybe User),
    randomPresetServers :: NonEmpty PresetOperator,
    randomAgentServers :: RandomAgentServers,
    currentRemoteHost :: TVar (Maybe RemoteHostId),
    firstTime :: Bool,
    smpAgent :: AgentClient,
    agentAsync :: TVar (Maybe (Async (), Maybe (Async ()))),
    chatStore :: DBStore,
    chatStoreChanged :: TVar Bool, -- if True, chat should be fully restarted
    random :: TVar ChaChaDRG,
    eventSeq :: TVar Int,
    inputQ :: TBQueue String,
    outputQ :: TBQueue (Maybe RemoteHostId, Either ChatError ChatEvent),
    subscriptionMode :: TVar SubscriptionMode,
    processServiceRequests :: TVar Bool,
    chatLock :: Lock,
    entityLocks :: TMap ChatLockEntity Lock,
    sndFiles :: TVar (Map Int64 Handle),
    rcvFiles :: TVar (Map Int64 Handle),
    currentCalls :: TMap ContactId Call,
    localDeviceName :: TVar Text,
    multicastSubscribers :: TMVar Int,
    remoteSessionSeq :: TVar Int,
    remoteHostSessions :: TMap RHKey (SessionSeq, RemoteHostSession), -- All the active remote hosts
    remoteHostsFolder :: TVar (Maybe FilePath), -- folder for remote hosts data
    remoteCtrlSession :: TVar (Maybe (SessionSeq, RemoteCtrlSession)), -- Supervisor process for hosted controllers
    config :: ChatConfig,
    filesFolder :: TVar (Maybe FilePath), -- path to files folder for mobile apps,
    deliveryTaskWorkers :: TMap DeliveryWorkerKey Worker,
    deliveryJobWorkers :: TMap DeliveryWorkerKey Worker,
    relayRequestWorkers :: TMap Int Worker, -- single global worker with key 1 is used to fit into existing worker management framework
    -- one badge worker per user: badge state is per profile, and one profile must not stall another
    badgeWorkers :: TMap UserId (SessionVar BadgeWorker),
    storeReceiptWorkers :: TMap UserId Worker,
    badgeSeq :: TVar Int,
    relayGroupLinkChecksAsync :: TVar (Maybe (Async ())),
    webPreviewState :: Maybe WebPreviewState,
    chatRelayTests :: TMap ConnId RelayTest,
    expireCIThreads :: TMap UserId (Maybe (Async ())),
    expireCIFlags :: TMap UserId Bool,
    cleanupManagerAsync :: TVar (Maybe (Async ())),
    chatActivated :: TVar Bool,
    timedItemThreads :: TMap (ChatRef, ChatItemId) (TVar (Maybe (Weak ThreadId))),
    showLiveItems :: TVar Bool,
    encryptLocalFiles :: TVar Bool,
    tempDirectory :: TVar (Maybe FilePath),
    assetsDirectory :: TVar (Maybe FilePath),
    logFilePath :: Maybe FilePath,
    contactMergeEnabled :: TVar Bool,
    windows :: TVar (Map WindowId Window),
    windowSeq :: TVar Int64,
    uiVersion :: TVar UIVersion
  }

data WindowSpec = WindowSpec
  { userId :: UserId,
    pendingConnections :: Bool,
    query :: ChatListQuery
  }
  deriving (Show)

data Window = Window
  { spec :: WindowSpec,
    range :: TVar Int,
    dirty :: TVar Dirty,
    windowState :: TVar WindowState,
    building :: TMVar ()
  }

data HelpSection = HSMain | HSFiles | HSGroups | HSContacts | HSMyAddress | HSIncognito | HSMarkdown | HSMessages | HSRemote | HSSettings | HSDatabase
  deriving (Show)

data ChatCommand
  = ShowActiveUser
  | CreateActiveUser {newUser :: NewUser}
  | ListUsers
  | APISetActiveUser {userId :: UserId, viewPwd :: Maybe UserPwd}
  | SetActiveUser UserName (Maybe UserPwd)
  | SetAllContactReceipts Bool
  | APISetUserContactReceipts UserId UserMsgReceiptSettings
  | SetUserContactReceipts UserMsgReceiptSettings
  | APISetUserGroupReceipts UserId UserMsgReceiptSettings
  | SetUserGroupReceipts UserMsgReceiptSettings
  | APISetUserAutoAcceptMemberContacts {userId :: UserId, onOff :: Bool}
  | SetUserAutoAcceptMemberContacts Bool
  | APISetUserAutoAcceptGroupInvitations {userId :: UserId, onOff :: Bool}
  | SetUserAutoAcceptGroupInvitations Bool
  | APIHideUser UserId UserPwd
  | APIUnhideUser UserId UserPwd
  | APIMuteUser UserId
  | APIUnmuteUser UserId
  | HideUser UserPwd
  | UnhideUser UserPwd
  | MuteUser
  | UnmuteUser
  | SetClientService UserId ContactName Bool
  | APIDeleteUser {userId :: UserId, delSMPQueues :: Bool, viewPwd :: Maybe UserPwd}
  | DeleteUser UserName Bool (Maybe UserPwd)
  | StartChat {mainApp :: Bool, enableSndFiles :: Bool, serviceRequests :: Bool} -- enableSndFiles has no effect when mainApp is True
  | CheckChatRunning
  | APIStopChat
  | APIActivateChat {restoreChat :: Bool}
  | APISuspendChat {suspendTimeout :: Int}
  | ShowConnectionsDiff Bool
  | ResubscribeAllConnections
  | SetTempFolder FilePath
  | SetFilesFolder FilePath
  | SetRemoteHostsFolder FilePath
  | APISetAppFilePaths AppFilePathsConfig
  | APISetEncryptLocalFiles Bool
  | SetContactMergeEnabled Bool
#if !defined(dbPostgres)
  | APIExportArchive ArchiveConfig
  | ExportArchive
  | APIImportArchive ArchiveConfig
  | APIDeleteStorage
  | APIStorageEncryption DBEncryptionConfig
  | TestStorageEncryption DBEncryptionKey
  | SlowSQLQueries
#endif
  | ExecChatStoreSQL Text
  | ExecAgentStoreSQL Text
  | APISaveAppSettings AppSettings
  | APIGetAppSettings (Maybe AppSettings)
  | APIGetChatTags UserId
  | APIGetChats {userId :: UserId, pendingConnections :: Bool, pagination :: Maybe PaginationByTime, query :: ChatListQuery}
  | APIOpenWindow WindowSpec Int
  | APISetWindowRange WindowId Int
  | APIGetFrame (NonEmpty WindowId)
  | APICloseWindow WindowId
  | APIGetChat {chatRef :: ChatRef, contentTag :: Maybe MsgContentTag, chatPagination :: ChatPagination, search :: Maybe Text}
  | APIGetChatContentTypes ChatRef
  | APIGetChatItems {chatPagination :: ChatPagination, search :: Maybe Text}
  | APIGetChatItemInfo {chatRef :: ChatRef, chatItemId :: ChatItemId}
  | APISendMessages {sendRef :: SendRef, liveMessage :: Bool, ttl :: Maybe Int, signMessages :: Bool, composedMessages :: NonEmpty ComposedMessage}
  | APICreateChatTag ChatTagData
  | APISetChatTags ChatRef (Maybe (NonEmpty ChatTagId))
  | APIDeleteChatTag ChatTagId
  | APIUpdateChatTag ChatTagId ChatTagData
  | APIReorderChatTags (NonEmpty ChatTagId)
  | APICreateChatItems {noteFolderId :: NoteFolderId, composedMessages :: NonEmpty ComposedMessage}
  | APIReportMessage {groupId :: GroupId, chatItemId :: ChatItemId, reportReason :: ReportReason, reportText :: Text}
  | ReportMessage {groupName :: GroupName, contactName_ :: Maybe ContactName, reportReason :: ReportReason, reportedMessage :: Text}
  | APIUpdateChatItem {chatRef :: ChatRef, chatItemId :: ChatItemId, liveMessage :: Bool, asNew :: Bool, updatedMessage :: UpdatedMessage}
  | APIDeleteChatItem {chatRef :: ChatRef, chatItemIds :: NonEmpty ChatItemId, deleteMode :: CIDeleteMode}
  | APIDeleteMemberChatItem {groupId :: GroupId, chatItemIds :: NonEmpty ChatItemId}
  | APIArchiveReceivedReports GroupId
  | APIDeleteReceivedReports GroupId (NonEmpty ChatItemId) CIDeleteMode
  | APIChatItemReaction {chatRef :: ChatRef, chatItemId :: ChatItemId, add :: Bool, reaction :: MsgReaction}
  | APIGetReactionMembers {userId :: UserId, groupId :: GroupId, chatItemId :: ChatItemId, reaction :: MsgReaction}
  | APIPlanForwardChatItems {fromChatRef :: ChatRef, chatItemIds :: NonEmpty ChatItemId}
  | APIForwardChatItems {toChatRef :: ChatRef, sendAsGroup :: ShowGroupAsSender, fromChatRef :: ChatRef, chatItemIds :: NonEmpty ChatItemId, ttl :: Maybe Int}
  | APIShareChatMsgContent {shareChatRef :: ChatRef, toSendRef :: SendRef}
  | APIShareMyAddress {toSendRef :: SendRef}
  | APIUserRead UserId
  | UserRead
  | APIChatRead {chatRef :: ChatRef}
  | APIChatItemsRead {chatRef :: ChatRef, chatItemIds :: NonEmpty ChatItemId}
  | APIChatUnread {chatRef :: ChatRef, unreadChat :: Bool}
  | APIDeleteChat {chatRef :: ChatRef, chatDeleteMode :: ChatDeleteMode, notice :: Maybe LinkNotice}
  | APIClearChat {chatRef :: ChatRef}
  | APIAcceptContact {incognito :: IncognitoEnabled, contactReqId :: Int64}
  | APIRejectContact {contactReqId :: Int64, notify :: Bool}
  | APISendServiceRequest {userId :: UserId, sendTarget :: ConnectTarget 'CMContact, requestTimeout :: Maybe NominalDiffTime, signKey :: Maybe (C.StoredPrivateKey 'C.Ed25519), request :: J.Object}
  | APISendServiceResponse {userId :: UserId, requestId :: AgentInvId, responseData :: J.Object}
  | APISendCallInvitation ContactId CallType
  | SendCallInvitation ContactName CallType
  | APIRejectCall ContactId
  | APISendCallOffer ContactId WebRTCCallOffer
  | APISendCallAnswer ContactId WebRTCSession
  | APISendCallExtraInfo ContactId WebRTCExtraInfo
  | APIEndCall ContactId
  | APIGetCallInvitations
  | APICallStatus ContactId WebRTCCallStatus
  | APIUpdateProfile {userId :: UserId, profile :: Profile}
  | APISetUserDomain {userId :: UserId, simplexDomain :: Maybe (StrJSON "SimplexDomain" SimplexDomain)}
  | APISetContactPrefs {contactId :: ContactId, preferences :: Preferences}
  | APISetContactAlias {contactId :: ContactId, localAlias :: LocalAlias}
  | APISetGroupAlias {groupId :: GroupId, localAlias :: LocalAlias}
  | APISetConnectionAlias {connectionId :: Int64, localAlias :: LocalAlias}
  | APISetUserUIThemes UserId (Maybe UIThemeEntityOverrides)
  | APISetChatUIThemes ChatRef (Maybe UIThemeEntityOverrides)
  | APISetGroupCustomData {groupId :: GroupId, customData :: Maybe CustomData}
  | APISetContactCustomData {contactId :: ContactId, customData :: Maybe CustomData}
  | APIGetNtfToken
  | APIRegisterToken DeviceToken NotificationsMode
  | APIVerifyToken DeviceToken C.CbNonce ByteString
  | APICheckToken DeviceToken
  | APIDeleteToken DeviceToken
  | APIGetNtfConns {nonce :: C.CbNonce, encNtfInfo :: ByteString}
  | APIGetConnNtfMessages (NonEmpty ConnMsgReq)
  | APIAddMember {groupId :: GroupId, contactId :: ContactId, memberRole :: GroupMemberRole}
  | APIAddMemberViaGroup {groupId :: GroupId, viaGroupId :: GroupId, groupMemberId :: GroupMemberId, memberRole :: GroupMemberRole}
  | APIJoinGroup {groupId :: GroupId, enableNtfs :: MsgFilter}
  | APIAcceptMember {groupId :: GroupId, groupMemberId :: GroupMemberId, memberRole :: GroupMemberRole}
  | APIDeleteMemberSupportChat GroupId GroupMemberId
  | APIMembersRole {groupId :: GroupId, groupMemberIds :: NonEmpty GroupMemberId, memberRole :: GroupMemberRole}
  | APIBlockMembersForAll {groupId :: GroupId, groupMemberIds :: NonEmpty GroupMemberId, blocked :: Bool}
  | APIRemoveMembers {groupId :: GroupId, groupMemberIds :: NonEmpty GroupMemberId, withMessages :: Bool, notice :: Maybe LinkNotice}
  | APILeaveGroup {groupId :: GroupId}
  | APIListMembers {groupId :: GroupId}
  | APIUpdateGroupProfile {groupId :: GroupId, groupProfile :: GroupProfile}
  | APISetPublicGroupAccess GroupId PublicGroupAccess
  | APICreateGroupLink {groupId :: GroupId, memberRole :: GroupMemberRole}
  | APIGroupLinkMemberRole {groupId :: GroupId, memberRole :: GroupMemberRole}
  | APIDeleteGroupLink {groupId :: GroupId}
  | APIGetGroupLink {groupId :: GroupId}
  | APIAddGroupShortLink GroupId
  | APICreateMemberContact {groupId :: GroupId, groupMemberId :: GroupMemberId}
  | APISendMemberContactInvitation {contactId :: ContactId, msgContent_ :: Maybe MsgContent}
  | APIAcceptMemberContact ContactId
  | GetUserProtoServers AProtocolType
  | SetUserProtoServers AProtocolType [AProtoServerWithAuth]
  | APITestProtoServer UserId AProtoServerWithAuth
  | TestProtoServer AProtoServerWithAuth
  | GetUserChatRelays
  | SetUserChatRelays [CLINewRelay]
  | APITestChatRelay UserId ShortLinkContact
  | TestChatRelay ShortLinkContact
  | APIAllowRelayGroup {groupId :: GroupId}
  | APIGetServerOperators
  | APISetServerOperators (NonEmpty ServerOperator)
  | SetServerOperators (NonEmpty ServerOperatorRoles)
  | APIGetUserServers {userId :: UserId}
  | APISetUserServers UserId (NonEmpty UpdatedUserOperatorServers)
  | APIValidateServers UserId [UpdatedUserOperatorServers] -- response is CRUserServersValidation
  | APIGetUsageConditions
  | APISetConditionsNotified Int64
  | APIAcceptConditions Int64 (NonEmpty Int64)
  | APISetChatItemTTL UserId Int64
  | SetChatItemTTL Int64
  | APIGetChatItemTTL UserId
  | GetChatItemTTL
  | APISetChatTTL {userId :: UserId, chatRef :: ChatRef, seconds :: Maybe Int64}
  | SetChatTTL ChatName (Maybe Int64)
  | GetChatTTL ChatName
  | APISetNetworkConfig {networkConfig :: NetworkConfig}
  | APIGetNetworkConfig
  | SetNetworkConfig SimpleNetCfg
  | APISetNetworkInfo UserNetworkInfo
  | ReconnectAllServers
  | ReconnectServer UserId SMPServer
  | APISetChatSettings {chatRef :: ChatRef, chatSettings :: ChatSettings}
  | APISetMemberSettings GroupId GroupMemberId GroupMemberSettings
  | APIContactInfo {contactId :: ContactId}
  | APIGroupInfo GroupId
  | APIGetUpdatedGroupLinkData {groupId :: GroupId}
  | APIGroupMemberInfo GroupId GroupMemberId
  | APIContactQueueInfo ContactId
  | APIGroupMemberQueueInfo GroupId GroupMemberId
  | APISwitchContact ContactId
  | APISwitchGroupMember GroupId GroupMemberId
  | APIAbortSwitchContact ContactId
  | APIAbortSwitchGroupMember GroupId GroupMemberId
  | APISyncContactRatchet {contactId :: ContactId, force :: Bool}
  | APISyncGroupMemberRatchet {groupId :: GroupId, groupMemberId :: GroupMemberId, force :: Bool}
  | APIGetContactCode ContactId
  | APIGetGroupMemberCode GroupId GroupMemberId
  | APIVerifyContact ContactId (Maybe Text)
  | APIVerifyGroupMember GroupId GroupMemberId (Maybe Text)
  | APIEnableContact ContactId
  | APIEnableGroupMember GroupId GroupMemberId
  | SetShowMessages ChatName MsgFilter
  | SetSendReceipts ChatName (Maybe Bool)
  | SetShowMemberMessages GroupName ContactName Bool
  | ContactInfo ContactName
  | ShowGroupInfo GroupName
  | GroupMemberInfo GroupName ContactName
  | ContactQueueInfo ContactName
  | GroupMemberQueueInfo GroupName ContactName
  | SwitchContact ContactName
  | SwitchGroupMember GroupName ContactName
  | AbortSwitchContact ContactName
  | AbortSwitchGroupMember GroupName ContactName
  | SyncContactRatchet ContactName Bool
  | SyncGroupMemberRatchet GroupName ContactName Bool
  | GetContactCode ContactName
  | GetGroupMemberCode GroupName ContactName
  | VerifyContact ContactName (Maybe Text)
  | VerifyGroupMember GroupName ContactName (Maybe Text)
  | EnableContact ContactName
  | EnableGroupMember GroupName ContactName
  | ChatHelp HelpSection
  | Welcome
  | APIAddContact {userId :: UserId, incognito :: IncognitoEnabled}
  | AddContact IncognitoEnabled
  | APISetConnectionIncognito Int64 IncognitoEnabled
  | APIChangeConnectionUser Int64 UserId -- new user id to switch connection to
  | APIConnectPlan {userId :: UserId, connectTarget :: Maybe AConnectTarget, resolveMode :: PlanResolveMode, linkOwnerSig :: Maybe LinkOwnerSig} -- Maybe AConnectTarget is used to report parsing failure as special error
  | APIPrepareContact {userId :: UserId, connLink :: ACreatedConnLink, verifiedDomain :: Maybe (StrJSON "SimplexDomain" SimplexDomain), contactSLinkData :: ContactShortLinkData}
  | APIPrepareGroup {userId :: UserId, connLinkContact :: CreatedLinkContact, direct :: DirectLink, verifiedDomain :: Maybe (StrJSON "SimplexDomain" SimplexDomain), groupSLinkData :: GroupShortLinkData}
  | APIChangePreparedContactUser ContactId UserId
  | APIChangePreparedGroupUser GroupId UserId
  | APIConnectPreparedContact {contactId :: ContactId, incognito :: IncognitoEnabled, msgContent_ :: Maybe MsgContent}
  | APIConnectPreparedGroup {groupId :: GroupId, incognito :: IncognitoEnabled, ownerContact :: Maybe GroupOwnerContact, msgContent_ :: Maybe MsgContent}
  | APIConnect {userId :: UserId, incognito :: IncognitoEnabled, preparedLink_ :: Maybe ACreatedConnLink} -- Maybe is used to report link parsing failure as special error
  | Connect {incognito :: IncognitoEnabled, connTarget_ :: Maybe AConnectTarget}
  | APIVerifyContactDomain {contactId :: ContactId}
  | APIVerifyGroupDomain {groupId :: GroupId}
  | APIConnectContactViaAddress {userId :: UserId, incognito :: IncognitoEnabled, contactId :: ContactId}
  | ConnectSimplex IncognitoEnabled -- UserId (not used in UI)
  | DeleteContact ContactName ChatDeleteMode
  | ClearContact ContactName
  | APIListContacts {userId :: UserId}
  | ListContacts
  | APICreateMyAddress {userId :: UserId, server_ :: Maybe SMPServerWithAuth, pqRatchet :: Maybe Bool}
  | CreateMyAddress {pqRatchet :: Maybe Bool}
  | APIDeleteMyAddress {userId :: UserId}
  | DeleteMyAddress
  | APIShowMyAddress {userId :: UserId}
  | ShowMyAddress
  | APIAddMyAddressShortLink {userId :: UserId, pqRatchet :: Maybe Bool}
  | APIRotateAddressRatchetKeys UserId
  | APISetProfileAddress {userId :: UserId, enable :: Bool}
  | SetProfileAddress Bool
  | APISetAddressSettings {userId :: UserId, pqRatchet :: Maybe Bool, settings :: AddressSettings}
  | SetAddressSettings {pqRatchet :: Maybe Bool, settings :: AddressSettings, chatLayout :: Maybe (Maybe ChatLayout)}
  | AcceptContact IncognitoEnabled ContactName
  | RejectContact ContactName Bool
  | ForwardMessage {toChatName :: ChatName, fromContactName :: ContactName, forwardedMsg :: Text}
  | ForwardGroupMessage {toChatName :: ChatName, fromGroupName :: GroupName, fromMemberName_ :: Maybe ContactName, forwardedMsg :: Text}
  | ForwardLocalMessage {toChatName :: ChatName, forwardedMsg :: Text}
  | SharePublicGroup {shareGroupName :: GroupName, toChatName :: ChatName}
  | ShareMyAddress {toChatName :: ChatName}
  | SendMessage SendName Text
  | SendMemberContactMessage GroupName ContactName Text
  | AcceptMemberContact ContactName
  | SendLiveMessage ChatName Text
  | SendMessageQuote {contactName :: ContactName, msgDir :: AMsgDirection, quotedMsg :: Text, message :: Text}
  | SendMessageBroadcast MsgContent -- UserId (not used in UI)
  | DeleteMessage ChatName Text
  | DeleteMemberMessage GroupName ContactName Text
  | EditMessage {chatName :: ChatName, editedMsg :: Text, message :: Text}
  | UpdateLiveMessage {chatName :: ChatName, chatItemId :: ChatItemId, liveMessage :: Bool, message :: Text}
  | ReactToMessage {add :: Bool, reaction :: MsgReaction, chatName :: ChatName, reactToMessage :: Text}
  | APINewGroup {userId :: UserId, incognito :: IncognitoEnabled, groupProfile :: GroupProfile}
  | NewGroup IncognitoEnabled GroupProfile
  -- TODO [relays] starting role should be communicated in protocol from owner to relays (see channelSubscriberRole config)
  | APINewPublicGroup {userId :: UserId, incognito :: IncognitoEnabled, relayIds :: NonEmpty Int64, groupProfile :: GroupProfile}
  | APIGetGroupRelays {groupId :: GroupId}
  | APIAddGroupRelays {groupId :: GroupId, relayIds :: NonEmpty Int64}
  | NewPublicGroup IncognitoEnabled (NonEmpty Int64) GroupProfile
  | AddMember GroupName ContactName GroupMemberRole
  | JoinGroup {groupName :: GroupName, enableNtfs :: MsgFilter}
  | AcceptMember GroupName ContactName GroupMemberRole
  | MemberRole GroupName ContactName GroupMemberRole
  | BlockForAll GroupName ContactName Bool
  | RemoveMembers {groupName :: GroupName, members :: NonEmpty ContactName, withMessages :: Bool, notice :: Maybe LinkNotice}
  | LeaveGroup GroupName
  | AllowRelayGroup GroupName
  | DeleteGroup GroupName
  | ClearGroup GroupName
  | ListMembers GroupName
  | ListMemberSupportChats GroupName
  | APIListGroups {userId :: UserId, contactId_ :: Maybe ContactId, search :: Maybe Text}
  | ListGroups (Maybe ContactName) (Maybe Text)
  | UpdateGroupNames GroupName GroupProfile
  | ShowGroupProfile GroupName
  | UpdateGroupDescription GroupName (Maybe Text)
  | ShowGroupDescription GroupName
  | SetPublicGroupAccess GroupName PublicGroupAccess
  | CreateGroupLink GroupName GroupMemberRole
  | GroupLinkMemberRole GroupName GroupMemberRole
  | DeleteGroupLink GroupName
  | ShowGroupLink GroupName
  | SendGroupMessageQuote {groupName :: GroupName, contactName_ :: Maybe ContactName, quotedMsg :: Text, message :: Text}
  | ClearNoteFolder
  | LastChats (Maybe Int) -- UserId (not used in UI)
  | LastMessages (Maybe ChatName) Int (Maybe Text) -- UserId (not used in UI)
  | LastChatItemId (Maybe ChatName) Int -- UserId (not used in UI)
  | ShowChatItem (Maybe ChatItemId) -- UserId (not used in UI)
  | ShowChatItemInfo ChatName Text
  | ShowLiveItems Bool
  | SendFile ChatName CryptoFile
  | SendImage ChatName CryptoFile
  | ForwardFile ChatName FileTransferId
  | ForwardImage ChatName FileTransferId
  | SendFileDescription ChatName FilePath
  | ReceiveFile {fileId :: FileTransferId, userApprovedRelays :: Bool, storeEncrypted :: Maybe Bool, fileInline :: Maybe Bool, filePath :: Maybe FilePath}
  | SetFileToReceive {fileId :: FileTransferId, userApprovedRelays :: Bool, storeEncrypted :: Maybe Bool}
  | CancelFile {fileId :: FileTransferId}
  | FileStatus FileTransferId
  | ShowProfile -- UserId (not used in UI)
  | SetBotCommands [ChatBotCommand]
  | UpdateProfile ContactName (Maybe Text) -- UserId (not used in UI)
  | UpdateProfileImage (Maybe ImageData) -- UserId (not used in UI)
  | UpdateProfileImageFromFile FilePath -- set profile image from a .png/.jpg/.jpeg file
  | AddBadge BadgeCredential -- attach an issued badge credential (testing; credential from `simplex-chat badge sign`)
  | APIRedeemBadgeCode {userId :: UserId, code :: Text} -- redeem a badge code with the configured store service
  | APIPurchaseBadge {userId :: UserId, echoedInvoiceId :: Maybe Text, origin :: StoreReceiptOrigin, payment :: ServicePayment} -- hand over an App Store or Google Play receipt, held until a worker credits it; answers from the record and sends nothing
  | APISetBadgeSubscriptionStatus {status :: SubscriptionState, payment :: ServicePayment} -- the device store's view of a credited subscription, which changes what is shown and alerted, and retires its badge once ended
  | APICreateBadgeInvoice {userId :: UserId} -- the record of a store purchase, created before the store charges; answers the id the store echoes
  | APIGetBadgeState {userId :: UserId} -- the user's badges, their balances and any current alert
  | APIGetBadgeLedger {userId :: UserId, badgePurchaseId :: Int64} -- the purchase's ledger, oldest first
  -- episode is last because it is free text: it is the value that makes one occurrence of an
  -- alert distinct from the next, and the app returns whatever it was given
  | APIAckBadgeAlert {userId :: UserId, badgePurchaseId :: Int64, alertKind :: BadgeAlertKind, snooze :: Bool, episode :: Text}
  | APIRequestBadge {userId :: UserId}
  | ShowProfileImage
  | SetUserFeature AChatFeature FeatureAllowed -- UserId (not used in UI)
  | SetContactFeature AChatFeature ContactName (Maybe FeatureAllowed)
  | SetGroupFeature AGroupFeatureNoRole GroupName GroupFeatureEnabled
  | SetGroupFeatureRole AGroupFeatureRole GroupName GroupFeatureEnabled (Maybe GroupMemberRole)
  | SetGroupMemberAdmissionReview GroupName (Maybe MemberCriteria)
  | SetGroupChatLayout GroupName (Maybe ChatLayout)
  | SetUserTimedMessages Bool -- UserId (not used in UI)
  | SetContactTimedMessages ContactName (Maybe TimedMessagesEnabled)
  | SetGroupTimedMessages GroupName (Maybe Int)
  | SetLocalDeviceName Text
  | ListRemoteHosts
  | StartRemoteHost (Maybe (RemoteHostId, Bool)) (Maybe RCCtrlAddress) (Maybe Word16) -- Start new or known remote host with optional multicast for known host
  | SwitchRemoteHost (Maybe RemoteHostId) -- Switch current remote host
  | StopRemoteHost RHKey -- Shut down a running session
  | DeleteRemoteHost RemoteHostId -- Unregister remote host and remove its data
  | StoreRemoteFile {remoteHostId :: RemoteHostId, storeEncrypted :: Maybe Bool, localPath :: FilePath}
  | GetRemoteFile {remoteHostId :: RemoteHostId, file :: RemoteFile}
  | ConnectRemoteCtrl {remoteInvitation :: RCSignedInvitation} -- Connect new or existing controller via OOB data
  | FindKnownRemoteCtrl -- Start listening for announcements from all existing controllers
  | ConfirmRemoteCtrl RemoteCtrlId -- Confirm the connection with found controller
  | VerifyRemoteCtrlSession {sessionCode :: Text} -- Verify remote controller session
  | ListRemoteCtrls
  | StopRemoteCtrl -- Stop listening for announcements or terminate an active session
  | DeleteRemoteCtrl RemoteCtrlId -- Remove all local data associated with a remote controller session
  | APIUploadStandaloneFile UserId CryptoFile
  | APIDownloadStandaloneFile UserId FileDescriptionURI CryptoFile
  | APIStandaloneFileInfo FileDescriptionURI
  | QuitChat
  | ShowVersion
  | DebugLocks
  | DebugEvent ChatEvent
  | GetAgentSubsTotal UserId
  | GetAgentServersSummary UserId
  | ResetAgentServersStats
  | GetAgentSubs
  | GetAgentSubsDetails
  | GetAgentWorkers
  | GetAgentWorkersDetails
  | GetAgentQueuesInfo
  | -- The parser will return this command for strings that start from "//".
    -- This command should be processed in preCmdHook
    CustomChatCommand ByteString
  deriving (Show)

data PlanResolveMode
  = PRMAllGroups -- resolve names, links of known groups and of unknown chats
  | PRMUnknown -- resolve names, and links of unknown chats (default)
  | PRMNever -- do not resolve links and names, only do local search
  deriving (Eq, Show)

planResolveModeP :: A.Parser PlanResolveMode
planResolveModeP =
  A.takeTill (== ' ') >>= \case
    "allGroups" -> pure PRMAllGroups
    "on" -> pure PRMAllGroups
    "unknown" -> pure PRMUnknown
    "off" -> pure PRMUnknown
    "never" -> pure PRMNever
    _ -> fail "bad PlanResolveMode"

data CommandSource
  = CSLocal -- entered on this device
  | CSRemoteHost RemoteHostId -- forwarded to a paired remote host
  | CSRemoteCtrl -- received from a paired remote controller

allowRemoteCommand :: ChatCommand -> Bool -- XXX: consider using Relay/Block/ForceLocal
allowRemoteCommand = \case
  StartChat {} -> False
  APIStopChat -> False
  APIActivateChat _ -> False
  APISuspendChat _ -> False
  QuitChat -> False
  SetTempFolder _ -> False
  SetFilesFolder _ -> False
  SetRemoteHostsFolder _ -> False
  APISetEncryptLocalFiles _ -> False
#if !defined(dbPostgres)
  APIExportArchive _ -> False
  APIImportArchive _ -> False
  ExportArchive -> False
  APIDeleteStorage -> False
  APIStorageEncryption _ -> False
  SlowSQLQueries -> False
#endif
  APISetNetworkConfig _ -> False
  APIGetNetworkConfig -> False
  SetLocalDeviceName _ -> False
  ListRemoteHosts -> False
  StartRemoteHost {} -> False
  SwitchRemoteHost {} -> False
  StoreRemoteFile {} -> False
  GetRemoteFile {} -> False
  StopRemoteHost _ -> False
  DeleteRemoteHost _ -> False
  ConnectRemoteCtrl {} -> False
  FindKnownRemoteCtrl -> False
  ConfirmRemoteCtrl _ -> False
  VerifyRemoteCtrlSession {} -> False
  ListRemoteCtrls -> False
  StopRemoteCtrl -> False
  DeleteRemoteCtrl _ -> False
  ExecChatStoreSQL _ -> False
  ExecAgentStoreSQL _ -> False
  APIRequestBadge {} -> False
  APIOpenWindow {} -> False
  APISetWindowRange {} -> False
  APIGetFrame _ -> False
  APICloseWindow _ -> False
  _ -> True

data RelayConnectionResult = RelayConnectionResult
  { relayMember :: GroupMember,
    relayError :: Maybe ChatError
  }
  deriving (Show)

data AddRelayResult = AddRelayResult
  { relay :: UserChatRelay,
    relayError :: Maybe ChatError
  }
  deriving (Show)

data RelayTestStep
  = RTSGetLink
  | RTSDecodeLink
  | RTSConnect
  | RTSWaitResponse
  | RTSVerify
  deriving (Show)

data RelayTestFailure = RelayTestFailure
  { rtfStep :: RelayTestStep,
    rtfError :: ChatError
  }
  deriving (Show)

data RelayTest = RelayTest
  { challenge :: ByteString,
    rootKey :: C.PublicKeyEd25519,
    result :: TMVar (Maybe RelayTestFailure)
  }

data ChatResponse
  = CRActiveUser {user :: User}
  | CRUsersList {users :: [UserInfo]}
  | CRChatStarted
  | CRChatRunning
  | CRChatStopped
  | CRConnectionsDiff {showIds :: Bool, userIds :: DatabaseDiff AgentUserId, connIds :: DatabaseDiff AgentConnId}
  | CRApiChats {user :: User, chats :: [AChat]}
  | CRWindowOpened {user :: User, windowId :: WindowId, frame :: Frame}
  | CRFrame {frame :: Frame}
  | CRChats {chats :: [AChat]}
  | CRApiChat {user :: User, chat :: AChat, navInfo :: Maybe NavigationInfo}
  | CRChatContentTypes {contentTypes :: [MsgContentTag]}
  | CRChatTags {user :: User, userTags :: [ChatTag]}
  | CRChatItems {user :: User, chatName_ :: Maybe ChatName, chatItems :: [AChatItem]}
  | CRChatItemInfo {user :: User, chatItem :: AChatItem, chatItemInfo :: ChatItemInfo}
  | CRChatItemId User (Maybe ChatItemId)
  | CRServerTestResult {user :: User, testServer :: AProtoServerWithAuth, testFailure :: Maybe ProtocolTestFailure, serverInfo :: Maybe (Either String ServerPublicInfo)}
  | CRChatRelayTestResult {user :: User, relayProfile :: Maybe RelayProfile, relayTestFailure :: Maybe RelayTestFailure}
  | CRServerOperatorConditions {conditions :: ServerOperatorConditions}
  | CRUserServers {user :: User, userServers :: [UserOperatorServers]}
  | CRUserServersValidation {user :: User, serverErrors :: [UserServersError], serverWarnings :: [UserServersWarning]}
  | CRUsageConditions {usageConditions :: UsageConditions, conditionsText :: Text, acceptedConditions :: Maybe UsageConditions}
  | CRChatItemTTL {user :: User, chatItemTTL :: Maybe Int64}
  | CRNetworkConfig {networkConfig :: NetworkConfig}
  | CRContactInfo {user :: User, contact :: Contact, connectionStats_ :: Maybe ConnectionStats, customUserProfile :: Maybe Profile}
  | CRGroupInfo {user :: User, groupInfo :: GroupInfo}
  | CRGroupMemberInfo {user :: User, groupInfo :: GroupInfo, member :: GroupMember, connectionStats_ :: Maybe ConnectionStats}
  | CRQueueInfo {user :: User, rcvMsgInfo :: Maybe RcvMsgInfo, queueInfo :: ServerQueueInfo}
  | CRContactSwitchStarted {user :: User, contact :: Contact, connectionStats :: ConnectionStats}
  | CRGroupMemberSwitchStarted {user :: User, groupInfo :: GroupInfo, member :: GroupMember, connectionStats :: ConnectionStats}
  | CRContactSwitchAborted {user :: User, contact :: Contact, connectionStats :: ConnectionStats}
  | CRGroupMemberSwitchAborted {user :: User, groupInfo :: GroupInfo, member :: GroupMember, connectionStats :: ConnectionStats}
  | CRContactRatchetSyncStarted {user :: User, contact :: Contact, connectionStats :: ConnectionStats}
  | CRGroupMemberRatchetSyncStarted {user :: User, groupInfo :: GroupInfo, member :: GroupMember, connectionStats :: ConnectionStats}
  | CRContactCode {user :: User, contact :: Contact, connectionCode :: Text}
  | CRGroupMemberCode {user :: User, groupInfo :: GroupInfo, member :: GroupMember, connectionCode :: Text}
  | CRConnectionVerified {user :: User, verified :: Bool, expectedCode :: Text}
  | CRContactDomainVerified {user :: User, contact :: Contact, verificationFailure :: Maybe Text}
  | CRGroupDomainVerified {user :: User, groupInfo :: GroupInfo, verificationFailure :: Maybe Text}
  | CRTagsUpdated {user :: User, userTags :: [ChatTag], chatTags :: [ChatTagId]}
  | CRNewChatItems {user :: User, chatItems :: [AChatItem]}
  | CRChatItemUpdated {user :: User, chatItem :: AChatItem}
  | CRChatItemNotChanged {user :: User, chatItem :: AChatItem}
  | CRChatItemReaction {user :: User, added :: Bool, reaction :: ACIReaction}
  | CRReactionMembers {user :: User, memberReactions :: [MemberReaction]}
  | CRChatItemsDeleted {user :: User, chatItemDeletions :: [ChatItemDeletion], byUser :: Bool, timed :: Bool}
  | CRGroupChatItemsDeleted {user :: User, groupInfo :: GroupInfo, chatItemIDs :: [ChatItemId], byUser :: Bool, member_ :: Maybe GroupMember}
  | CRBroadcastSent {user :: User, msgContent :: MsgContent, successes :: Int, failures :: Int, timestamp :: UTCTime}
  | CRCmdOk {user_ :: Maybe User}
  | CRChatHelp {helpSection :: HelpSection}
  | CRWelcome {user :: User}
  | CRGroupCreated {user :: User, groupInfo :: GroupInfo}
  | CRPublicGroupCreated {user :: User, groupInfo :: GroupInfo, groupLink :: GroupLink, groupRelays :: [GroupRelay]}
  | CRPublicGroupCreationFailed {user :: User, addRelayResults :: [AddRelayResult]}
  | CRGroupRelays {user :: User, groupInfo :: GroupInfo, groupRelays :: [GroupRelay]}
  | CRRelayGroupAllowed {user :: User, groupInfo :: GroupInfo}
  | CRGroupRelaysAdded {user :: User, groupInfo :: GroupInfo, groupLink :: GroupLink, groupRelays :: [GroupRelay]}
  | CRGroupRelaysAddFailed {user :: User, addRelayResults :: [AddRelayResult]}
  | CRGroupMembers {user :: User, group :: Group}
  | CRMemberSupportChats {user :: User, groupInfo :: GroupInfo, members :: [GroupMember]}
  -- | CRGroupConversationsArchived {user :: User, groupInfo :: GroupInfo, archivedGroupConversations :: [GroupConversation]}
  -- | CRGroupConversationsDeleted {user :: User, groupInfo :: GroupInfo, deletedGroupConversations :: [GroupConversation]}
  | CRContactsList {user :: User, contacts :: [Contact]}
  | CRUserContactLink {user :: User, contactLink :: UserContactLink}
  | CRUserContactLinkUpdated {user :: User, contactLink :: UserContactLink}
  | CRContactRequestRejected {user :: User, contactRequest :: UserContactRequest, contact_ :: Maybe Contact}
  | CRServiceResponse {user :: User, responseData :: J.Object}
  | CRServiceReplyAccepted {user :: User, connectionId :: AgentConnId}
  | CRBadgeRedeemed {user :: User, redeemedBadge :: LocalBadge, newBadge :: Bool, badgeState :: Maybe BadgeState}
  | CRBadgeInvoice {user :: User, invoiceId :: Text}
  | CRStoreReceiptNotRecorded {user :: User}
  | CRBadgeState {user :: User, badgeState :: Maybe BadgeState, storePurchases :: [OpenStorePurchase]}
  | CRBadgeLedger {user :: User, badgeLedger :: [StatementEntry]}
  | CRUserAcceptedGroupSent {user :: User, groupInfo :: GroupInfo, hostContact :: Maybe Contact}
  | CRUserDeletedMembers {user :: User, groupInfo :: GroupInfo, members :: [GroupMember], withMessages :: Bool, msgSigned :: Bool}
  | CRGroupsList {user :: User, groups :: [GroupInfo]}
  | CRSentGroupInvitation {user :: User, groupInfo :: GroupInfo, contact :: Contact, member :: GroupMember}
  | CRSentGroupInvitationViaGroup {user :: User, groupInfo :: GroupInfo, member :: GroupMember, viaGroupInfo :: GroupInfo, viaMember :: GroupMember}
  | CRFileTransferStatus User (FileTransfer, [Integer]) -- TODO refactor this type to FileTransferStatus
  | CRFileTransferStatusXFTP User AChatItem
  | CRUserProfile {user :: User, profile :: Profile}
  | CRUserProfileNoChange {user :: User}
  | CRUserPrivacy {user :: User, updatedUser :: User}
  | CRVersionInfo {versionInfo :: CoreVersionInfo, chatMigrations :: [UpMigration], agentMigrations :: [UpMigration]}
  | CRInvitation {user :: User, connLinkInvitation :: CreatedLinkInvitation, connection :: PendingContactConnection}
  | CRConnectionIncognitoUpdated {user :: User, toConnection :: PendingContactConnection, customUserProfile :: Maybe Profile}
  | CRConnectionUserChanged {user :: User, fromConnection :: PendingContactConnection, toConnection :: PendingContactConnection, newUser :: User}
  | CRConnectionPlan {user :: User, connLink :: ACreatedConnLink, planSimplexName :: Maybe SimplexNameInfo, otherSimplexName :: Maybe SimplexNameInfo, connectionPlan :: ConnectionPlan}
  | CRNewPreparedChat {user :: User, chat :: AChat}
  | CRContactUserChanged {user :: User, fromContact :: Contact, newUser :: User, toContact :: Contact}
  | CRGroupUserChanged {user :: User, fromGroup :: GroupInfo, newUser :: User, toGroup :: GroupInfo}
  | CRSentConfirmation {user :: User, connection :: PendingContactConnection, customUserProfile :: Maybe Profile}
  | CRSentInvitation {user :: User, connection :: PendingContactConnection, customUserProfile :: Maybe Profile}
  | CRStartedConnectionToContact {user :: User, contact :: Contact, customUserProfile :: Maybe Profile}
  | CRStartedConnectionToGroup {user :: User, groupInfo :: GroupInfo, customUserProfile :: Maybe Profile, relayResults :: [RelayConnectionResult]}
  | CRSentInvitationToContact {user :: User, contact :: Contact, customUserProfile :: Maybe Profile}
  | CRItemsReadForChat {user :: User, chatInfo :: AChatInfo}
  | CRContactDeleted {user :: User, contact :: Contact}
  | CRChatCleared {user :: User, chatInfo :: AChatInfo}
  | CRUserContactLinkCreated {user :: User, connLinkContact :: CreatedLinkContact}
  | CRUserContactLinkDeleted {user :: User}
  | CRAcceptingContactRequest {user :: User, contact :: Contact}
  | CRContactAlreadyExists {user :: User, contact :: Contact}
  | CRLeftMemberUser {user :: User, groupInfo :: GroupInfo}
  | CRGroupDeletedUser {user :: User, groupInfo :: GroupInfo, msgSigned :: Bool, localDeletion :: Bool}
  | CRForwardPlan {user :: User, itemsCount :: Int, chatItemIds :: [ChatItemId], forwardConfirmation :: Maybe ForwardConfirmation}
  | CRChatMsgContent {user :: User, msgContent :: MsgContent}
  | CRRcvFileAccepted {user :: User, chatItem :: AChatItem}
  -- TODO add chatItem :: AChatItem
  | CRRcvFileAcceptedSndCancelled {user :: User, rcvFileTransfer :: RcvFileTransfer}
  | CRStandaloneFileInfo {fileMeta :: Maybe J.Value}
  | CRRcvStandaloneFileCreated {user :: User, rcvFileTransfer :: RcvFileTransfer} -- returned by _download
  | CRRcvFileCancelled {user :: User, chatItem_ :: Maybe AChatItem, rcvFileTransfer :: RcvFileTransfer}
  | CRSndFileCancelled {user :: User, chatItem_ :: Maybe AChatItem, fileTransferMeta :: FileTransferMeta, sndFileTransfers :: [SndFileTransfer]}
  | CRSndStandaloneFileCreated {user :: User, fileTransferMeta :: FileTransferMeta} -- returned by _upload
  | CRUserProfileUpdated {user :: User, fromProfile :: Profile, toProfile :: Profile, updateSummary :: UserProfileUpdateSummary}
  | CRUserProfileImage {user :: User, profile :: Profile}
  | CRContactAliasUpdated {user :: User, toContact :: Contact}
  | CRGroupAliasUpdated {user :: User, toGroup :: GroupInfo}
  | CRConnectionAliasUpdated {user :: User, toConnection :: PendingContactConnection}
  | CRContactPrefsUpdated {user :: User, fromContact :: Contact, toContact :: Contact}
  | CRJoinedGroupMember {user :: User, groupInfo :: GroupInfo, member :: GroupMember}
  | CRMemberAccepted {user :: User, groupInfo :: GroupInfo, member :: GroupMember}
  | CRMemberSupportChatRead {user :: User, groupInfo :: GroupInfo, member :: GroupMember}
  | CRMemberSupportChatDeleted {user :: User, groupInfo :: GroupInfo, member :: GroupMember}
  | CRMembersRoleUser {user :: User, groupInfo :: GroupInfo, members :: [GroupMember], toRole :: GroupMemberRole, msgSigned :: Bool}
  | CRMembersBlockedForAllUser {user :: User, groupInfo :: GroupInfo, members :: [GroupMember], blocked :: Bool, msgSigned :: Bool}
  | CRGroupUpdated {user :: User, fromGroup :: GroupInfo, toGroup :: GroupInfo, member_ :: Maybe GroupMember, msgSigned :: Bool}
  | CRGroupProfile {user :: User, groupInfo :: GroupInfo}
  | CRGroupDescription {user :: User, groupInfo :: GroupInfo} -- only used in CLI
  | CRGroupLinkCreated {user :: User, groupInfo :: GroupInfo, groupLink :: GroupLink}
  | CRGroupLink {user :: User, groupInfo :: GroupInfo, groupLink :: GroupLink}
  | CRGroupLinkDeleted {user :: User, groupInfo :: GroupInfo}
  | CRNewMemberContact {user :: User, contact :: Contact, groupInfo :: GroupInfo, member :: GroupMember}
  | CRNewMemberContactSentInv {user :: User, contact :: Contact, groupInfo :: GroupInfo, member :: GroupMember}
  | CRMemberContactAccepted {user :: User, contact :: Contact}
  | CRCallInvitations {callInvitations :: [RcvCallInvitation]}
  | CRNtfTokenStatus {status :: NtfTknStatus}
  | CRNtfToken {token :: DeviceToken, status :: NtfTknStatus, ntfMode :: NotificationsMode, ntfServer :: NtfServer}
  | CRNtfConns {ntfConns :: [NtfConn]}
  | CRConnNtfMessages {receivedMsgs :: NonEmpty RcvNtfMsgInfo}
  | CRContactConnectionDeleted {user :: User, connection :: PendingContactConnection}
  | CRRemoteHostList {remoteHosts :: [RemoteHostInfo]}
  | CRCurrentRemoteHost {remoteHost_ :: Maybe RemoteHostInfo}
  | CRRemoteHostStarted {remoteHost_ :: Maybe RemoteHostInfo, invitation :: Text, ctrlPort :: String, localAddrs :: NonEmpty RCCtrlAddress}
  | CRRemoteFileStored {remoteHostId :: RemoteHostId, remoteFileSource :: CryptoFile}
  | CRRemoteCtrlList {remoteCtrls :: [RemoteCtrlInfo]}
  | CRRemoteCtrlConnecting {remoteCtrl_ :: Maybe RemoteCtrlInfo, ctrlAppInfo :: CtrlAppInfo, appVersion :: AppVersion}
  | CRRemoteCtrlConnected {remoteCtrl :: RemoteCtrlInfo, compression :: Bool}
  | CRSQLResult {rows :: [Text]}
#if !defined(dbPostgres)
  | CRArchiveExported {archiveErrors :: [ArchiveError]}
  | CRArchiveImported {archiveErrors :: [ArchiveError]}
  | CRSlowSQLQueries {chatQueries :: [SlowSQLQuery], agentQueries :: [SlowSQLQuery]}
#endif
  | CRDebugLocks {chatLockName :: Maybe Text, chatEntityLocks :: Map Text Text, agentLocks :: AgentLocks}
  | CRAgentSubsTotal {user :: User, subsTotal :: SMPServerSubs, hasSession :: Bool}
  | CRAgentServersSummary {user :: User, serversSummary :: PresentedServersSummary}
  | CRAgentWorkersDetails {agentWorkersDetails :: AgentWorkersDetails}
  | CRAgentWorkersSummary {agentWorkersSummary :: AgentWorkersSummary}
  | CRAgentSubs {activeSubs :: Map Text Int, pendingSubs :: Map Text Int, removedSubs :: Map Text [String]}
  | CRAgentSubsDetails {agentSubs :: SubscriptionsInfo}
  | CRAgentQueuesInfo {agentQueuesInfo :: AgentQueuesInfo}
  | CRAppSettings {appSettings :: AppSettings}
  | CRCustomChatResponse {user_ :: Maybe User, response :: Text}
  deriving (Show)

data ChatEvent
  = CEvtChatSuspended
  | CEvtContactSwitch {user :: User, contact :: Contact, switchProgress :: SwitchProgress}
  | CEvtGroupMemberSwitch {user :: User, groupInfo :: GroupInfo, member :: GroupMember, switchProgress :: SwitchProgress}
  | CEvtContactRatchetSync {user :: User, contact :: Contact, ratchetSyncProgress :: RatchetSyncProgress}
  | CEvtGroupMemberRatchetSync {user :: User, groupInfo :: GroupInfo, member :: GroupMember, ratchetSyncProgress :: RatchetSyncProgress}
  | CEvtChatInfoUpdated {user :: User, chatInfo :: AChatInfo}
  | CEvtNewChatItems {user :: User, chatItems :: [AChatItem]} -- there is the same command response
  | CEvtChatItemsStatusesUpdated {user :: User, chatItems :: [AChatItem]}
  | CEvtChatItemUpdated {user :: User, chatItemUpdate :: AChatItemUpdate} -- there is the same command response
  | CEvtChatItemNotChanged {user :: User, chatItem :: AChatItem} -- there is the same command response
  | CEvtChatItemReaction {user :: User, added :: Bool, reaction :: ACIReaction} -- there is the same command response
  | CEvtGroupChatItemsDeleted {user :: User, groupInfo :: GroupInfo, chatItemIDs :: [ChatItemId], byUser :: Bool, member_ :: Maybe GroupMember} -- there is the same command response
  | CEvtChatItemsDeleted {user :: User, chatItemDeletions :: [ChatItemDeletion], byUser :: Bool, timed :: Bool} -- there is the same command response
  | CEvtChatItemDeletedNotFound {user :: User, contact :: Contact, sharedMsgId :: SharedMsgId}
  | CEvtUserAcceptedGroupSent {user :: User, groupInfo :: GroupInfo, hostContact :: Maybe Contact} -- there is the same command response
  | CEvtGroupLinkConnecting {user :: User, groupInfo :: GroupInfo, hostMember :: GroupMember}
  | CEvtBusinessLinkConnecting {user :: User, groupInfo :: GroupInfo, hostMember :: GroupMember, fromContact :: Contact}
  | CEvtContactUpdated {user :: User, fromContact :: Contact, toContact :: Contact}
  | CEvtNameMoved {user :: User, contactIds :: [ContactId], groupIds :: [GroupId]}
  | CEvtGroupMemberUpdated {user :: User, groupInfo :: GroupInfo, fromMember :: GroupMember, toMember :: GroupMember}
  | CEvtContactDeletedByContact {user :: User, contact :: Contact}
  | CEvtReceivedContactRequest {user :: User, contactRequest :: UserContactRequest, chat_ :: Maybe AChat}
  | CEvtServiceRequest {user :: User, requestId :: AgentInvId, signerKey :: Maybe C.PublicKeyEd25519, requestData :: J.Object}
  | CEvtServiceReplySent {connectionId :: AgentConnId}
  | CEvtBadgeChanged {user :: User, badgeState :: Maybe BadgeState} -- badge state changed, including a renewal that arrived without a command
  | CEvtBadgeAlert {user :: User, badgeAlert :: BadgeAlert}
  | CEvtStorePurchaseCredited {user :: User, invoiceId :: Text} -- the held store receipt of this invoice was credited, so its store transaction can be finished
  | CEvtStorePurchaseRefused {user :: User, invoiceId :: Text, refusal :: BadgeIssueFailure} -- the held store receipt of this invoice was refused
  | CEvtContactRequestRejected {user :: User, contact :: Contact, rejectionReason :: Maybe ContactRejectionReason}
  | CEvtAcceptingContactRequest {user :: User, contact :: Contact} -- there is the same command response
  | CEvtAcceptingBusinessRequest {user :: User, groupInfo :: GroupInfo}
  | CEvtContactRequestAlreadyAccepted {user :: User, contact :: Contact}
  | CEvtBusinessRequestAlreadyAccepted {user :: User, groupInfo :: GroupInfo}
  | CEvtRcvFileDescrReady {user :: User, chatItem :: AChatItem, rcvFileTransfer :: RcvFileTransfer, rcvFileDescr :: RcvFileDescr}
  | CEvtRcvFileAccepted {user :: User, chatItem :: AChatItem} -- there is the same command response
  -- TODO add chatItem :: AChatItem
  | CEvtRcvFileAcceptedSndCancelled {user :: User, rcvFileTransfer :: RcvFileTransfer} -- there is the same command response
  | CEvtRcvFileStart {user :: User, chatItem :: AChatItem} -- sent by chats
  | CEvtRcvFileProgressXFTP {user :: User, chatItem_ :: Maybe AChatItem, receivedSize :: Int64, totalSize :: Int64, rcvFileTransfer :: RcvFileTransfer}
  | CEvtRcvFileComplete {user :: User, chatItem :: AChatItem}
  | CEvtRcvStandaloneFileComplete {user :: User, targetPath :: FilePath, rcvFileTransfer :: RcvFileTransfer}
  | CEvtRcvFileSndCancelled {user :: User, chatItem :: AChatItem, rcvFileTransfer :: RcvFileTransfer}
  | CEvtRcvFileError {user :: User, chatItem_ :: Maybe AChatItem, agentError :: AgentErrorType, rcvFileTransfer :: RcvFileTransfer}
  | CEvtRcvFileWarning {user :: User, chatItem_ :: Maybe AChatItem, agentError :: AgentErrorType, rcvFileTransfer :: RcvFileTransfer}
  | CEvtSndFileStart {user :: User, chatItem :: AChatItem, sndFileTransfer :: SndFileTransfer}
  | CEvtSndFileComplete {user :: User, chatItem :: AChatItem, sndFileTransfer :: SndFileTransfer}
  | CEvtSndFileRcvCancelled {user :: User, chatItem_ :: Maybe AChatItem, sndFileTransfer :: SndFileTransfer}
  | CEvtSndFileProgressXFTP {user :: User, chatItem_ :: Maybe AChatItem, fileTransferMeta :: FileTransferMeta, sentSize :: Int64, totalSize :: Int64}
  | CEvtSndFileRedirectStartXFTP {user :: User, fileTransferMeta :: FileTransferMeta, redirectMeta :: FileTransferMeta}
  | CEvtSndFileCompleteXFTP {user :: User, chatItem :: AChatItem, fileTransferMeta :: FileTransferMeta}
  | CEvtSndStandaloneFileComplete {user :: User, fileTransferMeta :: FileTransferMeta, rcvURIs :: [Text]}
  | CEvtSndFileError {user :: User, chatItem_ :: Maybe AChatItem, fileTransferMeta :: FileTransferMeta, errorMessage :: Text}
  | CEvtSndFileWarning {user :: User, chatItem_ :: Maybe AChatItem, fileTransferMeta :: FileTransferMeta, errorMessage :: Text}
  | CEvtContactConnecting {user :: User, contact :: Contact}
  | CEvtContactConnected {user :: User, contact :: Contact, userCustomProfile :: Maybe Profile}
  | CEvtContactSndReady {user :: User, contact :: Contact}
  | CEvtContactAnotherClient {user :: User, contact :: Contact}
  | CEvtConnectionsDiff {userIds :: DatabaseDiff AgentUserId, connIds :: DatabaseDiff AgentConnId}
  | CEvtSubscriptionEnd {user :: User, connectionEntity :: ConnectionEntity}
  | CEvtSubscriptionStatus {server :: SMPServer, subscriptionStatus :: SubscriptionStatus, connections :: [AgentConnId]}
  | CEvtServiceSubStatus {server :: SMPServer, serviceSubEvent :: ServiceSubEvent}
  | CEvtHostConnected {protocol :: AProtocolType, transportHost :: TransportHost}
  | CEvtHostDisconnected {protocol :: AProtocolType, transportHost :: TransportHost}
  | CEvtReceivedGroupInvitation {user :: User, groupInfo :: GroupInfo, contact :: Contact, fromMemberRole :: GroupMemberRole, memberRole :: GroupMemberRole}
  | CEvtReceivedGroupInvitationViaGroup {user :: User, groupInfo :: GroupInfo, viaGroupInfo :: GroupInfo, viaMember :: GroupMember, fromMemberRole :: GroupMemberRole, memberRole :: GroupMemberRole}
  | CEvtUserJoinedGroup {user :: User, groupInfo :: GroupInfo, hostMember :: GroupMember}
  | CEvtGroupLinkDataUpdated {user :: User, groupInfo :: GroupInfo, groupLink :: GroupLink, groupRelays :: [GroupRelay], relaysChanged :: Bool}
  | CEvtGroupRelayUpdated {user :: User, groupInfo :: GroupInfo, member :: GroupMember, groupRelay :: GroupRelay}
  | CEvtJoinedGroupMember {user :: User, groupInfo :: GroupInfo, member :: GroupMember} -- there is the same command response
  | CEvtJoinedGroupMemberConnecting {user :: User, groupInfo :: GroupInfo, hostMember :: GroupMember, member :: GroupMember}
  | CEvtMemberAcceptedByOther {user :: User, groupInfo :: GroupInfo, acceptingMember :: GroupMember, member :: GroupMember}
  | CEvtMemberRole {user :: User, groupInfo :: GroupInfo, byMember :: GroupMember, member :: GroupMember, fromRole :: GroupMemberRole, toRole :: GroupMemberRole, msgSigned :: Maybe MsgSigStatus}
  | CEvtMemberBlockedForAll {user :: User, groupInfo :: GroupInfo, byMember :: GroupMember, member :: GroupMember, blocked :: Bool, msgSigned :: Maybe MsgSigStatus}
  | CEvtConnectedToGroupMember {user :: User, groupInfo :: GroupInfo, member :: GroupMember, memberContact :: Maybe Contact}
  | CEvtDeletedMember {user :: User, groupInfo :: GroupInfo, byMember :: GroupMember, deletedMember :: GroupMember, withMessages :: Bool, msgSigned :: Maybe MsgSigStatus}
  | CEvtDeletedMemberUser {user :: User, groupInfo :: GroupInfo, member :: GroupMember, withMessages :: Bool, msgSigned :: Maybe MsgSigStatus}
  | CEvtLeftMember {user :: User, groupInfo :: GroupInfo, member :: GroupMember, msgSigned :: Maybe MsgSigStatus}
  | CEvtUnknownMemberCreated {user :: User, groupInfo :: GroupInfo, forwardedByMember :: GroupMember, member :: GroupMember}
  | CEvtUnknownMemberBlocked {user :: User, groupInfo :: GroupInfo, blockedByMember :: GroupMember, member :: GroupMember}
  | CEvtUnknownMemberAnnounced {user :: User, groupInfo :: GroupInfo, announcingMember :: GroupMember, unknownMember :: GroupMember, announcedMember :: GroupMember}
  | CEvtDuplicateGroupMessage {user :: User, member :: GroupMember}
  | CEvtGroupDeleted {user :: User, groupInfo :: GroupInfo, member :: GroupMember, msgSigned :: Maybe MsgSigStatus}
  | CEvtGroupUpdated {user :: User, fromGroup :: GroupInfo, toGroup :: GroupInfo, member_ :: Maybe GroupMember, msgSigned :: Maybe MsgSigStatus} -- there is the same command response
  | CEvtAcceptingGroupJoinRequestMember {user :: User, groupInfo :: GroupInfo, member :: GroupMember}
  | CEvtNoMemberContactCreating {user :: User, groupInfo :: GroupInfo, member :: GroupMember} -- only used in CLI
  | CEvtNewMemberContactReceivedInv {user :: User, contact :: Contact, groupInfo :: GroupInfo, member :: GroupMember}
  | CEvtContactAndMemberAssociated {user :: User, contact :: Contact, groupInfo :: GroupInfo, member :: GroupMember, updatedContact :: Contact}
  | CEvtCallInvitation {callInvitation :: RcvCallInvitation}
  | CEvtCallOffer {user :: User, contact :: Contact, callType :: CallType, offer :: WebRTCSession, sharedKey :: Maybe C.Key, askConfirmation :: Bool}
  | CEvtCallAnswer {user :: User, contact :: Contact, answer :: WebRTCSession}
  | CEvtCallExtraInfo {user :: User, contact :: Contact, extraInfo :: WebRTCExtraInfo}
  | CEvtCallEnded {user :: User, contact :: Contact}
  | CEvtNtfMessage {user :: User, connEntity :: ConnectionEntity, ntfMessage :: NtfMsgAckInfo}
  | CEvtRemoteHostSessionCode {remoteHost_ :: Maybe RemoteHostInfo, sessionCode :: Text}
  | CEvtNewRemoteHost {remoteHost :: RemoteHostInfo}
  | CEvtRemoteHostConnected {remoteHost :: RemoteHostInfo, compression :: Bool}
  | CEvtRemoteHostStopped {remoteHostId_ :: Maybe RemoteHostId, rhsState :: RemoteHostSessionState, rhStopReason :: RemoteHostStopReason}
  | CEvtRemoteCtrlFound {remoteCtrl :: RemoteCtrlInfo, ctrlAppInfo_ :: Maybe CtrlAppInfo, appVersion :: AppVersion, compatible :: Bool}
  | CEvtRemoteCtrlSessionCode {remoteCtrl_ :: Maybe RemoteCtrlInfo, sessionCode :: Text}
  | CEvtRemoteCtrlStopped {rcsState :: RemoteCtrlSessionState, rcStopReason :: RemoteCtrlStopReason}
  | CEvtContactPQEnabled {user :: User, contact :: Contact, pqEnabled :: PQEncryption}
  | CEvtContactDisabled {user :: User, contact :: Contact}
  | CEvtConnectionDisabled {connectionEntity :: ConnectionEntity}
  | CEvtConnectionInactive {connectionEntity :: ConnectionEntity, inactive :: Bool}
  | CEvtAgentRcvQueuesDeleted {deletedRcvQueues :: NonEmpty DeletedRcvQueue}
  | CEvtAgentConnsDeleted {agentConnIds :: NonEmpty AgentConnId}
  | CEvtAgentUserDeleted {agentUserId :: Int64}
  | CEvtMessageError {user :: User, severity :: Text, errorMessage :: Text}
  | CEvtChatErrors {chatErrors :: [ChatError]}
  | CEvtTimedAction {action :: String, durationMilliseconds :: Int64}
  | CEvtTerminalEvent TerminalEvent
  | CEvtCustomChatEvent {user_ :: Maybe User, response :: Text}
  deriving (Show)

data TerminalEvent
  = TEGroupLinkRejected {user :: User, groupInfo :: GroupInfo, groupRejectionReason :: GroupRejectionReason}
  | TERelayRejected {user :: User, groupInfo :: GroupInfo, relayRejectionReason :: RelayRejectionReason}
  | TERejectingGroupJoinRequestMember {user :: User, groupInfo :: GroupInfo, member :: GroupMember, groupRejectionReason :: GroupRejectionReason}
  | TENewMemberContact {user :: User, contact :: Contact, groupInfo :: GroupInfo, member :: GroupMember}
  | TEContactVerificationReset {user :: User, contact :: Contact}
  | TEGroupMemberVerificationReset {user :: User, groupInfo :: GroupInfo, member :: GroupMember}
  deriving (Show)

data DeletedRcvQueue = DeletedRcvQueue
  { agentConnId :: AgentConnId,
    server :: SMPServer,
    agentQueueId :: AgentQueueId,
    agentError_ :: Maybe AgentErrorType
  }
  deriving (Show)

allowRemoteEvent :: ChatEvent -> Bool
allowRemoteEvent = \case
  CEvtChatSuspended -> False
  CEvtRemoteHostSessionCode {} -> False
  CEvtNewRemoteHost _ -> False
  CEvtRemoteHostConnected {} -> False
  CEvtRemoteHostStopped {} -> False
  CEvtRemoteCtrlFound {} -> False
  CEvtRemoteCtrlSessionCode {} -> False
  CEvtRemoteCtrlStopped {} -> False
  _ -> True

logEventToFile :: ChatEvent -> Bool
logEventToFile = \case
  CEvtSubscriptionStatus {} -> True
  CEvtHostConnected {} -> True
  CEvtHostDisconnected {} -> True
  CEvtConnectionDisabled {} -> True
  CEvtAgentRcvQueuesDeleted {} -> True
  CEvtAgentConnsDeleted {} -> True
  CEvtAgentUserDeleted {} -> True
  -- CRChatCmdError {} -> True -- TODO this should be separately logged to file as command error
  CEvtMessageError {} -> True
  _ -> False

eventChats :: ChatEvent -> Touched
eventChats = \case
  CEvtChatSuspended -> mempty
  CEvtContactSwitch {contact} -> contactChats contact
  CEvtGroupMemberSwitch {groupInfo} -> groupChats groupInfo
  CEvtContactRatchetSync {contact} -> contactChats contact
  CEvtGroupMemberRatchetSync {groupInfo} -> groupChats groupInfo
  CEvtChatInfoUpdated {chatInfo} -> aInfoChats chatInfo
  CEvtNewChatItems {chatItems} -> newItemsChats chatItems
  CEvtChatItemsStatusesUpdated {chatItems} -> foldMap itemChats chatItems
  CEvtChatItemUpdated {chatItemUpdate} -> itemUpdateChats chatItemUpdate
  CEvtChatItemNotChanged {chatItem} -> itemChats chatItem
  CEvtChatItemReaction {reaction} -> reactionChats reaction
  CEvtGroupChatItemsDeleted {groupInfo} -> groupChats groupInfo
  CEvtChatItemsDeleted {chatItemDeletions} -> foldMap deletionChats chatItemDeletions
  CEvtChatItemDeletedNotFound {contact} -> contactChats contact
  CEvtUserAcceptedGroupSent {groupInfo, hostContact} -> groupChats groupInfo <> foldMap contactChats hostContact
  CEvtGroupLinkConnecting {groupInfo, hostMember} -> groupChats groupInfo <> hostChats hostMember
  CEvtBusinessLinkConnecting {groupInfo, hostMember, fromContact} -> groupChats groupInfo <> hostChats hostMember <> contactChats fromContact
  CEvtContactUpdated {user} -> profileChats user
  CEvtNameMoved {contactIds, groupIds} -> touchChats $ map (ChatKey CTDirect) contactIds <> map (ChatKey CTGroup) groupIds
  CEvtGroupMemberUpdated {user} -> profileChats user
  CEvtContactDeletedByContact {contact} -> contactChats contact
  CEvtReceivedContactRequest {contactRequest, chat_} -> requestChats contactRequest <> foldMap aChatChats chat_
  CEvtServiceRequest {} -> mempty
  CEvtServiceReplySent {} -> mempty
  CEvtBadgeChanged {user} -> profileChats user
  CEvtBadgeAlert {} -> mempty
  CEvtStorePurchaseCredited {} -> mempty
  CEvtStorePurchaseRefused {} -> mempty
  CEvtContactRequestRejected {contact} -> contactChats contact
  CEvtAcceptingContactRequest {contact} -> contactChats contact
  CEvtAcceptingBusinessRequest {groupInfo} -> groupChats groupInfo
  CEvtContactRequestAlreadyAccepted {contact} -> contactChats contact
  CEvtBusinessRequestAlreadyAccepted {groupInfo} -> groupChats groupInfo
  CEvtRcvFileDescrReady {chatItem} -> itemChats chatItem
  CEvtRcvFileAccepted {chatItem} -> itemChats chatItem
  CEvtRcvFileAcceptedSndCancelled {user} -> profileChats user
  CEvtRcvFileStart {chatItem} -> itemChats chatItem
  CEvtRcvFileProgressXFTP {chatItem_} -> foldMap itemChats chatItem_
  CEvtRcvFileComplete {chatItem} -> itemChats chatItem
  CEvtRcvStandaloneFileComplete {} -> mempty
  CEvtRcvFileSndCancelled {chatItem} -> itemChats chatItem
  CEvtRcvFileError {chatItem_} -> foldMap itemChats chatItem_
  CEvtRcvFileWarning {chatItem_} -> foldMap itemChats chatItem_
  CEvtSndFileStart {chatItem} -> itemChats chatItem
  CEvtSndFileComplete {chatItem} -> itemChats chatItem
  CEvtSndFileRcvCancelled {chatItem_} -> foldMap itemChats chatItem_
  CEvtSndFileProgressXFTP {chatItem_} -> foldMap itemChats chatItem_
  CEvtSndFileRedirectStartXFTP {} -> mempty
  CEvtSndFileCompleteXFTP {chatItem} -> itemChats chatItem
  CEvtSndStandaloneFileComplete {} -> mempty
  CEvtSndFileError {chatItem_} -> foldMap itemChats chatItem_
  CEvtSndFileWarning {chatItem_} -> foldMap itemChats chatItem_
  CEvtContactConnecting {contact} -> contactChats contact
  CEvtContactConnected {contact} -> contactChats contact
  CEvtContactSndReady {contact} -> contactChats contact
  CEvtContactAnotherClient {contact} -> contactChats contact
  CEvtConnectionsDiff {} -> mempty
  CEvtSubscriptionEnd {connectionEntity} -> entityChats connectionEntity
  CEvtSubscriptionStatus {} -> mempty
  CEvtServiceSubStatus {} -> mempty
  CEvtHostConnected {} -> mempty
  CEvtHostDisconnected {} -> mempty
  CEvtReceivedGroupInvitation {groupInfo, contact} -> groupChats groupInfo <> contactChats contact
  CEvtReceivedGroupInvitationViaGroup {groupInfo, viaGroupInfo} -> groupChats groupInfo <> groupChats viaGroupInfo
  CEvtUserJoinedGroup {groupInfo, hostMember} -> groupChats groupInfo <> hostChats hostMember
  CEvtGroupLinkDataUpdated {groupInfo} -> groupChats groupInfo
  CEvtGroupRelayUpdated {groupInfo} -> groupChats groupInfo
  CEvtJoinedGroupMember {groupInfo} -> groupChats groupInfo
  CEvtJoinedGroupMemberConnecting {groupInfo, hostMember} -> groupChats groupInfo <> hostChats hostMember
  CEvtMemberAcceptedByOther {groupInfo} -> groupChats groupInfo
  CEvtMemberRole {groupInfo} -> groupChats groupInfo
  CEvtMemberBlockedForAll {groupInfo} -> groupChats groupInfo
  CEvtConnectedToGroupMember {groupInfo, memberContact} -> groupChats groupInfo <> foldMap contactChats memberContact
  CEvtDeletedMember {groupInfo} -> groupChats groupInfo
  CEvtDeletedMemberUser {groupInfo} -> groupChats groupInfo
  CEvtLeftMember {groupInfo} -> groupChats groupInfo
  CEvtUnknownMemberCreated {groupInfo} -> groupChats groupInfo
  CEvtUnknownMemberBlocked {groupInfo} -> groupChats groupInfo
  CEvtUnknownMemberAnnounced {groupInfo} -> groupChats groupInfo
  CEvtDuplicateGroupMessage {} -> mempty
  CEvtGroupDeleted {groupInfo} -> groupChats groupInfo
  CEvtGroupUpdated {fromGroup, toGroup} -> groupChats fromGroup <> groupChats toGroup
  CEvtAcceptingGroupJoinRequestMember {groupInfo} -> groupChats groupInfo
  CEvtNoMemberContactCreating {groupInfo} -> groupChats groupInfo
  CEvtNewMemberContactReceivedInv {contact, groupInfo} -> contactChats contact <> groupChats groupInfo
  CEvtContactAndMemberAssociated {user} -> profileChats user
  CEvtCallInvitation {callInvitation = RcvCallInvitation {contact}} -> contactChats contact
  CEvtCallOffer {contact} -> contactChats contact
  CEvtCallAnswer {contact} -> contactChats contact
  CEvtCallExtraInfo {contact} -> contactChats contact
  CEvtCallEnded {contact} -> contactChats contact
  CEvtNtfMessage {connEntity} -> entityChats connEntity
  CEvtRemoteHostSessionCode {} -> mempty
  CEvtNewRemoteHost {} -> mempty
  CEvtRemoteHostConnected {} -> mempty
  CEvtRemoteHostStopped {} -> mempty
  CEvtRemoteCtrlFound {} -> mempty
  CEvtRemoteCtrlSessionCode {} -> mempty
  CEvtRemoteCtrlStopped {} -> mempty
  CEvtContactPQEnabled {contact} -> contactChats contact
  CEvtContactDisabled {contact} -> contactChats contact
  CEvtConnectionDisabled {connectionEntity} -> entityChats connectionEntity
  CEvtConnectionInactive {connectionEntity} -> entityChats connectionEntity
  CEvtAgentRcvQueuesDeleted {} -> mempty
  CEvtAgentConnsDeleted {} -> mempty
  CEvtAgentUserDeleted {} -> mempty
  CEvtMessageError {} -> mempty
  CEvtChatErrors {} -> mempty
  CEvtTimedAction {} -> mempty
  CEvtTerminalEvent te -> case te of
    TEGroupLinkRejected {groupInfo} -> groupChats groupInfo
    TERelayRejected {groupInfo} -> groupChats groupInfo
    TERejectingGroupJoinRequestMember {groupInfo} -> groupChats groupInfo
    TENewMemberContact {contact, groupInfo} -> contactChats contact <> groupChats groupInfo
    TEContactVerificationReset {contact} -> contactChats contact
    TEGroupMemberVerificationReset {groupInfo} -> groupChats groupInfo
  CEvtCustomChatEvent {} -> mempty

responseChats :: ChatResponse -> Touched
responseChats = \case
  CRActiveUser {} -> mempty
  CRUsersList {} -> mempty
  CRChatStarted -> mempty
  CRChatRunning -> mempty
  CRChatStopped -> mempty
  CRConnectionsDiff {} -> mempty
  CRApiChats {} -> mempty
  CRWindowOpened {} -> mempty
  CRFrame {} -> mempty
  CRChats {} -> mempty
  CRApiChat {} -> mempty
  CRChatContentTypes {} -> mempty
  CRChatTags {} -> mempty
  CRChatItems {} -> mempty
  CRChatItemInfo {} -> mempty
  CRChatItemId {} -> mempty
  CRServerTestResult {} -> mempty
  CRChatRelayTestResult {} -> mempty
  CRServerOperatorConditions {} -> mempty
  CRUserServers {} -> mempty
  CRUserServersValidation {} -> mempty
  CRUsageConditions {} -> mempty
  CRChatItemTTL {} -> mempty
  CRNetworkConfig {} -> mempty
  CRContactInfo {contact} -> contactChats contact
  CRGroupInfo {groupInfo} -> groupChats groupInfo
  CRGroupMemberInfo {groupInfo} -> groupChats groupInfo
  CRQueueInfo {} -> mempty
  CRContactSwitchStarted {contact} -> contactChats contact
  CRGroupMemberSwitchStarted {groupInfo} -> groupChats groupInfo
  CRContactSwitchAborted {contact} -> contactChats contact
  CRGroupMemberSwitchAborted {groupInfo} -> groupChats groupInfo
  CRContactRatchetSyncStarted {contact} -> contactChats contact
  CRGroupMemberRatchetSyncStarted {groupInfo} -> groupChats groupInfo
  CRContactCode {contact} -> contactChats contact
  CRGroupMemberCode {groupInfo} -> groupChats groupInfo
  CRConnectionVerified {} -> mempty
  CRContactDomainVerified {contact} -> contactChats contact
  CRGroupDomainVerified {groupInfo} -> groupChats groupInfo
  CRTagsUpdated {} -> mempty
  CRNewChatItems {chatItems} -> newItemsChats chatItems
  CRChatItemUpdated {chatItem} -> itemChats chatItem
  CRChatItemNotChanged {chatItem} -> itemChats chatItem
  CRChatItemReaction {reaction} -> reactionChats reaction
  CRReactionMembers {} -> mempty
  CRChatItemsDeleted {chatItemDeletions} -> foldMap deletionChats chatItemDeletions
  CRGroupChatItemsDeleted {groupInfo} -> groupChats groupInfo
  CRBroadcastSent {} -> mempty
  CRCmdOk {} -> mempty
  CRChatHelp {} -> mempty
  CRWelcome {} -> mempty
  CRGroupCreated {groupInfo} -> groupChats groupInfo
  CRPublicGroupCreated {groupInfo} -> groupChats groupInfo
  CRPublicGroupCreationFailed {} -> mempty
  CRGroupRelays {groupInfo} -> groupChats groupInfo
  CRRelayGroupAllowed {groupInfo} -> groupChats groupInfo
  CRGroupRelaysAdded {groupInfo} -> groupChats groupInfo
  CRGroupRelaysAddFailed {} -> mempty
  CRGroupMembers {group = Group {groupInfo}} -> groupChats groupInfo
  CRMemberSupportChats {groupInfo} -> groupChats groupInfo
  CRContactsList {} -> mempty
  CRUserContactLink {} -> mempty
  CRUserContactLinkUpdated {} -> mempty
  CRContactRequestRejected {contactRequest, contact_} -> requestChats contactRequest <> foldMap contactChats contact_
  CRServiceResponse {} -> mempty
  CRServiceReplyAccepted {} -> mempty
  CRBadgeRedeemed {} -> mempty
  CRBadgeInvoice {} -> mempty
  CRStoreReceiptNotRecorded {} -> mempty
  CRBadgeState {} -> mempty
  CRBadgeLedger {} -> mempty
  CRUserAcceptedGroupSent {groupInfo, hostContact} -> groupChats groupInfo <> foldMap contactChats hostContact
  CRUserDeletedMembers {groupInfo} -> groupChats groupInfo
  CRGroupsList {} -> mempty
  CRSentGroupInvitation {groupInfo, contact} -> groupChats groupInfo <> contactChats contact
  CRSentGroupInvitationViaGroup {groupInfo, viaGroupInfo} -> groupChats groupInfo <> groupChats viaGroupInfo
  CRFileTransferStatus {} -> mempty
  CRFileTransferStatusXFTP _ chatItem -> itemChats chatItem
  CRUserProfile {} -> mempty
  CRUserProfileNoChange {} -> mempty
  CRUserPrivacy {} -> mempty
  CRVersionInfo {} -> mempty
  CRInvitation {connection} -> pccChats connection
  CRConnectionIncognitoUpdated {toConnection} -> pccChats toConnection
  CRConnectionUserChanged {fromConnection, toConnection} -> pccChats fromConnection <> pccChats toConnection
  CRConnectionPlan {connectionPlan} -> planChats connectionPlan
  CRNewPreparedChat {chat} -> aChatChats chat
  CRContactUserChanged {fromContact, toContact} -> contactChats fromContact <> contactChats toContact
  CRGroupUserChanged {fromGroup, toGroup} -> groupChats fromGroup <> groupChats toGroup
  CRSentConfirmation {connection} -> pccChats connection
  CRSentInvitation {connection} -> pccChats connection
  CRStartedConnectionToContact {contact} -> contactChats contact
  CRStartedConnectionToGroup {groupInfo} -> groupChats groupInfo
  CRSentInvitationToContact {contact} -> contactChats contact
  CRItemsReadForChat {chatInfo} -> aInfoChats chatInfo
  CRContactDeleted {user} -> profileChats user
  CRChatCleared {chatInfo} -> aInfoChats chatInfo
  CRUserContactLinkCreated {} -> mempty
  CRUserContactLinkDeleted {} -> mempty
  CRAcceptingContactRequest {contact} -> contactChats contact
  CRContactAlreadyExists {contact} -> contactChats contact
  CRLeftMemberUser {groupInfo} -> groupChats groupInfo
  CRGroupDeletedUser {groupInfo} -> groupChats groupInfo
  CRForwardPlan {} -> mempty
  CRChatMsgContent {} -> mempty
  CRRcvFileAccepted {chatItem} -> itemChats chatItem
  CRRcvFileAcceptedSndCancelled {user} -> profileChats user
  CRStandaloneFileInfo {} -> mempty
  CRRcvStandaloneFileCreated {} -> mempty
  CRRcvFileCancelled {chatItem_} -> foldMap itemChats chatItem_
  CRSndFileCancelled {chatItem_} -> foldMap itemChats chatItem_
  CRSndStandaloneFileCreated {} -> mempty
  CRUserProfileUpdated {user} -> profileChats user
  CRUserProfileImage {user} -> profileChats user
  CRContactAliasUpdated {user} -> profileChats user
  CRGroupAliasUpdated {toGroup} -> groupChats toGroup
  CRConnectionAliasUpdated {toConnection} -> pccChats toConnection
  CRContactPrefsUpdated {fromContact, toContact} -> contactChats fromContact <> contactChats toContact
  CRJoinedGroupMember {groupInfo} -> groupChats groupInfo
  CRMemberAccepted {groupInfo} -> groupChats groupInfo
  CRMemberSupportChatRead {groupInfo} -> groupChats groupInfo
  CRMemberSupportChatDeleted {groupInfo} -> groupChats groupInfo
  CRMembersRoleUser {groupInfo} -> groupChats groupInfo
  CRMembersBlockedForAllUser {groupInfo} -> groupChats groupInfo
  CRGroupUpdated {fromGroup, toGroup} -> groupChats fromGroup <> groupChats toGroup
  CRGroupProfile {groupInfo} -> groupChats groupInfo
  CRGroupDescription {groupInfo} -> groupChats groupInfo
  CRGroupLinkCreated {groupInfo} -> groupChats groupInfo
  CRGroupLink {groupInfo} -> groupChats groupInfo
  CRGroupLinkDeleted {groupInfo} -> groupChats groupInfo
  CRNewMemberContact {contact, groupInfo} -> contactChats contact <> groupChats groupInfo
  CRNewMemberContactSentInv {contact, groupInfo} -> contactChats contact <> groupChats groupInfo
  CRMemberContactAccepted {contact} -> contactChats contact
  CRCallInvitations {} -> mempty
  CRNtfTokenStatus {} -> mempty
  CRNtfToken {} -> mempty
  CRNtfConns {} -> mempty
  CRConnNtfMessages {} -> mempty
  CRContactConnectionDeleted {connection} -> pccChats connection
  CRRemoteHostList {} -> mempty
  CRCurrentRemoteHost {} -> mempty
  CRRemoteHostStarted {} -> mempty
  CRRemoteFileStored {} -> mempty
  CRRemoteCtrlList {} -> mempty
  CRRemoteCtrlConnecting {} -> mempty
  CRRemoteCtrlConnected {} -> mempty
  CRSQLResult {} -> mempty
#if !defined(dbPostgres)
  CRArchiveExported {} -> mempty
  CRArchiveImported {} -> TAll
  CRSlowSQLQueries {} -> mempty
#endif
  CRDebugLocks {} -> mempty
  CRAgentSubsTotal {} -> mempty
  CRAgentServersSummary {} -> mempty
  CRAgentWorkersDetails {} -> mempty
  CRAgentWorkersSummary {} -> mempty
  CRAgentSubs {} -> mempty
  CRAgentSubsDetails {} -> mempty
  CRAgentQueuesInfo {} -> mempty
  CRAppSettings {} -> mempty
  CRCustomChatResponse {} -> mempty

deletionChats :: ChatItemDeletion -> Touched
deletionChats ChatItemDeletion {deletedChatItem, toChatItem} = itemChats deletedChatItem <> foldMap itemChats toChatItem

planChats :: ConnectionPlan -> Touched
planChats = \case
  CPInvitationLink {invitationLinkPlan} -> case invitationLinkPlan of
    ILPOk {} -> mempty
    ILPOwnLink -> mempty
    ILPConnecting {contact_} -> foldMap contactChats contact_
    ILPKnown {contact} -> contactChats contact
  CPContactAddress {contactAddressPlan} -> case contactAddressPlan of
    CAPOk {} -> mempty
    CAPOwnLink -> mempty
    CAPConnectingConfirmReconnect -> mempty
    CAPConnectingProhibit {contact} -> contactChats contact
    CAPKnown {contact} -> contactChats contact
    CAPContactViaAddress {contact} -> contactChats contact
    CAPLinkNotice {} -> mempty
  CPGroupLink {groupLinkPlan} -> case groupLinkPlan of
    GLPOk {} -> mempty
    GLPOwnLink {groupInfo} -> groupChats groupInfo
    GLPConnectingConfirmReconnect -> mempty
    GLPConnectingProhibit {groupInfo_} -> foldMap groupChats groupInfo_
    GLPKnown {groupInfo} -> groupChats groupInfo
    GLPNoRelays {} -> mempty
    GLPUpdateRequired {} -> mempty
    GLPLinkNotice {} -> mempty
  CPError {} -> mempty

commandChats :: Maybe UserId -> ChatCommand -> Touched
commandChats activeUserId = \case
  ShowActiveUser -> mempty
  CreateActiveUser {} -> active
  ListUsers -> mempty
  APISetActiveUser {userId} -> touchProfile userId
  SetActiveUser {} -> active
  SetAllContactReceipts _ -> TAll
  APISetUserContactReceipts _ settings -> receiptChats settings
  SetUserContactReceipts settings -> receiptChats settings
  APISetUserGroupReceipts _ settings -> receiptChats settings
  SetUserGroupReceipts settings -> receiptChats settings
  APISetUserAutoAcceptMemberContacts {userId} -> touchProfile userId
  SetUserAutoAcceptMemberContacts _ -> active
  APISetUserAutoAcceptGroupInvitations {userId} -> touchProfile userId
  SetUserAutoAcceptGroupInvitations _ -> active
  APIHideUser userId _ -> touchProfile userId
  APIUnhideUser userId _ -> touchProfile userId
  APIMuteUser userId -> touchProfile userId
  APIUnmuteUser userId -> touchProfile userId
  HideUser _ -> active
  UnhideUser _ -> active
  MuteUser -> active
  UnmuteUser -> active
  SetClientService userId _ _ -> touchProfile userId
  APIDeleteUser {userId} -> touchProfile userId
  DeleteUser {} -> TAll
  StartChat {} -> active
  CheckChatRunning -> mempty
  APIStopChat -> active
  APIActivateChat {} -> active
  APISuspendChat {} -> active
  ShowConnectionsDiff _ -> mempty
  ResubscribeAllConnections -> active
  SetTempFolder _ -> mempty
  SetFilesFolder _ -> mempty
  SetRemoteHostsFolder _ -> mempty
  APISetAppFilePaths _ -> mempty
  APISetEncryptLocalFiles _ -> mempty
  SetContactMergeEnabled _ -> mempty
#if !defined(dbPostgres)
  APIExportArchive _ -> mempty
  ExportArchive -> mempty
  APIImportArchive _ -> TAll
  APIDeleteStorage -> TAll
  APIStorageEncryption _ -> mempty
  TestStorageEncryption _ -> mempty
  SlowSQLQueries -> mempty
#endif
  ExecChatStoreSQL _ -> TAll
  ExecAgentStoreSQL _ -> mempty
  APISaveAppSettings _ -> mempty
  APIGetAppSettings _ -> mempty
  APIGetChatTags _ -> mempty
  APIGetChats {} -> mempty
  APIOpenWindow {} -> mempty
  APISetWindowRange {} -> mempty
  APIGetFrame _ -> mempty
  APICloseWindow _ -> mempty
  APIGetChat {chatRef} -> refChats chatRef
  APIGetChatContentTypes _ -> mempty
  APIGetChatItems {} -> mempty
  APIGetChatItemInfo {} -> mempty
  APISendMessages {sendRef} -> sendRefChats sendRef
  APICreateChatTag _ -> mempty
  APISetChatTags chatRef _ -> refChats chatRef
  APIDeleteChatTag _ -> active
  APIUpdateChatTag _ _ -> mempty
  APIReorderChatTags _ -> mempty
  APICreateChatItems {noteFolderId} -> touchChats [ChatKey CTLocal noteFolderId]
  APIReportMessage {groupId} -> group groupId
  ReportMessage {} -> active
  APIUpdateChatItem {chatRef} -> refChats chatRef
  APIDeleteChatItem {chatRef} -> refChats chatRef
  APIDeleteMemberChatItem {groupId} -> group groupId
  APIArchiveReceivedReports groupId -> group groupId
  APIDeleteReceivedReports groupId _ _ -> group groupId
  APIChatItemReaction {chatRef} -> refChats chatRef
  APIGetReactionMembers {} -> mempty
  APIPlanForwardChatItems {} -> mempty
  APIForwardChatItems {toChatRef, fromChatRef} -> refChats toChatRef <> refChats fromChatRef
  APIShareChatMsgContent {shareChatRef, toSendRef} -> refChats shareChatRef <> sendRefChats toSendRef
  APIShareMyAddress {toSendRef} -> sendRefChats toSendRef
  APIUserRead userId -> touchProfile userId
  UserRead -> active
  APIChatRead {chatRef} -> refChats chatRef
  APIChatItemsRead {chatRef} -> refChats chatRef
  APIChatUnread {chatRef} -> refChats chatRef
  APIDeleteChat {chatRef} -> refChats chatRef
  APIClearChat {chatRef} -> refChats chatRef
  APIAcceptContact {contactReqId} -> touchChats [ChatKey CTContactRequest contactReqId]
  APIRejectContact {contactReqId} -> touchChats [ChatKey CTContactRequest contactReqId]
  APISendServiceRequest {userId} -> touchProfile userId
  APISendServiceResponse {userId} -> touchProfile userId
  APISendCallInvitation contactId _ -> contact contactId
  SendCallInvitation _ _ -> active
  APIRejectCall contactId -> contact contactId
  APISendCallOffer contactId _ -> contact contactId
  APISendCallAnswer contactId _ -> contact contactId
  APISendCallExtraInfo contactId _ -> contact contactId
  APIEndCall contactId -> contact contactId
  APIGetCallInvitations -> mempty
  APICallStatus contactId _ -> contact contactId
  APIUpdateProfile {userId} -> touchProfile userId
  APISetUserDomain {userId} -> touchProfile userId
  APISetContactPrefs {contactId} -> contact contactId
  APISetContactAlias {contactId} -> contact contactId
  APISetGroupAlias {groupId} -> group groupId
  APISetConnectionAlias {connectionId} -> connection connectionId
  APISetUserUIThemes userId _ -> touchProfile userId
  APISetChatUIThemes chatRef _ -> refChats chatRef
  APISetGroupCustomData {groupId} -> group groupId
  APISetContactCustomData {contactId} -> contact contactId
  APIGetNtfToken -> mempty
  APIRegisterToken _ _ -> mempty
  APIVerifyToken {} -> mempty
  APICheckToken _ -> mempty
  APIDeleteToken _ -> mempty
  APIGetNtfConns {} -> mempty
  APIGetConnNtfMessages _ -> mempty
  APIAddMember {groupId, contactId} -> group groupId <> contact contactId
  APIAddMemberViaGroup {groupId, viaGroupId} -> group groupId <> group viaGroupId
  APIJoinGroup {groupId} -> group groupId
  APIAcceptMember {groupId} -> group groupId
  APIDeleteMemberSupportChat groupId _ -> group groupId
  APIMembersRole {groupId} -> group groupId
  APIBlockMembersForAll {groupId} -> group groupId
  APIRemoveMembers {groupId} -> group groupId
  APILeaveGroup {groupId} -> group groupId
  APIListMembers {} -> mempty
  APIUpdateGroupProfile {groupId} -> group groupId
  APISetPublicGroupAccess groupId _ -> group groupId
  APICreateGroupLink {groupId} -> group groupId
  APIGroupLinkMemberRole {groupId} -> group groupId
  APIDeleteGroupLink {groupId} -> group groupId
  APIGetGroupLink {} -> mempty
  APIAddGroupShortLink groupId -> group groupId
  APICreateMemberContact {groupId} -> group groupId
  APISendMemberContactInvitation {contactId} -> contact contactId
  APIAcceptMemberContact contactId -> contact contactId
  GetUserProtoServers _ -> mempty
  SetUserProtoServers _ _ -> mempty
  APITestProtoServer _ _ -> mempty
  TestProtoServer _ -> mempty
  GetUserChatRelays -> mempty
  SetUserChatRelays _ -> mempty
  APITestChatRelay userId _ -> touchProfile userId
  TestChatRelay _ -> active
  APIAllowRelayGroup {groupId} -> group groupId
  APIGetServerOperators -> mempty
  APISetServerOperators _ -> mempty
  SetServerOperators _ -> mempty
  APIGetUserServers {} -> mempty
  APISetUserServers _ _ -> mempty
  APIValidateServers _ _ -> mempty
  APIGetUsageConditions -> mempty
  APISetConditionsNotified _ -> mempty
  APIAcceptConditions _ _ -> mempty
  APISetChatItemTTL userId _ -> touchProfile userId
  SetChatItemTTL _ -> active
  APIGetChatItemTTL _ -> mempty
  GetChatItemTTL -> mempty
  APISetChatTTL {chatRef} -> refChats chatRef
  SetChatTTL _ _ -> active
  GetChatTTL _ -> mempty
  APISetNetworkConfig {} -> mempty
  APIGetNetworkConfig -> mempty
  SetNetworkConfig _ -> mempty
  APISetNetworkInfo _ -> mempty
  ReconnectAllServers -> mempty
  ReconnectServer _ _ -> mempty
  APISetChatSettings {chatRef} -> refChats chatRef
  APISetMemberSettings groupId _ _ -> group groupId
  APIContactInfo {} -> mempty
  APIGroupInfo _ -> mempty
  APIGetUpdatedGroupLinkData {groupId} -> group groupId
  APIGroupMemberInfo _ _ -> mempty
  APIContactQueueInfo _ -> mempty
  APIGroupMemberQueueInfo _ _ -> mempty
  APISwitchContact contactId -> contact contactId
  APISwitchGroupMember groupId _ -> group groupId
  APIAbortSwitchContact contactId -> contact contactId
  APIAbortSwitchGroupMember groupId _ -> group groupId
  APISyncContactRatchet {contactId} -> contact contactId
  APISyncGroupMemberRatchet {groupId} -> group groupId
  APIGetContactCode contactId -> contact contactId
  APIGetGroupMemberCode groupId _ -> group groupId
  APIVerifyContact contactId _ -> contact contactId
  APIVerifyGroupMember groupId _ _ -> group groupId
  APIEnableContact contactId -> contact contactId
  APIEnableGroupMember groupId _ -> group groupId
  SetShowMessages _ _ -> active
  SetSendReceipts _ _ -> active
  SetShowMemberMessages {} -> active
  ContactInfo _ -> mempty
  ShowGroupInfo _ -> mempty
  GroupMemberInfo _ _ -> mempty
  ContactQueueInfo _ -> mempty
  GroupMemberQueueInfo _ _ -> mempty
  SwitchContact _ -> active
  SwitchGroupMember _ _ -> active
  AbortSwitchContact _ -> active
  AbortSwitchGroupMember _ _ -> active
  SyncContactRatchet _ _ -> active
  SyncGroupMemberRatchet {} -> active
  GetContactCode _ -> active
  GetGroupMemberCode _ _ -> active
  VerifyContact _ _ -> active
  VerifyGroupMember {} -> active
  EnableContact _ -> active
  EnableGroupMember _ _ -> active
  ChatHelp _ -> mempty
  Welcome -> mempty
  APIAddContact {userId} -> touchProfile userId
  AddContact _ -> active
  APISetConnectionIncognito connectionId _ -> connection connectionId
  APIChangeConnectionUser connectionId _ -> connection connectionId
  APIConnectPlan {userId} -> touchProfile userId
  APIPrepareContact {userId} -> touchProfile userId
  APIPrepareGroup {userId} -> touchProfile userId
  APIChangePreparedContactUser contactId _ -> contact contactId
  APIChangePreparedGroupUser groupId _ -> group groupId
  APIConnectPreparedContact {contactId} -> contact contactId
  APIConnectPreparedGroup {groupId} -> group groupId
  APIConnect {userId} -> touchProfile userId
  Connect {} -> active
  APIVerifyContactDomain {contactId} -> contact contactId
  APIVerifyGroupDomain {groupId} -> group groupId
  APIConnectContactViaAddress {contactId} -> contact contactId
  ConnectSimplex _ -> active
  DeleteContact _ _ -> active
  ClearContact _ -> active
  APIListContacts {} -> mempty
  ListContacts -> mempty
  APICreateMyAddress {userId} -> touchProfile userId
  CreateMyAddress {} -> active
  APIDeleteMyAddress {userId} -> touchProfile userId
  DeleteMyAddress -> active
  APIShowMyAddress {} -> mempty
  ShowMyAddress -> mempty
  APIAddMyAddressShortLink {userId} -> touchProfile userId
  APIRotateAddressRatchetKeys userId -> touchProfile userId
  APISetProfileAddress {userId} -> touchProfile userId
  SetProfileAddress _ -> active
  APISetAddressSettings {userId} -> touchProfile userId
  SetAddressSettings {} -> active
  AcceptContact _ _ -> active
  RejectContact _ _ -> active
  ForwardMessage {} -> active
  ForwardGroupMessage {} -> active
  ForwardLocalMessage {} -> active
  SharePublicGroup {} -> active
  ShareMyAddress {} -> active
  SendMessage _ _ -> active
  SendMemberContactMessage {} -> active
  AcceptMemberContact _ -> active
  SendLiveMessage _ _ -> active
  SendMessageQuote {} -> active
  SendMessageBroadcast _ -> active
  DeleteMessage _ _ -> active
  DeleteMemberMessage {} -> active
  EditMessage {} -> active
  UpdateLiveMessage {} -> active
  ReactToMessage {} -> active
  APINewGroup {userId} -> touchProfile userId
  NewGroup _ _ -> active
  APINewPublicGroup {userId} -> touchProfile userId
  APIGetGroupRelays {} -> mempty
  APIAddGroupRelays {groupId} -> group groupId
  NewPublicGroup {} -> active
  AddMember {} -> active
  JoinGroup {} -> active
  AcceptMember {} -> active
  MemberRole {} -> active
  BlockForAll {} -> active
  RemoveMembers {} -> active
  LeaveGroup _ -> active
  AllowRelayGroup _ -> active
  DeleteGroup _ -> active
  ClearGroup _ -> active
  ListMembers _ -> mempty
  ListMemberSupportChats _ -> mempty
  APIListGroups {} -> mempty
  ListGroups _ _ -> mempty
  UpdateGroupNames _ _ -> active
  ShowGroupProfile _ -> mempty
  UpdateGroupDescription _ _ -> active
  ShowGroupDescription _ -> mempty
  SetPublicGroupAccess _ _ -> active
  CreateGroupLink _ _ -> active
  GroupLinkMemberRole _ _ -> active
  DeleteGroupLink _ -> active
  ShowGroupLink _ -> mempty
  SendGroupMessageQuote {} -> active
  ClearNoteFolder -> active
  LastChats _ -> mempty
  LastMessages {} -> mempty
  LastChatItemId _ _ -> mempty
  ShowChatItem _ -> mempty
  ShowChatItemInfo _ _ -> mempty
  ShowLiveItems _ -> mempty
  SendFile _ _ -> active
  SendImage _ _ -> active
  ForwardFile _ _ -> active
  ForwardImage _ _ -> active
  SendFileDescription _ _ -> active
  ReceiveFile {} -> active
  SetFileToReceive {} -> active
  CancelFile {} -> active
  FileStatus _ -> mempty
  ShowProfile -> mempty
  SetBotCommands _ -> active
  UpdateProfile _ _ -> active
  UpdateProfileImage _ -> active
  UpdateProfileImageFromFile _ -> active
  AddBadge _ -> active
  APIRedeemBadgeCode {userId} -> touchProfile userId
  APIPurchaseBadge {userId} -> touchProfile userId
  APISetBadgeSubscriptionStatus {} -> active
  APICreateBadgeInvoice {userId} -> touchProfile userId
  APIGetBadgeState {} -> mempty
  APIGetBadgeLedger {} -> mempty
  APIAckBadgeAlert {userId} -> touchProfile userId
  APIRequestBadge {userId} -> touchProfile userId
  ShowProfileImage -> mempty
  SetUserFeature _ _ -> active
  SetContactFeature {} -> active
  SetGroupFeature {} -> active
  SetGroupFeatureRole {} -> active
  SetGroupMemberAdmissionReview _ _ -> active
  SetGroupChatLayout _ _ -> active
  SetUserTimedMessages _ -> active
  SetContactTimedMessages _ _ -> active
  SetGroupTimedMessages _ _ -> active
  SetLocalDeviceName _ -> mempty
  ListRemoteHosts -> mempty
  StartRemoteHost {} -> mempty
  SwitchRemoteHost _ -> mempty
  StopRemoteHost _ -> mempty
  DeleteRemoteHost _ -> mempty
  StoreRemoteFile {} -> mempty
  GetRemoteFile {} -> mempty
  ConnectRemoteCtrl {} -> mempty
  FindKnownRemoteCtrl -> mempty
  ConfirmRemoteCtrl _ -> mempty
  VerifyRemoteCtrlSession {} -> mempty
  ListRemoteCtrls -> mempty
  StopRemoteCtrl -> mempty
  DeleteRemoteCtrl _ -> mempty
  APIUploadStandaloneFile _ _ -> mempty
  APIDownloadStandaloneFile {} -> mempty
  APIStandaloneFileInfo _ -> mempty
  QuitChat -> mempty
  ShowVersion -> mempty
  DebugLocks -> mempty
  DebugEvent _ -> mempty
  GetAgentSubsTotal _ -> mempty
  GetAgentServersSummary _ -> mempty
  ResetAgentServersStats -> mempty
  GetAgentSubs -> mempty
  GetAgentSubsDetails -> mempty
  GetAgentWorkers -> mempty
  GetAgentWorkersDetails -> mempty
  GetAgentQueuesInfo -> mempty
  CustomChatCommand _ -> active
  where
    active = foldMap touchProfile activeUserId
    contact contactId = touchChats [ChatKey CTDirect contactId]
    group groupId = touchChats [ChatKey CTGroup groupId]
    connection connId = touchChats [ChatKey CTContactConnection connId]
    refChats ChatRef {chatType, chatId} = touchChats [ChatKey chatType chatId]
    sendRefChats = \case
      SRDirect contactId -> contact contactId
      SRGroup groupId _ _ -> group groupId
    receiptChats UserMsgReceiptSettings {clearOverrides}
      | clearOverrides = TAll
      | otherwise = mempty

data SendRef
  = SRDirect ContactId
  | SRGroup GroupId (Maybe GroupChatScope) ShowGroupAsSender
  deriving (Eq, Show)

data ChatPagination
  = CPLast {count :: Int}
  | CPAfter {chatItemId :: ChatItemId, count :: Int}
  | CPBefore {chatItemId :: ChatItemId, count :: Int}
  | CPAround {chatItemId :: ChatItemId, count :: Int}
  | CPInitial {count :: Int}
  deriving (Show)

data PaginationByTime
  = PTLast {count :: Int}
  | PTAfter UTCTime Int
  | PTBefore UTCTime Int
  deriving (Show)

data ChatListQuery
  = CLQFilters {favorite :: Bool, unread :: Bool}
  | CLQSearch {search :: String}
  deriving (Show)

clqNoFilters :: ChatListQuery
clqNoFilters = CLQFilters {favorite = False, unread = False}

data ChatDeleteMode
  = CDMFull {notify :: Bool} -- delete both contact and conversation
  | CDMEntity {notify :: Bool} -- delete contact (connection), keep conversation
  | CDMMessages -- delete conversation, keep contact - can be re-opened from Contacts view
  | CDMArchive
  deriving (Eq, Show)

data ConnectionPlan
  = CPInvitationLink {invitationLinkPlan :: InvitationLinkPlan}
  | CPContactAddress {contactAddressPlan :: ContactAddressPlan, nameChange :: Maybe NameChange}
  | CPGroupLink {groupLinkPlan :: GroupLinkPlan, nameChange :: Maybe NameChange}
  | CPError {chatError :: ChatError}
  deriving (Show)

data NameChange
  = NCLapsed {nameWarning :: NameWarning}
  | NCMoved {knownChat :: AChatInfo}
  deriving (Show)

data NameWarning
  = NWExpired {expiredAt :: UTCTime, graceUntil :: Maybe UTCTime}
  | NWAvailable {price :: NamePrice}
  | NWReservedForCommunity
  | NWNotRegistered
  deriving (Eq, Show)

data NamePrice = NamePrice {amount :: USDCents, years :: Int}
  deriving (Eq, Show)

data InvitationLinkPlan
  = ILPOk {contactSLinkData_ :: Maybe ContactShortLinkData, ownerVerification :: Maybe OwnerVerification}
  | ILPOwnLink
  | ILPConnecting {contact_ :: Maybe Contact}
  | ILPKnown {contact :: Contact}
  deriving (Show)

data ContactAddressPlan
  = CAPOk {contactSLinkData_ :: Maybe ContactShortLinkData, ownerVerification :: Maybe OwnerVerification}
  | CAPOwnLink
  | CAPConnectingConfirmReconnect
  | CAPConnectingProhibit {contact :: Contact}
  | CAPKnown {contact :: Contact}
  | CAPContactViaAddress {contact :: Contact}
  | CAPLinkNotice {expiresAt :: Maybe UTCTime, contactSLinkData_ :: Maybe ContactShortLinkData}
  deriving (Show)

data GroupLinkPlan
  = GLPOk {groupSLinkInfo_ :: Maybe GroupShortLinkInfo, groupSLinkData_ :: Maybe GroupShortLinkData, ownerVerification :: Maybe OwnerVerification}
  | GLPOwnLink {groupInfo :: GroupInfo}
  | GLPConnectingConfirmReconnect
  | GLPConnectingProhibit {groupInfo_ :: Maybe GroupInfo}
  | GLPKnown {groupInfo :: GroupInfo, groupUpdated :: Bool, ownerVerification :: Maybe OwnerVerification, linkOwners :: ListDef GroupLinkOwner}
  | GLPNoRelays {groupSLinkData_ :: Maybe GroupShortLinkData}
  | GLPUpdateRequired {groupSLinkData_ :: Maybe GroupShortLinkData}
  | GLPLinkNotice {expiresAt :: Maybe UTCTime}
  deriving (Show)

data GroupLinkOwner = GroupLinkOwner
  { memberId :: MemberId,
    memberKey :: C.PublicKeyEd25519
  }
  deriving (Show)

data OwnerVerification
  = OVVerified
  | OVFailed {reason :: Text}
  deriving (Show)

data GroupOwnerContact = GroupOwnerContact
  { contactId :: ContactId,
    memberId :: MemberId
  }
  deriving (Show)

type DirectLink = Bool

data GroupShortLinkInfo = GroupShortLinkInfo
  { direct :: Bool,
    groupRelays :: [ShortLinkContact],
    publicGroupId :: Maybe B64UrlByteString
  }
  deriving (Show)

connectionPlanProceed :: ConnectionPlan -> Bool
connectionPlanProceed = \case
  CPInvitationLink ilp -> case ilp of
    ILPOk {} -> True
    ILPOwnLink -> True
    _ -> False
  CPContactAddress _ (Just NCLapsed {}) -> False
  CPContactAddress cap _ -> case cap of
    CAPOk {} -> True
    CAPOwnLink -> True
    CAPConnectingConfirmReconnect -> True
    CAPContactViaAddress _ -> True
    _ -> False
  CPGroupLink _ (Just NCLapsed {}) -> False
  CPGroupLink glp _ -> case glp of
    GLPOk {} -> True
    GLPOwnLink _ -> True
    GLPConnectingConfirmReconnect -> True
    GLPNoRelays _ -> False
    GLPUpdateRequired _ -> False
    _ -> False
  CPError _ -> True

connectionPlanOwnLink :: ConnectionPlan -> Bool
connectionPlanOwnLink = \case
  CPContactAddress CAPOwnLink _ -> True
  CPGroupLink GLPOwnLink {} _ -> True
  _ -> False

data ForwardConfirmation
  = FCFilesNotAccepted {fileIds :: [FileTransferId]}
  | FCFilesInProgress {filesCount :: Int}
  | FCFilesMissing {filesCount :: Int}
  | FCFilesFailed {filesCount :: Int}
  deriving (Show)

newtype UserPwd = UserPwd {unUserPwd :: Text}
  deriving (Eq, Show)

instance FromJSON UserPwd where
  parseJSON v = UserPwd <$> parseJSON v

instance ToJSON UserPwd where
  toJSON (UserPwd p) = toJSON p
  toEncoding (UserPwd p) = toEncoding p

newtype AgentQueueId = AgentQueueId QueueId
  deriving (Eq, Show)

instance StrEncoding AgentQueueId where
  strEncode (AgentQueueId qId) = strEncode qId
  strDecode s = AgentQueueId <$> strDecode s
  strP = AgentQueueId <$> strP

instance FromJSON AgentQueueId where
  parseJSON = strParseJSON "AgentQueueId"

instance ToJSON AgentQueueId where
  toJSON = strToJSON
  toEncoding = strToJEncoding

data ArchiveConfig = ArchiveConfig {archivePath :: FilePath, disableCompression :: Maybe Bool, parentTempDirectory :: Maybe FilePath}
  deriving (Show)

data DBEncryptionConfig = DBEncryptionConfig {currentKey :: DBEncryptionKey, newKey :: DBEncryptionKey, keepKey :: Maybe Bool}
  deriving (Show)

newtype DBEncryptionKey = DBEncryptionKey ScrubbedBytes
  deriving (Show)

instance IsString DBEncryptionKey where fromString = parseString $ parseAll strP

instance StrEncoding DBEncryptionKey where
  strEncode (DBEncryptionKey s) = BA.convert s
  strP = DBEncryptionKey . BA.convert <$> A.takeWhile (\c -> c /= ' ' && ord c >= 0x21 && ord c <= 0x7E)

instance FromJSON DBEncryptionKey where
  parseJSON = strParseJSON "DBEncryptionKey"

data AppFilePathsConfig = AppFilePathsConfig
  { appFilesFolder :: FilePath,
    appTempFolder :: FilePath,
    appAssetsFolder :: FilePath,
    appRemoteHostsFolder :: Maybe FilePath
  }
  deriving (Show)

data SimpleNetCfg = SimpleNetCfg
  { socksProxy :: Maybe SocksProxyWithAuth,
    socksMode :: SocksMode,
    hostMode :: HostMode,
    requiredHostMode :: Bool,
    smpProxyMode_ :: Maybe SMPProxyMode,
    smpProxyFallback_ :: Maybe SMPProxyFallback,
    smpWebPortServers :: SMPWebPortServers,
    tcpTimeout_ :: Maybe Int,
    logTLSErrors :: Bool
  }
  deriving (Show)

defaultSimpleNetCfg :: SimpleNetCfg
defaultSimpleNetCfg =
  SimpleNetCfg
    { socksProxy = Nothing,
      socksMode = SMAlways,
      hostMode = HMOnionViaSocks,
      requiredHostMode = False,
      smpProxyMode_ = Nothing,
      smpProxyFallback_ = Nothing,
      smpWebPortServers = SWPPreset,
      tcpTimeout_ = Nothing,
      logTLSErrors = False
    }

data ConnSubResult = ConnSubResult
  { agentConnId :: AgentConnId,
    connSubError :: Maybe ChatError
  }
  deriving (Show)

data UserProfileUpdateSummary = UserProfileUpdateSummary
  { updateSuccesses :: Int,
    updateFailures :: Int,
    changedContacts :: [Contact]
  }
  deriving (Show)

data ComposedMessage = ComposedMessage
  { fileSource :: Maybe CryptoFile,
    quotedItemId :: Maybe ChatItemId,
    msgContent :: MsgContent,
    mentions :: Map MemberName GroupMemberId,
    priority :: MsgPriority
  }
  deriving (Show)

data UpdatedMessage = UpdatedMessage
  { msgContent :: MsgContent,
    mentions :: Map MemberName GroupMemberId,
    priority :: MsgPriority
  }
  deriving (Show)

data ChatTagData = ChatTagData
  { emoji :: Maybe Text,
    text :: Text
  }
  deriving (Show)

instance FromJSON ChatTagData where
  parseJSON (J.Object v) = ChatTagData <$> v .:? "emoji" <*> v .: "text"
  parseJSON invalid = JT.prependFailure "bad ChatTagData, " (JT.typeMismatch "Object" invalid)

data NtfConn = NtfConn
  { user :: User,
    agentConnId :: AgentConnId,
    agentDbQueueId :: Int64,
    connEntity :: ConnectionEntity,
    -- Decrypted ntf meta of the expected message (the one notification was sent for).
    -- Nothing means it failed to decrypt or to decode, we can still show event for entity
    expectedMsg_ :: Maybe NtfMsgInfo
  }
  deriving (Show)

-- msgTs is broker message timestamp, it is used in ConnMsgReq / APIGetConnNtfMessages
-- to set it as last connection message in case queue is empty
data NtfMsgInfo = NtfMsgInfo {msgId :: Text, msgTs :: UTCTime}
  deriving (Show)

data RcvNtfMsgInfo
  = RNMInfo {ntfMsgInfo :: Maybe NtfMsgInfo}
  | RNMError {ntfMsgError :: AgentErrorType}
  deriving (Show)

receivedMsgInfo :: Either AgentErrorType (Maybe SMPMsgMeta) -> RcvNtfMsgInfo
receivedMsgInfo = \case
  Right msgMeta_ -> RNMInfo $ (\SMPMsgMeta {msgId, msgTs} -> ntfMsgInfo_ msgId msgTs) <$> msgMeta_
  Left e -> RNMError e

expectedMsgInfo :: NMsgMeta -> NtfMsgInfo
expectedMsgInfo NMsgMeta {msgId, msgTs} = ntfMsgInfo_ msgId msgTs

ntfMsgInfo_ :: MsgId -> SystemTime -> NtfMsgInfo
ntfMsgInfo_ msgId msgTs = NtfMsgInfo {msgId = decodeLatin1 $ strEncode msgId, msgTs = systemToUTCTime msgTs}

-- Acknowledged message info - used to correlate with expected message
data NtfMsgAckInfo = NtfMsgAckInfo {msgId :: Text, msgTs_ :: Maybe UTCTime}
  deriving (Show)

ntfMsgAckInfo :: MsgId -> Maybe UTCTime -> NtfMsgAckInfo
ntfMsgAckInfo msgId msgTs_ = NtfMsgAckInfo {msgId = decodeLatin1 $ strEncode msgId, msgTs_}

crNtfToken :: (DeviceToken, NtfTknStatus, NotificationsMode, NtfServer) -> ChatResponse
crNtfToken (token, status, ntfMode, ntfServer) = CRNtfToken {token, status, ntfMode, ntfServer}

data SwitchProgress = SwitchProgress
  { queueDirection :: QueueDirection,
    switchPhase :: SwitchPhase,
    connectionStats :: ConnectionStats
  }
  deriving (Show)

data RatchetSyncProgress = RatchetSyncProgress
  { ratchetSyncStatus :: RatchetSyncState,
    connectionStats :: ConnectionStats
  }
  deriving (Show)

data ParsedServerAddress = ParsedServerAddress
  { serverAddress :: Maybe ServerAddress,
    parseError :: String
  }
  deriving (Show)

data ServerAddress = ServerAddress
  { serverProtocol :: AProtocolType,
    hostnames :: NonEmpty String,
    port :: String,
    keyHash :: String,
    basicAuth :: String
  }
  deriving (Show)

data TimedMessagesEnabled
  = TMEEnableSetTTL Int
  | TMEEnableKeepTTL
  | TMEDisableKeepTTL
  deriving (Show)

tmeToPref :: Maybe Int -> TimedMessagesEnabled -> TimedMessagesPreference
tmeToPref currentTTL tme = uncurry TimedMessagesPreference $ case tme of
  TMEEnableSetTTL ttl -> (FAYes, Just ttl)
  TMEEnableKeepTTL -> (FAYes, currentTTL)
  TMEDisableKeepTTL -> (FANo, currentTTL)

data ChatItemDeletion = ChatItemDeletion
  { deletedChatItem :: AChatItem,
    toChatItem :: Maybe AChatItem
  }
  deriving (Show)

data ServiceSubEvent
  = ServiceSubUp {serviceError :: Maybe Text, queueCount :: Int64}
  | ServiceSubDown {queueCount :: Int64}
  | ServiceSubAll
  | ServiceSubEnd {queueCount :: Int64}
  deriving (Show)
  
data ChatLogLevel = CLLDebug | CLLInfo | CLLWarning | CLLError | CLLImportant
  deriving (Eq, Ord, Show)

data CoreVersionInfo = CoreVersionInfo
  { version :: String,
    simplexmqVersion :: String,
    simplexmqCommit :: String
  }
  deriving (Show)

#if !defined(dbPostgres)
data SlowSQLQuery = SlowSQLQuery
  { query :: Text,
    queryStats :: SlowQueryStats
  }
  deriving (Show)
#endif

data ChatError
  = ChatError {errorType :: ChatErrorType}
  | ChatErrorAgent {agentError :: AgentErrorType, agentConnId :: AgentConnId, connectionEntity_ :: Maybe ConnectionEntity}
  | ChatErrorStore {storeError :: StoreError}
  | ChatErrorDatabase {databaseError :: DatabaseError}
  | ChatErrorRemoteCtrl {remoteCtrlError :: RemoteCtrlError}
  | ChatErrorRemoteHost {rhKey :: RHKey, remoteHostError :: RemoteHostError}
  deriving (Show, Exception)

-- why a resolved SimpleX name could not be used (the name itself resolved; an unregistered name is the agent's NAME NOT_FOUND)
data SimplexDomainError
  = SDENoValidLink -- the name's record has no usable contact/channel link
  | SDEUnknownDomain -- the resolved link's profile has no name, or a different name
  | SDENameWarning {nameWarning :: NameWarning}
  deriving (Eq, Show)

-- | Why acquiring a badge failed, for a code and for a store purchase alike.
data BadgeRedeemError
  = BREInvalidCode -- format or check character
  | BREInvalidReceipt -- names no transaction, or is not a store payment
  | BREServiceNotConfigured
  | BREBadgeActive
  | BREStorePurchaseOpen -- a store receipt held for this profile may still be credited
  | BREServiceError {serviceError :: StoreServiceErrorCode}
  | BREInvalidResponse {message :: String}
  | BREUnknownKeyIndex
  | BRECredentialNotVerified
  deriving (Eq, Show)

data ChatErrorType
  = CENoActiveUser
  | CENoConnectionUser {agentConnId :: AgentConnId}
  | CENoSndFileUser {agentSndFileId :: AgentSndFileId}
  | CENoRcvFileUser {agentRcvFileId :: AgentRcvFileId}
  | CEUserUnknown
  | CEUserExists {contactName :: ContactName}
  | CEChatRelayExists
  | CEDifferentActiveUser {commandUserId :: UserId, activeUserId :: UserId}
  | CECantDeleteActiveUser {userId :: UserId}
  | CECantDeleteLastUser {userId :: UserId}
  | CECantHideLastUser {userId :: UserId}
  | CEHiddenUserAlwaysMuted {userId :: UserId}
  | CEEmptyUserPassword {userId :: UserId}
  | CEUserAlreadyHidden {userId :: UserId}
  | CEUserNotHidden {userId :: UserId}
  | CEInvalidDisplayName {displayName :: Text, validName :: Text}
  | CEChatNotStarted
  | CEChatNotStopped
  | CEChatStoreChanged
  | CEInvalidConnReq
  | CESimplexDomainNotReady {simplexDomain :: SimplexDomain, simplexDomainError :: SimplexDomainError}
  | CENotResolvedLocally -- a name or link is not a known chat in the local store and online resolution is off (PRMNever)
  | CEUnsupportedConnReq
  | CEInvalidChatMessage {connection :: Connection, msgMeta :: Maybe MsgMetaJSON, messageData :: Text, message :: String}
  | CEConnReqMessageProhibited
  | CELinkNotice {expiresAt :: Maybe UTCTime}
  | CEContactNotFound {contactName :: ContactName, suspectedMember :: Maybe (GroupInfo, GroupMember)}
  | CEContactNotReady {contact :: Contact}
  | CEContactNotActive {contact :: Contact}
  | CEContactDisabled {contact :: Contact}
  | CEConnectionDisabled {connection :: Connection}
  | CEGroupUserRole {groupInfo :: GroupInfo, requiredRole :: GroupMemberRole}
  | CEGroupMemberInitialRole {groupInfo :: GroupInfo, initialRole :: GroupMemberRole}
  | CEContactIncognitoCantInvite
  | CEGroupIncognitoCantInvite
  | CEGroupContactRole {contactName :: ContactName}
  | CEGroupDuplicateMember {contactName :: ContactName}
  | CEGroupDuplicateMemberId
  | CEGroupNotJoined {groupInfo :: GroupInfo}
  | CEGroupMemberNotActive
  | CECantBlockMemberForSelf {groupInfo :: GroupInfo, member :: GroupMember, setShowMessages :: Bool}
  | CEGroupMemberUserRemoved
  | CEGroupMemberNotFound
  | CEGroupCantResendInvitation {groupInfo :: GroupInfo, contactName :: ContactName}
  | CEGroupInternal {message :: String}
  | CEFileNotFound {message :: String}
  | CEFileSize {filePath :: FilePath}
  | CEFileAlreadyReceiving {message :: String}
  | CEFileCancelled {message :: String}
  | CEFileCancel {fileId :: FileTransferId, message :: String}
  | CEFileAlreadyExists {filePath :: FilePath}
  | CEFileWrite {filePath :: FilePath, message :: String}
  | CEFileSend {fileId :: FileTransferId, agentError :: AgentErrorType}
  | CEFileRcvChunk {message :: String}
  | CEFileInternal {message :: String}
  | CEFileImageType {filePath :: FilePath}
  | CEFileImageSize {filePath :: FilePath}
  | CEFileNotReceived {fileId :: FileTransferId}
  | CEFileNotApproved {fileId :: FileTransferId, unknownServers :: [XFTPServer]}
  | CEFallbackToSMPProhibited {fileId :: FileTransferId}
  | CEInlineFileProhibited {fileId :: FileTransferId}
  | CEInvalidForward
  | CEInvalidChatItemUpdate
  | CEInvalidChatItemDelete
  | CEHasCurrentCall
  | CENoCurrentCall
  | CECallContact {contactId :: Int64}
  | CECallState {currentCallState :: CallStateTag}
  | CEDirectMessagesProhibited {direction :: MsgDirection, contact :: Contact}
  | CEAgentVersion
  | CEAgentNoSubResult {agentConnId :: AgentConnId}
  | CECommandError {message :: String}
  | CEBadgeRedeemError {badgeRedeemError :: BadgeRedeemError}
  | CEServerProtocol {serverProtocol :: AProtocolType}
  | CEAgentCommandError {message :: String}
  | CEInvalidFileDescription {message :: String}
  | CEConnectionIncognitoChangeProhibited
  | CEConnectionUserChangeProhibited
  | CEPeerChatVRangeIncompatible
  | CERelayTestError {message :: String}
  | CEWindowNotFound {windowId :: WindowId}
  | CEInternalError {message :: String}
  | CEException {message :: String}
  deriving (Show, Exception)

data DatabaseError
  = DBErrorEncrypted
  | DBErrorPlaintext
  | DBErrorNoFile {dbFile :: String}
  | DBErrorExport {sqliteError :: SQLiteError}
  | DBErrorOpen {sqliteError :: SQLiteError}
  deriving (Show, Exception)

data SQLiteError = SQLiteErrorNotADatabase | SQLiteError {dbError :: String}
  deriving (Show, Exception)

throwDBError :: DatabaseError -> CM ()
throwDBError = throwError . ChatErrorDatabase

chatErrorAgent :: AgentErrorType -> ChatError
chatErrorAgent e = ChatErrorAgent e (AgentConnId B.empty) Nothing

-- TODO review errors, some of it can be covered by HTTP2 errors
data RemoteHostError
  = RHEMissing -- No remote session matches this identifier
  | RHEInactive -- A session exists, but not active
  | RHEBusy -- A session is already running
  | RHETimeout
  | RHEBadState -- Illegal state transition
  | RHEBadVersion {appVersion :: AppVersion}
  | RHELocalCommand -- Command not allowed for remote execution
  | RHEDisconnected {reason :: Text} -- TODO should be sent when disconnected?
  | RHEProtocolError RemoteProtocolError
  deriving (Show, Exception)

data RemoteHostStopReason
  = RHSRConnectionFailed {chatError :: ChatError}
  | RHSRCrashed {chatError :: ChatError}
  | RHSRDisconnected
  deriving (Show, Exception)

-- TODO review errors, some of it can be covered by HTTP2 errors
data RemoteCtrlError
  = RCEInactive -- No session is running
  | RCEBadState -- A session is in a wrong state for the current operation
  | RCEBusy -- A session is already running
  | RCETimeout
  | RCENoKnownControllers -- No previously-contacted controllers to discover
  | RCEBadController -- Attempting to confirm a found controller with another ID
  | -- | A session disconnected by a controller
    RCEDisconnected {remoteCtrlId :: RemoteCtrlId, reason :: Text}
  | RCEBadInvitation
  | RCEBadVersion {appVersion :: AppVersion}
  | RCEHTTP2Error {http2Error :: Text} -- TODO currently not used
  | RCEProtocolError {protocolError :: RemoteProtocolError}
  deriving (Show, Exception)

data RemoteCtrlStopReason
  = RCSRDiscoveryFailed {chatError :: ChatError}
  | RCSRConnectionFailed {chatError :: ChatError}
  | RCSRSetupFailed {chatError :: ChatError}
  | RCSRDisconnected
  deriving (Show, Exception)

data ArchiveError
  = AEImport {importError :: String}
  | AEFileError {file :: String, fileError :: String}
  deriving (Show, Exception)

instance AnyError ChatError where
  fromSomeException = ChatError . CEException . show
  {-# INLINE fromSomeException #-}

-- | Host (mobile) side of transport to process remote commands and forward notifications
data RemoteCtrlSession
  = RCSessionStarting
  | RCSessionSearching
      { action :: Async (),
        foundCtrl :: TMVar (RemoteCtrl, RCVerifiedInvitation)
      }
  | RCSessionConnecting
      { remoteCtrlId_ :: Maybe RemoteCtrlId,
        rcsClient :: RCCtrlClient,
        rcsWaitSession :: Async (),
        ctrlAppInfo :: CtrlAppInfo
      }
  | RCSessionPendingConfirmation
      { remoteCtrlId_ :: Maybe RemoteCtrlId,
        ctrlDeviceName :: Text,
        rcsClient :: RCCtrlClient,
        tls :: TLS 'TClient,
        sessionCode :: Text,
        rcsWaitSession :: Async (),
        rcsWaitConfirmation :: TMVar (Either RCErrorType (RCCtrlSession, RCCtrlPairing)),
        ctrlAppInfo :: CtrlAppInfo
      }
  | RCSessionConnected
      { remoteCtrlId :: RemoteCtrlId,
        rcsClient :: RCCtrlClient,
        tls :: TLS 'TClient,
        rcsSession :: RCCtrlSession,
        http2Server :: Async (),
        remoteOutputQ :: TBQueue (Either ChatError ChatEvent),
        ctrlAppInfo :: CtrlAppInfo
      }

data RemoteCtrlSessionState
  = RCSStarting
  | RCSSearching
  | RCSConnecting
  | RCSPendingConfirmation {sessionCode :: Text}
  | RCSConnected {sessionCode :: Text}
  deriving (Show)

rcsSessionState :: RemoteCtrlSession -> RemoteCtrlSessionState
rcsSessionState = \case
  RCSessionStarting -> RCSStarting
  RCSessionSearching {} -> RCSSearching
  RCSessionConnecting {} -> RCSConnecting
  RCSessionPendingConfirmation {tls} -> RCSPendingConfirmation {sessionCode = tlsSessionCode tls}
  RCSessionConnected {tls} -> RCSConnected {sessionCode = tlsSessionCode tls}

-- | UI-accessible remote controller information
data RemoteCtrlInfo = RemoteCtrlInfo
  { remoteCtrlId :: RemoteCtrlId,
    ctrlDeviceName :: Text,
    sessionState :: Maybe RemoteCtrlSessionState
  }
  deriving (Show)

type CM' a = ReaderT ChatController IO a

type CM a = ExceptT ChatError (ReaderT ChatController IO) a

chatReadVar :: (ChatController -> TVar a) -> CM a
chatReadVar = lift . chatReadVar'
{-# INLINE chatReadVar #-}

chatReadVar' :: (ChatController -> TVar a) -> CM' a
chatReadVar' f = asks f >>= readTVarIO
{-# INLINE chatReadVar' #-}

chatWriteVar :: (ChatController -> TVar a) -> a -> CM ()
chatWriteVar f = lift . chatWriteVar' f
{-# INLINE chatWriteVar #-}

chatWriteVar' :: (ChatController -> TVar a) -> a -> CM' ()
chatWriteVar' f value = asks f >>= atomically . (`writeTVar` value)
{-# INLINE chatWriteVar' #-}

chatModifyVar :: (ChatController -> TVar a) -> (a -> a) -> CM ()
chatModifyVar f = lift . chatModifyVar' f
{-# INLINE chatModifyVar #-}

chatModifyVar' :: (ChatController -> TVar a) -> (a -> a) -> CM' ()
chatModifyVar' f newValue = asks f >>= atomically . (`modifyTVar'` newValue)
{-# INLINE chatModifyVar' #-}

onChatError :: CM a -> CM b -> CM a
a `onChatError` onErr = a `catchAllErrors` \e -> onErr >> throwError e
{-# INLINE onChatError #-}

throwCmdError :: String -> CM a
throwCmdError = throwError . ChatError . CECommandError
{-# INLINE throwCmdError #-}

chatCmdError :: String -> Either ChatError ChatResponse
chatCmdError = Left . ChatError . CECommandError
{-# INLINE chatCmdError #-}

throwChatError :: ChatErrorType -> CM a
throwChatError = throwError . ChatError
{-# INLINE throwChatError #-}

toViewTE :: TerminalEvent -> CM ()
toViewTE = toView . CEvtTerminalEvent
{-# INLINE toViewTE #-}

-- | Emit local events.
toView :: ChatEvent -> CM ()
toView = lift . toView'
{-# INLINE toView #-}

toView' :: ChatEvent -> CM' ()
toView' = toView_ . Right
{-# INLINE toView' #-}

eToView :: ChatError -> CM ()
eToView = lift . eToView'
{-# INLINE eToView #-}

eToView' :: ChatError -> CM' ()
eToView' = toView_ . Left
{-# INLINE eToView' #-}

toView_ :: Either ChatError ChatEvent -> CM' ()
toView_ ev = do
  cc@ChatController {outputQ = localQ, remoteCtrlSession = session, config = ChatConfig {chatHooks}} <- ask
  event <- case eventHook chatHooks of
    Just hook -> liftIO $ hook cc ev
    Nothing -> pure ev
  atomically $ do
    markWindows cc $ either (const mempty) eventChats event
    readTVar session >>= \case
      Just (_, RCSessionConnected {remoteOutputQ})
        | either (const True) allowRemoteEvent event -> writeTBQueue remoteOutputQ event
      -- TODO potentially, it should hold some events while connecting
      _ -> writeTBQueue localQ (Nothing, event)

touchWindows :: Touched -> CM' ()
touchWindows touched = ask >>= \cc -> atomically $ markWindows cc touched

markWindows :: ChatController -> Touched -> STM ()
markWindows ChatController {windows, uiVersion} touched = do
  ws <- readTVar windows
  unless (M.null ws || touched == mempty) $ do
    modifyTVar' uiVersion $ \(UIVersion v) -> UIVersion (v + 1)
    forM_ ws $ \Window {spec = WindowSpec {userId}, dirty} -> modifyTVar' dirty $ markDirty userId touched

withStore' :: (DB.Connection -> IO a) -> CM a
withStore' action = withStore $ liftIO . action
{-# INLINE withStore' #-}

withFastStore' :: (DB.Connection -> IO a) -> CM a
withFastStore' action = withFastStore $ liftIO . action
{-# INLINE withFastStore' #-}

withStore :: (DB.Connection -> ExceptT StoreError IO a) -> CM a
withStore = withStorePriority False
{-# INLINE withStore #-}

withFastStore :: (DB.Connection -> ExceptT StoreError IO a) -> CM a
withFastStore = withStorePriority True
{-# INLINE withFastStore #-}

withStorePriority :: Bool -> (DB.Connection -> ExceptT StoreError IO a) -> CM a
withStorePriority priority action = do
  ChatController {chatStore} <- ask
  liftIOEither $ withTransactionPriority chatStore priority (runExceptT . withExceptT ChatErrorStore . action) `catchOwn'` handleDBErrors

withStoreIsolation' :: IsolationLevel -> (DB.Connection -> IO a) -> CM a
withStoreIsolation' isolation action = do
  ChatController {chatStore} <- ask
  liftIOEither $ withTransactionIsolation chatStore isolation (fmap Right . action) `catchOwn'` handleDBErrors

withStoreBatch :: Traversable t => (DB.Connection -> t (IO (Either ChatError a))) -> CM' (t (Either ChatError a))
withStoreBatch actions = do
  ChatController {chatStore} <- ask
  liftIO $ withTransaction chatStore $ mapM (`catchOwn'` handleDBErrors) . actions

handleDBErrors :: E.SomeException -> IO (Either ChatError a)
handleDBErrors e = pure $ Left $ ChatErrorStore $ case E.fromException e of
  Just (e' :: SQLError) ->
#if defined(dbPostgres)
    SEDBException $ show e'
#else
    let se = SQL.sqlError e'
        busy = se == SQL.ErrorBusy || se == SQL.ErrorLocked
     in (if busy then SEDBBusyError else SEDBException) $ show e'
#endif
  Nothing -> SEDBException $ show e

withStoreBatch' :: Traversable t => (DB.Connection -> t (IO a)) -> CM' (t (Either ChatError a))
withStoreBatch' actions = withStoreBatch $ fmap (fmap Right) . actions

withAgent :: (AgentClient -> ExceptT AgentErrorType IO a) -> CM a
withAgent action =
  asks smpAgent
    >>= liftIO . runExceptT . action
    >>= liftEither . first chatErrorAgent

withAgent' :: (AgentClient -> IO a) -> CM' a
withAgent' action = asks smpAgent >>= liftIO . action

$(JQ.deriveJSON (enumJSON $ dropPrefix "HS") ''HelpSection)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "CLQ") ''ChatListQuery)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "OV") ''OwnerVerification)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "ILP") ''InvitationLinkPlan)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "CAP") ''ContactAddressPlan)

$(JQ.deriveJSON defaultJSON ''GroupShortLinkInfo)

$(JQ.deriveJSON defaultJSON ''GroupLinkOwner)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "GLP") ''GroupLinkPlan)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "FC") ''ForwardConfirmation)

$(JQ.deriveJSON defaultJSON ''NamePrice)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "NW") ''NameWarning)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "SDE") ''SimplexDomainError)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "BRE") ''BadgeRedeemError)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "CE") ''ChatErrorType)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "RHE") ''RemoteHostError)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "RCE") ''RemoteCtrlError)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "SQLite") ''SQLiteError)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "DB") ''DatabaseError)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "Chat") ''ChatError)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "NC") ''NameChange)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "CP") ''ConnectionPlan)

$(JQ.deriveJSON defaultJSON ''AppFilePathsConfig)

$(JQ.deriveJSON defaultJSON ''ConnSubResult)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "AE") ''ArchiveError)

$(JQ.deriveJSON defaultJSON ''UserProfileUpdateSummary)

$(JQ.deriveJSON defaultJSON ''NtfMsgInfo)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "RNM") ''RcvNtfMsgInfo)

$(JQ.deriveJSON defaultJSON ''NtfConn)

$(JQ.deriveJSON defaultJSON ''NtfMsgAckInfo)

$(JQ.deriveJSON defaultJSON ''SwitchProgress)

$(JQ.deriveJSON defaultJSON ''RatchetSyncProgress)

$(JQ.deriveJSON defaultJSON ''DeletedRcvQueue)

$(JQ.deriveJSON defaultJSON ''ServerAddress)

$(JQ.deriveJSON defaultJSON ''ParsedServerAddress)

$(JQ.deriveJSON defaultJSON ''ChatItemDeletion)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "ServiceSub") ''ServiceSubEvent)

$(JQ.deriveJSON defaultJSON ''CoreVersionInfo)

#if !defined(dbPostgres)
$(JQ.deriveJSON defaultJSON ''SlowSQLQuery)
#endif

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "RCS") ''RemoteCtrlSessionState)

$(JQ.deriveJSON defaultJSON ''RemoteCtrlInfo)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "RCSR") ''RemoteCtrlStopReason)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "RHSR") ''RemoteHostStopReason)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "TE") ''TerminalEvent)

$(JQ.deriveJSON defaultJSON ''RelayConnectionResult)

$(JQ.deriveJSON defaultJSON ''AddRelayResult)

$(JQ.deriveJSON (enumJSON $ dropPrefix "RTS") ''RelayTestStep)

$(JQ.deriveJSON defaultJSON ''RelayTestFailure)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "CR") ''ChatResponse)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "CEvt") ''ChatEvent)

$(JQ.deriveFromJSON defaultJSON ''ArchiveConfig)

$(JQ.deriveFromJSON defaultJSON ''DBEncryptionConfig)

$(JQ.deriveToJSON defaultJSON ''ComposedMessage)

instance FromJSON ComposedMessage where
  parseJSON (J.Object v) = do
    fileSource <-
      (v .:? "fileSource") >>= \case
        Nothing -> CF.plain <$$> (v .:? "filePath")
        f -> pure f
    quotedItemId <- v .:? "quotedItemId"
    msgContent <- v .: "msgContent"
    mentions <- fromMaybe M.empty <$> v .:? "mentions"
    priority <- fromMaybe MPNormal <$> v .:? "priority"
    pure ComposedMessage {fileSource, quotedItemId, msgContent, mentions, priority}
  parseJSON invalid =
    JT.prependFailure "bad ComposedMessage, " (JT.typeMismatch "Object" invalid)

$(JQ.deriveJSON defaultJSON ''UpdatedMessage)

$(JQ.deriveToJSON defaultJSON ''ChatTagData)
