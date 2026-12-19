{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -fno-warn-ambiguous-fields #-}

module Simplex.Chat.Library.Commands where

import Control.Applicative (optional, (<|>))
import Control.Concurrent.STM (retry)
import Control.Logger.Simple
import Control.Monad
import Control.Monad.Except
import Control.Monad.IO.Unlift
import Control.Monad.Reader
import qualified Data.Aeson as J
import qualified Data.Aeson.KeyMap as KM
import Data.Attoparsec.ByteString.Char8 (Parser)
import qualified Data.Attoparsec.ByteString.Char8 as A
import qualified Data.Attoparsec.Combinator as A
import qualified Data.ByteString.Base64 as B64
import Data.ByteString.Char8 (ByteString)
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.Char
import Data.Constraint (Dict (..))
import Data.Either (fromRight, partitionEithers, rights)
import Data.Foldable (foldr')
import Data.Functor (($>), (<&>))
import Data.Functor.Identity (Identity (..), runIdentity)
import Data.Int (Int64)
import Data.List (dropWhileEnd, find, foldl', isSuffixOf, partition, sortOn, zipWith4)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as L
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Ord (Down (..))
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1, decodeUtf8', encodeUtf8)
import Data.Time (NominalDiffTime, addUTCTime, defaultTimeLocale, formatTime)
import Data.Word (Word32, Word64)
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime, nominalDay)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Type.Equality
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as V4
import Simplex.Chat.Library.Subscriber
import Crypto.Random (ChaChaDRG)
import Simplex.Messaging.Session (SessionVar (..), withGetSessVar')
import Simplex.Chat.Badges (BadgeCredential (..), BadgeInfo (..), BadgeMasterKey, BadgeType (..), LocalBadge (..), ProofPresHeader (..), badgeGraceInterval, badgeServerCredential, mkBadgeStatus, maxSndXFTPFileSize, verifyCredential)
import qualified Simplex.Chat.Badges.Ledger as L
import Simplex.Chat.Badges.Types (BadgeAlert (..), BadgeAlertKind (..), BadgeIssueError (..), BadgeIssueFailure (..), BadgeState (..), BadgeSubscription (..), OpenStorePurchase (..), StoreReceiptOrigin (..))
import Simplex.Chat.Badges.Code (badgeCodeText, formatNameCode, minNameYears, parseBadgeCode, parseNameCode)
import Simplex.Chat.StoreService (BadgeBalance (..), BadgeStatement (..), StatementDebitType (..), StatementEntry (..), StatementEntryType (..), StoreServiceCommand (..), StoreServiceErrorCode (..), StoreServiceRequest (..), StoreServiceResponse (..), SubscriptionState (..), currentStoreServiceVersion)
import Simplex.Chat.Badges.StorePlan (storePlan)
import Simplex.Chat.Names (SimplexDomainProof (..), SimplexDomainClaim (..), claimDomain, mkDomainClaim)
import Simplex.Chat.Names.Abi (Hex32 (..))
import Simplex.Chat.Names.Registration (DisputeDays, Registration)
import Simplex.Chat.Names.Code (NameCodeWallet (..), NameOwnerCode, formatNameOwnerCode, nameCodeWallet, parseNameOwnerCode)
import Simplex.Chat.Names.Service (AcceptanceAsked (..), AgreedTerms (..), CodeState (..), FailReason (..), FoundOrder (..), InvoiceClose (..), MoveToSign (..), NameCommand (..), NameCommandTag (..), NameDisputeDays (..), NameMove, NameMoveStage (..), NameMoveView (..), NamePhase (..), NameRefusal (..), NameRequest (..), NamesDeployment (..), PhaseView (..), RegistrationId (..), RegistrationView (..), RequestKeyBinding (..), RevealLinks (..), RevealRequest, SentFields (..), Signing (..), TermsLink (..), ToSign (..), maxTermsBytes)
import Simplex.Chat.Names.Sign (BrowserOrder (..), NameAccount (..), NameRequestKey (..), SealedOrder (..), bindKeyRequestKey, bindRequestKey, browserOrderLink, nameAccount, nameRegistration, orderFields, signMove, signReveal, unsealOrder)
import Simplex.Chat.Names.Types (NameAvailability (..), NameCodeCheck (..), NameCodeOpens (..), NameMoveCheck (..), NameMoveProgress (..), NameOpens (..), NameOrder (..), NameOrderError (..), NameOrderStage (..), NameSearch (..), NameShownOn (..), NameTermsText (..), RegistrationStage (..), nameOrderActive, nameTermsText, orderKindYears, shownNameCode)
import Simplex.Chat.Store.Names (MovedName (..), NamePayment (..), NewNameOrder (..), StoredNameOrder (..), createMovedName, setPlacedNameOrderRefused, createNameOrder, deleteDraftNameOrder, deleteNameOrder, getNameOrder, hasNameOrders, getNameOrders, getUnsentDraftNameOrder, setMovedNamePlaced, setMovingNameRefused, setNameMoveProgress, setNameOrderBrowser, setNameOrderPlaced, setNameOrderResent, setNameOrderSelecting, setNameOrderBrowserAgain, setNameOrderSending, setNameOrderTermsAccepted, setNameOrderTermsAsked, setNameOrderView, setSentNameOrderRefused, updateDraftNameOrder)
import Simplex.Chat.Wallet (WalletAddress (..), WalletInfo (..), deriveAccount, masterMnemonic, newEntropy)
import Simplex.Chat.Call
import Simplex.Chat.Controller
import Simplex.Chat.Delivery (DeliveryJobScope (..), DeliveryJobSpec (..), DeliveryWorkerScope (..))
import Simplex.Chat.Files
import Simplex.Chat.Image (cropToSquare, decodeResizable, resizeImageDataUri)
import Simplex.Chat.Markdown
import Simplex.Chat.Messages
import Simplex.Chat.Messages.Batch (BatchMode, encodeBatchElement)
import Simplex.Chat.Messages.CIContent
import Simplex.Chat.Messages.CIContent.Events
import Simplex.Chat.Operators
import Simplex.Chat.Options
import Simplex.Chat.PaymentService (AppleTransactionFacts (..), ServicePayment (..), appleTransactionFacts, appleTransactionRef, googlePurchaseRef)
import Simplex.Chat.PaymentService.Types (PaymentProvider (..), StoreTransactionRef (..))
import Simplex.Chat.ProfileGenerator (generateRandomProfile)
import Simplex.Chat.Protocol
import Simplex.Chat.Remote
import Simplex.Chat.Remote.Types
import Simplex.Chat.Library.Internal
import Simplex.Chat.Stats
import Simplex.Chat.Store
import Simplex.Chat.Store.AppSettings
import Simplex.Chat.Store.Badges
import Simplex.Chat.Store.ContactRequest
import Simplex.Chat.Store.Connections
import Simplex.Chat.Store.Delivery
import Simplex.Chat.Store.Direct
import Simplex.Chat.Store.Files
import Simplex.Chat.Store.Groups
import Simplex.Chat.Store.Messages
import Simplex.Chat.Store.NoteFolders
import Simplex.Chat.Store.Profiles
import Simplex.Chat.Store.Shared
import Simplex.Chat.Store.Wallets
import Simplex.Chat.Types
import Simplex.Chat.Types.Preferences
import Simplex.Chat.Types.Shared
import Simplex.Chat.Types.UITheme (ChatLayout (..))
import Simplex.Chat.Util (liftIOEither, zipWith3')
import qualified Simplex.Chat.Util as U
import Simplex.Chat.Web (webPreviewWorker)
import Simplex.FileTransfer.Description (FileDescriptionURI (..), maxFileSizeHard)
import Simplex.Messaging.Agent
import Simplex.Messaging.Agent.Client (getAgentWorker, waitForUserNetwork, waitForWork, waitWhileSuspended, withWork_)
import Simplex.Messaging.Agent.Env.SQLite (ServerCfg (..), ServerRoles (..), Worker (..), allRoles)
import Simplex.Messaging.Agent.Protocol
import Simplex.Messaging.Agent.RetryInterval (RetryInterval (..), nextRetryDelay, withRetryInterval, withRetryIntervalCount)
import Simplex.Messaging.Agent.Store.Entity
import Simplex.Messaging.Agent.Store.Interface (execSQL)
import Simplex.Messaging.Agent.Store.Shared (upMigration)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Messaging.Agent.Store.Interface (getCurrentMigrations)
import Simplex.Messaging.Client (NetworkConfig (..), NetworkRequestMode (..), NetworkTimeout (..), SMPWebPortServers (..), SocksMode (SMAlways), pattern NRMInteractive, textToHostMode)
import qualified Simplex.Messaging.Crypto as C
import qualified Simplex.Messaging.Crypto.ShortLink as SL
import Simplex.Messaging.Crypto.File (CryptoFile (..), CryptoFileArgs (..))
import qualified Simplex.Messaging.Crypto.File as CF
import Simplex.Messaging.Crypto.Ratchet (E2ERatchetParamsUri (..), InitialKeys (..), PQEncryption (..), PQSupport (..), pattern IKPQOff, pattern IKPQOn, pattern PQSupportOff, pattern PQSupportOn)
import Simplex.Messaging.Encoding
import Simplex.Messaging.Encoding.String
import Simplex.Messaging.Parsers (base64P)
import Simplex.Messaging.Protocol (AProtoServerWithAuth (..), AProtocolType (..), ErrorType (NAME), MsgFlags (..), NamePricing (..), NameRecord (..), NameRegistration (..), NameReservedReason (..), NameResponse (..), NtfServer, ProtoServerWithAuth (..), ProtocolServer, ProtocolType (..), ProtocolTypeI (..), SProtocolType (..), SubscriptionMode (..), USDCents (..), UserProtocol, userProtocol)
import qualified Simplex.Messaging.Protocol as SMP
import Simplex.Messaging.ServiceScheme (ServiceScheme (..))
import Simplex.Messaging.Crypto.BIP44 (AccountIndex, mkAccountIndex)
import Simplex.Messaging.Eth.Address (Address)
import Simplex.Messaging.SimplexName (LabelHash (..))
import qualified Simplex.Messaging.SimplexName as SN
import Simplex.Messaging.SystemTime (RoundedSystemTime (..), SystemSeconds, getSystemSeconds, roundedToUTCTime)
import qualified Simplex.Messaging.TMap as TM
import Simplex.Messaging.Transport.Client (defaultSocksProxyWithAuth)
import Simplex.Messaging.Compression (limitDecompress')
import Simplex.Messaging.Names.Record (NameTerms (..), TermsDoc (..), ZstdTerms (..))
import Simplex.Messaging.Util
import Simplex.Messaging.Version
import Simplex.RemoteControl.Invitation (RCInvitation (..), RCSignedInvitation (..))
import Simplex.RemoteControl.Types (RCCtrlAddress (..))
import System.Exit (ExitCode, exitSuccess)
import System.FilePath (takeExtension, takeFileName, (</>))
import System.IO (Handle, IOMode (..))
import System.Mem.Weak (deRefWeak)
import System.Random (randomRIO)
import System.Timeout (timeout)
import UnliftIO.Async
import UnliftIO.Concurrent (forkIO, killThread, threadDelay)
import UnliftIO.Directory
import qualified UnliftIO.Exception as E
import UnliftIO.IO (hClose)
import UnliftIO.STM
#if defined(dbPostgres)
import Data.Bifunctor (bimap, first, second)
import Simplex.Messaging.Agent.Client (SubInfo (..), cancelWorker, getAgentQueuesInfo, getAgentWorkersDetails, getAgentWorkersSummary, temporaryOrHostError)
#else
import Data.Bifunctor (bimap, first, second)
import qualified Data.ByteArray as BA
import qualified Database.SQLite.Simple as SQL
import Simplex.Chat.Archive
import Simplex.Messaging.Agent.Client (SubInfo (..), agentClientStore, cancelWorker, getAgentQueuesInfo, getAgentWorkersDetails, getAgentWorkersSummary, temporaryOrHostError)
import Simplex.Messaging.Agent.Store.Common (withConnection)
import Simplex.Messaging.Agent.Store.SQLite.DB (SlowQueryStats (..))
#endif

_defaultNtfServers :: [NtfServer]
_defaultNtfServers =
  [ -- "ntf://FB-Uop7RTaZZEG0ZLD2CIaTjsPh-Fw0zFAnb7QyA8Ks=@ntf2.simplex.im,5ex3mupcazy3zlky64ab27phjhijpemsiby33qzq3pliejipbtx5xgad.onion"
    "ntf://KmpZNNXiVZJx_G2T7jRUmDFxWXM3OAnunz3uLT0tqAA=@ntf3.simplex.im,pxculznuryunjdvtvh6s6szmanyadumpbmvevgdpe4wk5c65unyt4yid.onion",
    "ntf://CJ5o7X6fCxj2FFYRU2KuCo70y4jSqz7td2HYhLnXWbU=@ntf4.simplex.im,wtvuhdj26jwprmomnyfu5wfuq2hjkzfcc72u44vi6gdhrwxldt6xauad.onion"
  ]

maxImageSize :: Integer
maxImageSize = 261120 * 2 -- auto-receive on mobiles

-- matches the cap mobile and desktop UIs pass to resizeImageToStrSize for profile images
maxProfileImageSize :: Int
maxProfileImageSize = 12500

maxImagePreviewSize :: Int64
maxImagePreviewSize = 14000

checkProfileImageSize :: Maybe ImageData -> CM ()
checkProfileImageSize = mapM_ $ \(ImageData t) ->
  let size = T.length t
   in when (size > maxProfileImageSize) $ throwCmdError $ "Profile image is too large " <> show size

checkProfileSize :: Profile -> CM ()
checkProfileSize p@Profile {contactDomain} = checkInfoSize "Profile" (XInfo p' Nothing)
  where
    p' = (p :: Profile) {badge = Nothing, contactDomain = (\d -> d {proof = Nothing} :: SimplexDomainClaim) <$> contactDomain}

checkGroupProfileSize :: GroupProfile -> CM ()
checkGroupProfileSize p = checkInfoSize "Group profile" (XGrpInfo p)

-- validates that the profile update event fits into the connection info sent to peers
checkInfoSize :: String -> ChatMsgEvent 'Json -> CM ()
checkInfoSize what event = do
  vr <- chatVersionRange
  let info = ChatMessage {chatVRange = vr, msgId = Nothing, chatMsgEvent = event}
  case encodeChatMessage maxEncodedInfoLength info of
    ECMEncoded _ -> pure ()
    ECMLarge -> throwCmdError $ what <> " is too large"

imageExtensions :: [String]
imageExtensions = [".jpg", ".jpeg", ".png", ".gif"]

-- read a .png/.jpg/.jpeg image file and encode it as a data: URL ImageData, or return an error message
loadImageData :: FilePath -> IO (Either String ImageData)
loadImageData path = case map toLower (takeExtension path) of
  ext | ext `elem` ([".png", ".jpg", ".jpeg"] :: [String]) -> readImage
  _ -> pure $ Left $ "unsupported image extension in " <> path <> " (only .png, .jpg, .jpeg)"
  where
    readImage = do
      exists <- doesFileExist path
      if not exists
        then pure $ Left $ "image file not found: " <> path
        else do
          bs <- B.readFile path
          if B.null bs
            then pure $ Left $ "image file is empty: " <> path
            else first (\e -> "image file cannot be resized: " <> path <> " (" <> e <> ")") <$> (runExceptT (resize bs) `catchOwn'` (pure . Left . show))
    resize bs = do
      (img, profile) <- ExceptT $ decodeResizable bs
      ImageData . safeDecodeUtf8 . LB.toStrict <$> ExceptT (resizeImageDataUri (fromIntegral maxProfileImageSize) (cropToSquare img) profile)

readProfileImageFile :: FilePath -> CM ImageData
readProfileImageFile path = liftIO (loadImageData path) >>= either throwCmdError pure

fixedImagePreview :: ImageData
fixedImagePreview = ImageData "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAEAAAABACAYAAACqaXHeAAAAAXNSR0IArs4c6QAAAKVJREFUeF7t1kENACEUQ0FQhnVQ9lfGO+xggITQdvbMzArPey+8fa3tAfwAEdABZQspQStgBssEcgAIkSAJkiAJljtEgiRIgmUCSZAESZAESZAEyx0iQRIkwTKBJEiCv5fgvTd1wDmn7QAP4AeIgA4oW0gJWgEzWCZwbQ7gAA7ggLKFOIADOKBMIAeAEAmSIAmSYLlDJEiCJFgmkARJkARJ8N8S/ADTZUewBvnTOQAAAABJRU5ErkJggg=="

imagePreview :: CryptoFile -> IO ImageData
imagePreview f = either (const fixedImagePreview) (ImageData . safeDecodeUtf8 . LB.toStrict) <$> (runExceptT preview `catchOwn'` (pure . Left . show))
  where
    preview = do
      s <- withExceptT show $ CF.readFile f
      (img, profile) <- ExceptT $ decodeResizable $ LB.toStrict s
      ExceptT $ resizeImageDataUri maxImagePreviewSize img profile

imageFilePrefix :: String
imageFilePrefix = "IMG_"

voiceFilePrefix :: String
voiceFilePrefix = "voice_"

videoFilePrefix :: String
videoFilePrefix = "video_"

-- enableSndFiles has no effect when mainApp is True
startChatController :: Bool -> Bool -> Bool -> CM' (Async ())
startChatController mainApp enableSndFiles serviceRequests = do
  asks smpAgent >>= liftIO . resumeAgentClient
  chatWriteVar' processServiceRequests serviceRequests
  unless mainApp $ chatWriteVar' subscriptionMode SMOnlyCreate
  users <- fromRight [] <$> runExceptT (withFastStore' getUsers)
  runExceptT (syncConnections' users) >>= \case
    Left e -> liftIO $ putStrLn $ "Error synchronizing connections: " <> show e
    Right _ -> pure ()
  restoreCalls
  s <- asks agentAsync
  readTVarIO s >>= maybe (start s users) (pure . fst)
  where
    syncConnections' users =
      whenM (withFastStore' shouldSyncConnections) $ do
        let aUserIds = map aUserId users
        connIds <- concat <$> forM users getConnsToSub
        (userDiff, connDiff) <- withAgent (\a -> syncConnections a aUserIds connIds)
        withFastStore' setConnectionsSyncTs
        toView $ CEvtConnectionsDiff (AgentUserId <$> userDiff) (AgentConnId <$> connDiff)
    start s users = do
      a1 <- async agentSubscriber
      a2 <-
        if mainApp
          then Just <$> async (subscribeUsers False users)
          else pure Nothing
      atomically . writeTVar s $ Just (a1, a2)
      if mainApp
        then do
          startXFTP xftpStartWorkers
          void $ forkIO $ startFilesToReceive users
          startDeliveryWorkers
          startRelayRequestWorker_
          startCleanupManager
          mapM_ startBadgeWork users
          startStoreReceiptWorkers users
          startNameOrderWorkers users
          void $ forkIO $ mapM_ startExpireCIs users
          startRelayChecks users
          startWebPreview users
        else when enableSndFiles $ startXFTP xftpStartSndWorkers
      pure a1
    startXFTP startWorkers = do
      tmp <- readTVarIO =<< asks tempDirectory
      runExceptT (withAgent $ \a -> startWorkers a tmp) >>= \case
        Left e -> liftIO $ putStrLn $ "Error starting XFTP workers: " <> show e
        Right _ -> pure ()
    startDeliveryWorkers =
      runExceptT (startDeliveryTaskWorkers >> startDeliveryJobWorkers) >>= \case
        Left e -> liftIO $ putStrLn $ "Error starting delivery workers: " <> show e
        Right _ -> pure ()
    startRelayRequestWorker_ =
      runExceptT startRelayRequestWorker >>= \case
        Left e -> liftIO $ putStrLn $ "Error starting relay request worker: " <> show e
        Right _ -> pure ()
    startStoreReceiptWorkers users =
      runExceptT (mapM_ startStoreReceiptWork users) >>= \case
        Left e -> liftIO $ putStrLn $ "Error starting store receipt workers: " <> show e
        Right _ -> pure ()
    startNameOrderWorkers =
      mapM_ $ \user ->
        runExceptT (resumeNameOrderWork user) >>= \case
          Left e -> liftIO $ putStrLn $ "Error starting name order worker: " <> show e
          Right _ -> pure ()
    startCleanupManager = do
      cleanupAsync <- asks cleanupManagerAsync
      readTVarIO cleanupAsync >>= \case
        Nothing -> do
          a <- Just <$> async (void $ runExceptT cleanupManager)
          atomically $ writeTVar cleanupAsync a
        _ -> pure ()
    startRelayChecks users = do
      let relayUser_ = find (\User {userChatRelay} -> isTrue userChatRelay) users
      forM_ relayUser_ $ \relayUser -> do
        relayAsync <- asks relayGroupLinkChecksAsync
        readTVarIO relayAsync >>= \case
          Nothing -> do
            a <- Just <$> async (void $ runExceptT $ runRelayGroupLinkChecks relayUser)
            atomically $ writeTVar relayAsync a
          _ -> pure ()
    startWebPreview users = do
      let relayUsers = filter (\User {userChatRelay} -> isTrue userChatRelay) users
      ChatConfig {webPreviewConfig = cfg_} <- asks config
      case (relayUsers, cfg_) of
        (_ : _, Just cfg) -> do
          wps_ <- asks webPreviewState
          forM_ wps_ $ \WebPreviewState {webPreviewWorkerAsync} ->
            readTVarIO webPreviewWorkerAsync >>= \case
              Nothing -> do
                cc <- ask
                a <- Just <$> async (liftIO $ webPreviewWorker cfg cc relayUsers)
                atomically $ writeTVar webPreviewWorkerAsync a
              _ -> pure ()
        _ -> pure ()
    startExpireCIs user = whenM shouldExpireChats $ do
      startExpireCIThread user
      setExpireCIFlag user True
      where
        shouldExpireChats =
          fmap (fromRight False) $ runExceptT $ withStore' $ \db -> do
            ttl <- getChatItemTTL db user
            ttlCount <- getChatTTLCount db user
            pure $ ttl > 0 || ttlCount > 0

getConnsToSub :: User -> CM [ConnId]
getConnsToSub user =
  withFastStore' $ \db -> do
    ctConnIds <- getContactConnsToSub db user False
    uclConnIds <- getUCLConnsToSub db user False
    memberConnIds <- getMemberConnsToSub db user False
    pendingConnIds <- getPendingConnsToSub db user False
    pure $ ctConnIds <> uclConnIds <> memberConnIds <> pendingConnIds

subscribeUsers :: Bool -> [User] -> CM' ()
subscribeUsers onlyNeeded users = do
  let activeUserId_ = (\User {agentUserId = AgentUserId uId} -> uId) <$> find activeUser users
  withAgent (\a -> subscribeAllConnections a onlyNeeded activeUserId_) `catchAllErrors'` eToView'

startFilesToReceive :: [User] -> CM' ()
startFilesToReceive users = do
  let (us, us') = partition activeUser users
  startReceive us
  startReceive us'
  where
    startReceive :: [User] -> CM' ()
    startReceive = mapM_ $ runExceptT . startReceiveUserFiles

startReceiveUserFiles :: User -> CM ()
startReceiveUserFiles user = do
  filesToReceive <- withStore' (`getRcvFilesToReceive` user)
  forM_ filesToReceive $ \ft@RcvFileTransfer {fileId} ->
    flip catchAllErrors eToView $ withFileLock "startReceiveUserFiles" fileId $
      toView =<< receiveFileEvt' user ft False Nothing Nothing

restoreCalls :: CM' ()
restoreCalls = do
  ttl <- asks (callInvitationTTL . config)
  cutoffTs <- addUTCTime (-ttl) <$> liftIO getCurrentTime
  savedCalls <- fromRight [] <$> runExceptT (withFastStore' $ \db -> expireCalls db cutoffTs >> getCalls db)
  let callsMap = M.fromList $ map (\call@Call {contactId} -> (contactId, call)) savedCalls
  calls <- asks currentCalls
  atomically $ writeTVar calls callsMap

stopChatController :: ChatController -> IO ()
stopChatController ChatController {smpAgent, agentAsync = s, sndFiles, rcvFiles, expireCIFlags, remoteHostSessions, remoteCtrlSession, cleanupManagerAsync, relayGroupLinkChecksAsync, webPreviewState, expireCIThreads, timedItemThreads, deliveryTaskWorkers, deliveryJobWorkers, relayRequestWorkers, badgeWorkers, storeReceiptWorkers, nameOrderWorkers, nameRequestKeys} = do
  readTVarIO remoteHostSessions >>= mapM_ (cancelRemoteHost False . snd)
  atomically (stateTVar' remoteCtrlSession (,Nothing)) >>= mapM_ (cancelRemoteCtrl False . snd)
  disconnectAgentClient smpAgent
  readTVarIO s >>= mapM_ (\(a1, a2) -> uninterruptibleCancel a1 >> mapM_ uninterruptibleCancel a2)
  cancelAsync cleanupManagerAsync
  cancelAsync relayGroupLinkChecksAsync
  forM_ webPreviewState $ \WebPreviewState {webPreviewWorkerAsync} -> cancelAsync webPreviewWorkerAsync
  clearMap expireCIThreads >>= mapM_ (mapM_ uninterruptibleCancel)
  clearMap timedItemThreads >>= mapM_ (readTVarIO >=> mapM_ (deRefWeak >=> mapM_ killThread))
  clearMap deliveryTaskWorkers >>= mapM_ cancelWorker
  clearMap deliveryJobWorkers >>= mapM_ cancelWorker
  clearMap relayRequestWorkers >>= mapM_ cancelWorker
  stopBadgeWorkers badgeWorkers
  clearMap storeReceiptWorkers >>= mapM_ cancelWorker
  clearMap nameOrderWorkers >>= mapM_ cancelWorker
  void $ clearMap nameRequestKeys
  closeFiles sndFiles
  closeFiles rcvFiles
  atomically $ do
    keys <- M.keys <$> readTVar expireCIFlags
    forM_ keys $ \k -> TM.insert k False expireCIFlags
    writeTVar s Nothing
  where
    cancelAsync :: TVar (Maybe (Async ())) -> IO ()
    cancelAsync a = atomically (swapTVar a Nothing) >>= mapM_ uninterruptibleCancel
    clearMap :: TM.TMap k a -> IO (Map k a)
    clearMap m = atomically $ swapTVar m M.empty
    closeFiles :: TVar (Map Int64 Handle) -> IO ()
    closeFiles files = do
      fs <- readTVarIO files
      mapM_ hClose fs
      atomically $ writeTVar files M.empty

updateNetworkConfig :: NetworkConfig -> SimpleNetCfg -> NetworkConfig
updateNetworkConfig cfg SimpleNetCfg {socksProxy, socksMode, hostMode, requiredHostMode, smpProxyMode_, smpProxyFallback_, smpWebPortServers, tcpTimeout_, logTLSErrors} =
  let cfg1 = maybe cfg (\smpProxyMode -> cfg {smpProxyMode}) smpProxyMode_
      cfg2 = maybe cfg1 (\smpProxyFallback -> cfg1 {smpProxyFallback}) smpProxyFallback_
      cfg3 = maybe cfg2 (\t -> cfg2 {tcpTimeout = nt t, tcpConnectTimeout = nt ((t * 3) `div` 2)}) tcpTimeout_
      nt t = NetworkTimeout {backgroundTimeout = t * 3, interactiveTimeout = t}
   in cfg3 {socksProxy, socksMode, hostMode, requiredHostMode, smpWebPortServers, logTLSErrors}

useServers :: Foldable f => RandomAgentServers -> [(Text, ServerOperator)] -> f UserOperatorServers -> (NonEmpty (ServerCfg 'PSMP), NonEmpty (ServerCfg 'PXFTP))
useServers as opDomains uss =
  let smp' = useServerCfgs SPSMP as opDomains $ concatMap (servers' SPSMP) uss
      xftp' = useServerCfgs SPXFTP as opDomains $ concatMap (servers' SPXFTP) uss
   in (smp', xftp')

execChatCommand :: CommandSource -> ByteString -> Int -> CM' (Either ChatError ChatResponse)
execChatCommand src s retryNum =
  case parseChatCommand s of
    Left e -> pure $ chatCmdError e
    Right cmd -> case src of
      CSRemoteHost rhId
        | allowRemoteCommand cmd -> execRemoteCommand rhId cmd s retryNum
        | otherwise -> pure $ Left $ ChatErrorRemoteHost (RHId rhId) $ RHELocalCommand
      CSRemoteCtrl
        | allowRemoteCommand cmd -> execLocal cmd
        | otherwise -> pure $ Left $ ChatErrorRemoteCtrl $ RCEProtocolError $ RPEInvalidBody "prohibited command"
      CSLocal -> execLocal cmd
  where
    execLocal cmd = do
      cc@ChatController {config = ChatConfig {chatHooks}} <- ask
      case preCmdHook chatHooks of
        Just hook -> liftIO (hook cc cmd) >>= either pure (`execChatCommand'` retryNum)
        Nothing -> execChatCommand' cmd retryNum

execChatCommand' :: ChatCommand -> Int -> CM' (Either ChatError ChatResponse)
execChatCommand' cmd retryNum = handleCommandError $ do
  cxt <- chatStoreCxt
  processChatCommand cxt (NRMInteractive' retryNum) cmd

execRemoteCommand :: RemoteHostId -> ChatCommand -> ByteString -> Int -> CM' (Either ChatError ChatResponse)
execRemoteCommand rhId cmd s retryNum = handleCommandError $ getRemoteHostClient rhId >>= \rh -> processRemoteCommand rhId rh cmd s retryNum

handleCommandError :: CM ChatResponse -> CM' (Either ChatError ChatResponse)
handleCommandError a = runExceptT a `E.catches` ioErrors
  where
    ioErrors =
      [ E.Handler $ \(e :: ExitCode) -> E.throwIO e,
        E.Handler $ pure . Left . fromSomeException
      ]

parseChatCommand :: ByteString -> Either String ChatCommand
parseChatCommand = A.parseOnly chatCommandP . B.dropWhileEnd isSpace

-- | Chat API commands interpreted in context of a local zone
processChatCommand :: StoreCxt -> NetworkRequestMode -> ChatCommand -> CM ChatResponse
processChatCommand cxt nm = \case
  ShowActiveUser -> withUser' $ pure . CRActiveUser
  CreateActiveUser NewUser {profile, pastTimestamp, userChatRelay, clientService} -> do
    forM_ profile $ \p@Profile {displayName, image} -> do
      checkValidName displayName
      checkProfileImageSize image
      checkProfileSize p
    p@Profile {displayName} <- liftIO $ maybe (generateRandomProfile Nothing) pure profile
    u <- asks currentUser
    users <- withFastStore' getUsers
    forM_ users $ \User {profile = LocalProfile {displayName = n}, activeUser, viewPwdHash, userChatRelay = userChatRelay'} -> do
      when (n == displayName) . throwChatError $
        if activeUser || isNothing viewPwdHash then CEUserExists displayName else CEInvalidDisplayName {displayName, validName = ""}
      when (isTrue userChatRelay && isTrue userChatRelay') $ throwChatError CEChatRelayExists
    (uss, (smp', xftp')) <- chooseServers =<< readTVarIO u
    let service = isTrue clientService
    auId <- withAgent $ \a -> createUser a service smp' xftp'
    ts <- liftIO $ getCurrentTime >>= if pastTimestamp then coupleDaysAgo else pure
    user <- withFastStore $ \db -> do
      user <- createUserRecordAt db (AgentUserId auId) (isTrue userChatRelay) service p True ts
      mapM_ (setUserServers db user ts) uss
      createNoteFolder db user
      createPresetContactCards db user `catchAllErrors` \_ -> pure ()
      pure user
    atomically . writeTVar u $ Just user
    pure $ CRActiveUser user
    where
      createPresetContactCards :: DB.Connection -> User -> ExceptT StoreError IO ()
      createPresetContactCards db user = do
        createContact db cxt user simplexTeamContactProfile
      chooseServers :: Maybe User -> CM ([UpdatedUserOperatorServers], (NonEmpty (ServerCfg 'PSMP), NonEmpty (ServerCfg 'PXFTP)))
      chooseServers user_ = do
        as <- asks randomAgentServers
        mapM (withFastStore . flip getUserServers >=> liftIO . groupByOperator) user_ >>= \case
          Just uss -> do
            let opDomains = operatorDomains $ mapMaybe operator' uss
                uss' = map copyServers uss
            pure $ (uss',) $ useServers as opDomains uss
          Nothing -> do
            ps <- asks randomPresetServers
            uss <- presetUserServers <$> withFastStore' (\db -> getUpdateServerOperators db ps True)
            let RandomAgentServers {smpServers = smp', xftpServers = xftp'} = as
            pure (uss, (smp', xftp'))
      copyServers :: UserOperatorServers -> UpdatedUserOperatorServers
      copyServers UserOperatorServers {operator, smpServers, xftpServers, chatRelays} =
        let newSrv srv = AUS SDBNew srv {serverId = DBNewEntity}
            newCRelay chatRelay = AUCR SDBNew chatRelay {chatRelayId = DBNewEntity}
         in
          UpdatedUserOperatorServers {
            operator,
            smpServers = map newSrv smpServers,
            xftpServers = map newSrv xftpServers,
            chatRelays = map newCRelay chatRelays
          }
      coupleDaysAgo t = (`addUTCTime` t) . fromInteger . negate . (+ (2 * day)) <$> randomRIO (0, day)
      day = 86400
  ListUsers -> CRUsersList <$> withFastStore' getUsersInfo
  APISetActiveUser userId' viewPwd_ -> do
    unlessM (lift chatStarted) $ throwChatError CEChatNotStarted
    user_ <- chatReadVar currentUser
    user' <- privateGetUser userId'
    validateUserPassword_ user_ user' viewPwd_
    user'' <- withFastStore' (`setActiveUser` user')
    chatWriteVar currentUser $ Just user''
    resumeNameOrderWork user'' `catchAllErrors` eToView
    pure $ CRActiveUser user''
  SetActiveUser uName viewPwd_ -> do
    tryAllErrors (withFastStore (`getUserIdByName` uName)) >>= \case
      Left _ -> throwChatError CEUserUnknown
      Right userId -> processChatCommand cxt nm $ APISetActiveUser userId viewPwd_
  SetAllContactReceipts onOff -> withUser $ \_ -> withFastStore' (`updateAllContactReceipts` onOff) >> ok_
  APISetUserContactReceipts userId' settings -> withUser $ \user -> do
    user' <- privateGetUser userId'
    validateUserPassword user user' Nothing
    withFastStore' $ \db -> updateUserContactReceipts db user' settings
    ok user
  SetUserContactReceipts settings -> withUser $ \User {userId} -> processChatCommand cxt nm $ APISetUserContactReceipts userId settings
  APISetUserGroupReceipts userId' settings -> withUser $ \user -> do
    user' <- privateGetUser userId'
    validateUserPassword user user' Nothing
    withFastStore' $ \db -> updateUserGroupReceipts db user' settings
    ok user
  SetUserGroupReceipts settings -> withUser $ \User {userId} -> processChatCommand cxt nm $ APISetUserGroupReceipts userId settings
  APISetUserAutoAcceptMemberContacts userId' onOff -> withUser $ \user -> do
    user' <- privateGetUser userId'
    validateUserPassword user user' Nothing
    withFastStore' $ \db -> updateUserAutoAcceptMemberContacts db user' onOff
    ok user
  SetUserAutoAcceptMemberContacts onOff -> withUser $ \User {userId} -> processChatCommand cxt nm $ APISetUserAutoAcceptMemberContacts userId onOff
  APISetUserAutoAcceptGroupInvitations userId' onOff -> withUser $ \user -> do
    user' <- privateGetUser userId'
    validateUserPassword user user' Nothing
    withFastStore' $ \db -> updateUserAutoAcceptGroupInvitations db user' onOff
    ok user
  SetUserAutoAcceptGroupInvitations onOff -> withUser $ \User {userId} -> processChatCommand cxt nm $ APISetUserAutoAcceptGroupInvitations userId onOff
  APIHideUser userId' (UserPwd viewPwd) -> withUser $ \user -> do
    user' <- privateGetUser userId'
    case viewPwdHash user' of
      Just _ -> throwChatError $ CEUserAlreadyHidden userId'
      _ -> do
        when (T.null viewPwd) $ throwChatError $ CEEmptyUserPassword userId'
        users <- withFastStore' getUsers
        unless (length (filter (isNothing . viewPwdHash) users) > 1) $ throwChatError $ CECantHideLastUser userId'
        viewPwdHash' <- hashPassword
        setUserPrivacy user user' {viewPwdHash = viewPwdHash', showNtfs = False}
        where
          hashPassword = do
            salt <- drgRandomBytes 16
            let hash = B64UrlByteString $ C.sha512Hash $ encodeUtf8 viewPwd <> salt
            pure $ Just UserPwdHash {hash, salt = B64UrlByteString salt}
  APIUnhideUser userId' viewPwd@(UserPwd pwd) -> withUser $ \user -> do
    user' <- privateGetUser userId'
    case viewPwdHash user' of
      Nothing -> throwChatError $ CEUserNotHidden userId'
      _ -> do
        when (T.null pwd) $ throwChatError $ CEEmptyUserPassword userId'
        validateUserPassword user user' $ Just viewPwd
        setUserPrivacy user user' {viewPwdHash = Nothing, showNtfs = True}
  APIMuteUser userId' -> setUserNotifications userId' False
  APIUnmuteUser userId' -> setUserNotifications userId' True
  HideUser viewPwd -> withUser $ \User {userId} -> processChatCommand cxt nm $ APIHideUser userId viewPwd
  UnhideUser viewPwd -> withUser $ \User {userId} -> processChatCommand cxt nm $ APIUnhideUser userId viewPwd
  MuteUser -> withUser $ \User {userId} -> processChatCommand cxt nm $ APIMuteUser userId
  UnmuteUser -> withUser $ \User {userId} -> processChatCommand cxt nm $ APIUnmuteUser userId
  SetClientService userId' name enable -> checkChatStopped $ withUser' $ \currUser@User {userId} -> do
    user@User {agentUserId = AgentUserId auId, clientService, profile = LocalProfile {displayName}} <-
      if userId == userId' then pure currUser else privateGetUser userId'
    unless (name == displayName) $ throwChatError CEUserUnknown
    if enable == isTrue clientService
      then ok user
      else do
        withStore' $ \db -> updateClientService db userId' enable
        withAgent $ \a -> setUserService a auId enable
        let user' = user {clientService = BoolDef enable} :: User
        when (userId == userId') $ chatWriteVar currentUser $ Just user'
        setStoreChanged
        ok user'
  APIDeleteUser userId' delSMPQueues viewPwd_ -> withUser $ \user -> do
    user' <- privateGetUser userId'
    validateUserPassword user user' viewPwd_
    checkDeleteChatUser user'
    withChatLock "deleteUser" $ deleteChatUser user' delSMPQueues
  DeleteUser uName delSMPQueues viewPwd_ -> withUserName uName $ \userId -> APIDeleteUser userId delSMPQueues viewPwd_
  StartChat {mainApp, enableSndFiles, serviceRequests} -> withUser' $ \_ ->
    asks agentAsync >>= readTVarIO >>= \case
      Just _ -> pure CRChatRunning
      _ -> checkStoreNotChanged . lift $ startChatController mainApp enableSndFiles serviceRequests $> CRChatStarted
  CheckChatRunning -> maybe CRChatStopped (const CRChatRunning) <$> chatReadVar agentAsync
  APIStopChat -> do
    ask >>= liftIO . stopChatController
    pure CRChatStopped
  APIActivateChat restoreChat -> withUser $ \_ -> do
    lift $ when restoreChat restoreCalls
    lift $ withAgent' foregroundAgent
    chatWriteVar chatActivated True
    when restoreChat $ do
      users <- withFastStore' getUsers
      lift $ do
        void . forkIO $ subscribeUsers True users
        void . forkIO $ startFilesToReceive users
        setAllExpireCIFlags True
        mapM_ startBadgeWork users
      mapM_ startStoreReceiptWork users
      forM_ users $ \user -> resumeNameOrderWork user `catchAllErrors` eToView
    ok_
  APISuspendChat t -> do
    chatWriteVar chatActivated False
    lift $ setAllExpireCIFlags False
    stopRemoteCtrl
    lift $ withAgent' (`suspendAgent` t)
    ok_
  ShowConnectionsDiff showIds -> do
    users <- withFastStore' getUsers
    let aUserIds = map aUserId users
    connIds <- concat <$> forM users getConnsToSub
    (userDiff, connDiff) <- withAgent (\a -> compareConnections a aUserIds connIds)
    pure $ CRConnectionsDiff showIds (AgentUserId <$> userDiff) (AgentConnId <$> connDiff)
  ResubscribeAllConnections -> withStore' getUsers >>= lift . subscribeUsers False >> ok_
  -- has to be called before StartChat
  SetTempFolder tf -> do
    createDirectoryIfMissing True tf
    asks tempDirectory >>= atomically . (`writeTVar` Just tf)
    ok_
  SetFilesFolder ff -> do
    createDirectoryIfMissing True ff
    asks filesFolder >>= atomically . (`writeTVar` Just ff)
    ok_
  SetRemoteHostsFolder rf -> do
    createDirectoryIfMissing True rf
    chatWriteVar remoteHostsFolder $ Just rf
    ok_
  -- has to be called before StartChat
  APISetAppFilePaths cfg -> do
    setFolder filesFolder $ appFilesFolder cfg
    setFolder tempDirectory $ appTempFolder cfg
    setFolder assetsDirectory $ appAssetsFolder cfg
    mapM_ (setFolder remoteHostsFolder) $ appRemoteHostsFolder cfg
    ok_
    where
      setFolder sel f = do
        createDirectoryIfMissing True f
        chatWriteVar sel $ Just f
  APISetEncryptLocalFiles on -> chatWriteVar encryptLocalFiles on >> ok_
  SetContactMergeEnabled onOff -> chatWriteVar contactMergeEnabled onOff >> ok_
#if !defined(dbPostgres)
  APIExportArchive cfg -> checkChatStopped $ CRArchiveExported <$> lift (exportArchive cfg)
  ExportArchive -> do
    ts <- liftIO getCurrentTime
    let filePath = "simplex-chat." <> formatTime defaultTimeLocale "%FT%H%M%SZ" ts <> ".zip"
    processChatCommand cxt nm $ APIExportArchive $ ArchiveConfig filePath Nothing Nothing
  APIImportArchive cfg -> checkChatStopped $ do
    fileErrs <- lift $ importArchive cfg
    setStoreChanged
    pure $ CRArchiveImported fileErrs
  APIDeleteStorage -> withStoreChanged deleteStorage
  APIStorageEncryption cfg -> withStoreChanged $ sqlCipherExport cfg
  TestStorageEncryption key -> sqlCipherTestKey key >> ok_
  SlowSQLQueries -> do
    ChatController {chatStore, smpAgent} <- ask
    chatQueries <- slowQueries chatStore
    agentQueries <- slowQueries $ agentClientStore smpAgent
    pure CRSlowSQLQueries {chatQueries, agentQueries}
    where
      slowQueries st =
        liftIO $
          map (uncurry SlowSQLQuery . first SQL.fromQuery)
            . sortOn (timeAvg . snd)
            . M.assocs
            <$> withConnection st (readTVarIO . DB.slow)
#endif
  ExecChatStoreSQL query -> CRSQLResult <$> withStore' (`execSQL` query)
  ExecAgentStoreSQL query -> CRSQLResult <$> withAgent (`execAgentStoreSQL` query)
  APISaveAppSettings as -> withFastStore' (`saveAppSettings` as) >> ok_
  APIGetAppSettings platformDefaults -> CRAppSettings <$> withFastStore' (`getAppSettings` platformDefaults)
  APIGetChatTags userId -> withUserId' userId $ \user -> do
    tags <- withFastStore' (`getUserChatTags` user)
    pure $ CRChatTags user tags
  APIGetChats {userId, pendingConnections, pagination, query} -> withUserId' userId $ \user -> do
    ChatConfig {maxChats} <- asks config
    let pagination' = fromMaybe (PTLast maxChats) pagination
    (errs, previews) <- partitionEithers <$> withFastStore' (\db -> getChatPreviews db cxt user pendingConnections pagination' query)
    unless (null errs) $ toView $ CEvtChatErrors (map ChatErrorStore errs)
    pure $ CRApiChats user previews
  APIGetChat (ChatRef cType cId scope_) contentFilter pagination search -> withUser $ \user -> case cType of
    -- TODO optimize queries calculating ChatStats, currently they're disabled
    CTDirect -> do
      (directChat, navInfo) <- withFastStore (\db -> getDirectChat db cxt user cId contentFilter pagination search)
      pure $ CRApiChat user (AChat SCTDirect directChat) navInfo
    CTGroup -> do
      (groupChat, navInfo) <- withFastStore (\db -> getGroupChat db cxt user cId scope_ contentFilter pagination search)
      groupChat' <- checkSupportChatAttention user groupChat
      pure $ CRApiChat user (AChat SCTGroup groupChat') navInfo
    CTLocal -> do
      (localChat, navInfo) <- withFastStore (\db -> getLocalChat db user cId contentFilter pagination search)
      pure $ CRApiChat user (AChat SCTLocal localChat) navInfo
    CTContactRequest -> throwCmdError "not implemented"
    CTContactConnection -> throwCmdError "not supported"
    where
      checkSupportChatAttention :: User -> Chat 'CTGroup -> CM (Chat 'CTGroup)
      checkSupportChatAttention user groupChat@Chat {chatInfo, chatItems} =
        case chatInfo of
          GroupChat gInfo (Just GCSIMemberSupport {groupMember_ = Just scopeMem@GroupMember {supportChat = Just suppChat}}) -> do
            case correctedMemAttention (groupMemberId' scopeMem) suppChat chatItems of
              Just newMemAttention -> do
                (gInfo', scopeMem') <-
                  withFastStore' $ \db -> setSupportChatMemberAttention db cxt user gInfo scopeMem newMemAttention
                pure (groupChat {chatInfo = GroupChat gInfo' (Just $ GCSIMemberSupport (Just scopeMem'))} :: Chat 'CTGroup)
              Nothing -> pure groupChat
          _ -> pure groupChat
        where
          correctedMemAttention :: GroupMemberId -> GroupSupportChat -> [CChatItem 'CTGroup] -> Maybe Int64
          correctedMemAttention scopeGMId GroupSupportChat {memberAttention} items =
            let numNewFromMember = fromIntegral . length . takeWhile newFromMember $ reverse items
             in if numNewFromMember == memberAttention then Nothing else Just numNewFromMember
            where
              newFromMember :: CChatItem 'CTGroup -> Bool
              newFromMember (CChatItem _ ChatItem {chatDir = CIGroupRcv m, meta = CIMeta {itemStatus = CISRcvNew}}) =
                groupMemberId' m == scopeGMId
              newFromMember _ = False
  APIGetChatContentTypes chatRef -> withUser $ \user ->
    CRChatContentTypes <$> withStore (\db -> getChatContentTypes db user chatRef)
  APIGetChatItems pagination search -> withUser $ \user -> do
    chatItems <- withFastStore $ \db -> getAllChatItems db cxt user pagination search
    pure $ CRChatItems user Nothing chatItems
  APIGetChatItemInfo chatRef itemId -> withUser $ \user -> do
    (aci@(AChatItem cType dir _ ci), versions) <- withFastStore $ \db ->
      (,) <$> getAChatItem db cxt user chatRef itemId <*> liftIO (getChatItemVersions db itemId)
    let itemVersions = if null versions then maybeToList $ mkItemVersion ci else versions
    memberDeliveryStatuses <- case (cType, dir) of
      (SCTGroup, SMDSnd) -> L.nonEmpty <$> withFastStore' (`getGroupSndStatuses` itemId)
      _ -> pure Nothing
    forwardedFromChatItem <- getForwardedFromItem user ci
    fileXftpServers <- getChatItemFileServers user dir ci
    pure $ CRChatItemInfo user aci ChatItemInfo {itemVersions, memberDeliveryStatuses, forwardedFromChatItem, fileXftpServers}
    where
      getForwardedFromItem :: User -> ChatItem c d -> CM (Maybe AChatItem)
      getForwardedFromItem user ChatItem {meta = CIMeta {itemForwarded}} = case itemForwarded of
        Just (CIFFContact _ _ (Just ctId) (Just fwdItemId)) ->
          Just <$> withFastStore (\db -> getAChatItem db cxt user (ChatRef CTDirect ctId Nothing) fwdItemId)
        Just (CIFFGroup _ _ (Just gId) (Just fwdItemId) _ _ _) ->
          -- TODO [knocking] getAChatItem doesn't differentiate how to read based on scope - it should, instead of using group filter
          Just <$> withFastStore (\db -> getAChatItem db cxt user (ChatRef CTGroup gId Nothing) fwdItemId)
        _ -> pure Nothing
  APISendMessages sendRef live itemTTL sign cms -> withUser $ \user -> mapM_ assertAllowedContent' cms >> case sendRef of
    SRDirect chatId -> do
      mapM_ assertNoMentions cms
      withContactLock "sendMessage" chatId $
        sendContactContentMessages user chatId live itemTTL (L.map composedMessageReq cms)
    SRGroup chatId gsScope asGroup -> do
      case gsScope of
        Just (GCSMemberSupport _) -> when asGroup $ throwCmdError "cannot send as group in support scope"
        Nothing -> pure ()
      withGroupLock "sendMessage" chatId $ do
        (gInfo, cmrs) <- withFastStore $ \db -> do
          gik@(GIK g _) <- getGroupInfoKeys db cxt user chatId
          (gik,) <$> mapM (composedMessageReqMentions db user g) cms
        sendGroupContentMessages user gInfo gsScope asGroup live itemTTL sign cmrs
  APICreateChatTag (ChatTagData emoji text) -> withUser $ \user -> withFastStore' $ \db -> do
    _ <- createChatTag db user emoji text
    CRChatTags user <$> getUserChatTags db user
  APISetChatTags (ChatRef cType chatId scope) tagIds -> withUser $ \user -> case cType of
    CTDirect -> withFastStore $ \db -> do
      Contact {contactId} <- getContact db cxt user chatId
      liftIO $ updateDirectChatTags db contactId (maybe [] L.toList tagIds)
      CRTagsUpdated user <$> liftIO (getUserChatTags db user) <*> liftIO (getDirectChatTags db contactId)
    CTGroup | isNothing scope -> withFastStore $ \db -> do
      GroupInfo {groupId} <- getGroupInfo db cxt user chatId
      liftIO $ updateGroupChatTags db groupId (maybe [] L.toList tagIds)
      CRTagsUpdated user <$> liftIO (getUserChatTags db user) <*> liftIO (getGroupChatTags db groupId)
    _ -> throwCmdError "not supported"
  APIDeleteChatTag tagId -> withUser $ \user -> do
    withFastStore' $ \db -> deleteChatTag db user tagId
    ok user
  APIUpdateChatTag tagId (ChatTagData emoji text) -> withUser $ \user -> do
    withFastStore' $ \db -> updateChatTag db user tagId emoji text
    ok user
  APIReorderChatTags tagIds -> withUser $ \user -> do
    withFastStore' $ \db -> reorderChatTags db user $ L.toList tagIds
    ok user
  APICreateChatItems folderId cms -> withUser $ \user -> do
    forM_ cms $ \cm -> assertAllowedContent' cm >> assertNoMentions cm
    createNoteFolderContentItems user folderId (L.map composedMessageReq cms)
  APIReportMessage gId reportedItemId reportReason reportText -> withUser $ \user ->
    withGroupLock "reportMessage" gId $ do
      gInfo <- withFastStore $ \db -> getGroupInfoKeys db cxt user gId
      let mc = MCReport reportText reportReason
          cm = ComposedMessage {fileSource = Nothing, quotedItemId = Just reportedItemId, msgContent = mc, mentions = M.empty}
      sendGroupContentMessages user gInfo (Just $ GCSMemberSupport Nothing) False False Nothing False [composedMessageReq cm]
  ReportMessage {groupName, contactName_, reportReason, reportedMessage} -> withUser $ \user -> do
    gId <- withFastStore $ \db -> getGroupIdByName db user groupName
    reportedItemId <- withFastStore $ \db -> getGroupChatItemIdByText db user gId contactName_ reportedMessage
    processChatCommand cxt nm $ APIReportMessage gId reportedItemId reportReason ""
  APIUpdateChatItem (ChatRef cType chatId scope) itemId live (UpdatedMessage mc mentions) -> withUser $ \user -> assertAllowedContent mc >> case cType of
    CTDirect -> withContactLock "updateChatItem" chatId $ do
      unless (null mentions) $ throwCmdError "mentions are not supported in this chat"
      ct@Contact {contactId} <- withFastStore $ \db -> getContact db cxt user chatId
      assertDirectAllowed user MDSnd ct XMsgUpdate_
      cci <- withFastStore $ \db -> getDirectCIWithReactions db user ct itemId
      case cci of
        CChatItem SMDSnd ci@ChatItem {meta = CIMeta {itemSharedMsgId, itemTimed, itemLive, editable}, content = ciContent} -> do
          case (ciContent, itemSharedMsgId, editable) of
            (CISndMsgContent oldMC, Just itemSharedMId, True) -> do
              let changed = mc /= oldMC
              if changed || fromMaybe False itemLive
                then do
                  let event = XMsgUpdate itemSharedMId mc M.empty (ttl' <$> itemTimed) (justTrue . (live &&) =<< itemLive) Nothing Nothing
                  (SndMessage {msgId}, _) <- sendDirectContactMessage user ct event
                  ci' <- withFastStore' $ \db -> do
                    currentTs <- liftIO getCurrentTime
                    when changed $
                      addInitialAndNewCIVersions db itemId (chatItemTs' ci, oldMC) (currentTs, mc)
                    let edited = itemLive /= Just True
                    updateDirectChatItem' db user contactId ci (CISndMsgContent mc) edited live Nothing $ Just msgId
                  startUpdatedTimedItemThread user (ChatRef CTDirect contactId Nothing) ci ci'
                  pure $ CRChatItemUpdated user (AChatItem SCTDirect SMDSnd (DirectChat ct) ci')
                else pure $ CRChatItemNotChanged user (AChatItem SCTDirect SMDSnd (DirectChat ct) ci)
            _ -> throwChatError CEInvalidChatItemUpdate
        CChatItem SMDRcv _ -> throwChatError CEInvalidChatItemUpdate
    CTGroup -> withGroupLock "updateChatItem" chatId $ do
      g@(GIK gInfo@GroupInfo {groupId, membership} _) <- withFastStore $ \db -> getGroupInfoKeys db cxt user chatId
      when (isNothing scope) $ assertUserGroupRole gInfo GRAuthor
      let (_, ParsedMarkdown ft_ _) = msgContentTexts mc
      if prohibitedSimplexLinks gInfo membership mc ft_
        then throwCmdError ("feature not allowed " <> T.unpack (groupFeatureNameText GFSimplexLinks))
        else do
          -- TODO [knocking] check chat item scope?
          cci <- withFastStore $ \db -> getGroupCIWithReactions db user gInfo itemId
          case cci of
            CChatItem SMDSnd ci@ChatItem {meta = CIMeta {itemSharedMsgId, itemTimed, itemLive, editable, showGroupAsSender, msgVerified}, content = ciContent} -> do
              case (ciContent, itemSharedMsgId, editable) of
                (CISndMsgContent oldMC, Just itemSharedMId, True) -> do
                  chatScopeInfo <- mapM (getChatScopeInfo cxt user) scope
                  recipients <- getGroupRecipients cxt user gInfo chatScopeInfo groupKnockingVersion
                  let changed = mc /= oldMC
                  if changed || fromMaybe False itemLive
                    then do
                      ciMentions <- withFastStore $ \db -> getCIMentions db user gInfo ft_ mentions
                      let msgScope = toMsgScope gInfo <$> chatScopeInfo
                          mentions' = M.map (\CIMention {memberId} -> MsgMention {memberId}) ciMentions
                          event = XMsgUpdate itemSharedMId mc mentions' (ttl' <$> itemTimed) (justTrue . (live &&) =<< itemLive) msgScope (Just showGroupAsSender)
                          reuseSign = case msgVerified of Just (MVSigned _) -> True; _ -> False
                      SndMessage {msgId, signedMsg_} <- sendGroupMessage user g scope recipients (reuseSign || maybe False hasChainAddress ft_) event
                      ci' <- withFastStore' $ \db -> do
                        currentTs <- liftIO getCurrentTime
                        when changed $
                          addInitialAndNewCIVersions db itemId (chatItemTs' ci, oldMC) (currentTs, mc)
                        let edited = itemLive /= Just True
                        ci' <- updateGroupChatItem db user groupId ci {meta = (meta ci) {msgVerified = toMsgVerified (groupFeatureAllowed SGFSignMessages gInfo) (MSSVerified <$ signedMsg_)}} (CISndMsgContent mc) edited live $ Just msgId
                        updateChatItemSignedMsg db itemId signedMsg_ Nothing
                        updateGroupCIMentions db gInfo ci' ciMentions
                      startUpdatedTimedItemThread user (ChatRef CTGroup groupId scope) ci ci'
                      pure $ CRChatItemUpdated user (AChatItem SCTGroup SMDSnd (GroupChat gInfo chatScopeInfo) ci')
                    else pure $ CRChatItemNotChanged user (AChatItem SCTGroup SMDSnd (GroupChat gInfo chatScopeInfo) ci)
                _ -> throwChatError CEInvalidChatItemUpdate
            CChatItem SMDRcv _ -> throwChatError CEInvalidChatItemUpdate
    CTLocal -> do
      unless (null mentions) $ throwCmdError "mentions are not supported in this chat"
      (nf@NoteFolder {noteFolderId}, cci) <- withFastStore $ \db -> (,) <$> getNoteFolder db user chatId <*> getLocalChatItem db user chatId itemId
      case cci of
        CChatItem SMDSnd ci@ChatItem {content = CISndMsgContent oldMC}
          | mc == oldMC -> pure $ CRChatItemNotChanged user (AChatItem SCTLocal SMDSnd (LocalChat nf) ci)
          | otherwise -> withFastStore' $ \db -> do
              currentTs <- getCurrentTime
              addInitialAndNewCIVersions db itemId (chatItemTs' ci, oldMC) (currentTs, mc)
              ci' <- updateLocalChatItem' db user noteFolderId ci (CISndMsgContent mc) True
              pure $ CRChatItemUpdated user (AChatItem SCTLocal SMDSnd (LocalChat nf) ci')
        _ -> throwChatError CEInvalidChatItemUpdate
    CTContactRequest -> throwCmdError "not supported"
    CTContactConnection -> throwCmdError "not supported"
  APIDeleteChatItem (ChatRef cType chatId scope) itemIds mode -> withUser $ \user -> case cType of
    CTDirect -> withContactLock "deleteChatItem" chatId $ do
      (ct, items) <- getCommandDirectChatItems user chatId itemIds
      deletions <- case mode of
        CIDMInternal -> deleteDirectCIs user ct items
        CIDMInternalMark -> markDirectCIsDeleted user ct items =<< liftIO getCurrentTime
        CIDMHistory -> throwChatError CEInvalidChatItemDelete
        CIDMBroadcast -> do
          assertDeletable items
          assertDirectAllowed user MDSnd ct XMsgDel_
          let msgIds = itemsMsgIds items
              events = map (\msgId -> XMsgDel msgId Nothing Nothing False) msgIds
          forM_ (L.nonEmpty events) $ \events' ->
            sendDirectContactMessages user ct events'
          if featureAllowed SCFFullDelete forUser ct
            then deleteDirectCIs user ct items
            else markDirectCIsDeleted user ct items =<< liftIO getCurrentTime
      pure $ CRChatItemsDeleted user deletions True False
    CTGroup -> withGroupLock "deleteChatItem" chatId $ do
      (g@(GIK gInfo _), items) <- getCommandGroupChatItems user chatId itemIds
      -- TODO [knocking] check scope for all items?
      chatScopeInfo <- mapM (getChatScopeInfo cxt user) scope
      deletions <- case mode of
        CIDMInternal
          | publicGroupEditor gInfo (membership gInfo) -> throwChatError CEInvalidChatItemDelete
          | otherwise -> deleteGroupCIs user gInfo chatScopeInfo items Nothing =<< liftIO getCurrentTime
        CIDMInternalMark -> do
          markGroupCIsDeleted user gInfo chatScopeInfo items Nothing =<< liftIO getCurrentTime
        CIDMBroadcast -> do
          recipients <- getGroupRecipients cxt user gInfo chatScopeInfo groupKnockingVersion
          assertDeletable items
          assertUserGroupRole gInfo GRObserver -- can still delete messages sent earlier
          let signedEvents = L.nonEmpty $ mapMaybe (delEventSigned g chatScopeInfo False) items
          mapM_ (sendGroupSignedMessages user g Nothing False recipients) signedEvents
          delGroupChatItems user gInfo chatScopeInfo items False
        CIDMHistory -> do
          unless (publicGroupEditor gInfo (membership gInfo)) $ throwChatError CEInvalidChatItemDelete
          recipients <- getGroupRecipients cxt user gInfo chatScopeInfo groupKnockingVersion
          let signedEvents = L.nonEmpty $ mapMaybe (delEventSigned g chatScopeInfo True) items
          mapM_ (sendGroupSignedMessages user g Nothing False recipients) signedEvents
          delGroupChatItems user gInfo chatScopeInfo items False
      pure $ CRChatItemsDeleted user deletions True False
    CTLocal -> do
      (nf, items) <- getCommandLocalChatItems user chatId itemIds
      deleteLocalCIs user nf items True False
    CTContactRequest -> throwCmdError "not supported"
    CTContactConnection -> throwCmdError "not supported"
    where
      assertDeletable :: forall c. ChatTypeI c => [CChatItem c] -> CM ()
      assertDeletable items = do
        currentTs <- liftIO getCurrentTime
        unless (all (itemDeletable currentTs) items) $ throwChatError CEInvalidChatItemDelete
        where
          itemDeletable :: UTCTime -> CChatItem c -> Bool
          itemDeletable currentTs (CChatItem msgDir ChatItem {meta = CIMeta {itemSharedMsgId, itemTs, itemDeleted}, content}) =
            case msgDir of
              -- We check with a 6 hour margin compared to CIMeta deletable to account for deletion on the border
              SMDSnd -> isJust itemSharedMsgId && deletable' content itemDeleted itemTs (nominalDay + 6 * 3600) currentTs
              SMDRcv -> False
      itemsMsgIds :: [CChatItem c] -> [SharedMsgId]
      itemsMsgIds = mapMaybe (\(CChatItem _ ChatItem {meta = CIMeta {itemSharedMsgId}}) -> itemSharedMsgId)
      -- history delete always signs (attributable owner action); self-delete signs iff the target was held signed (deniability)
      delEventSigned :: GroupInfoKeys -> Maybe GroupChatScopeInfo -> Bool -> CChatItem 'CTGroup -> Maybe (Maybe MsgSigning, ChatMsgEvent 'Json)
      delEventSigned g@(GIK gInfo _) chatScopeInfo onlyHistory (CChatItem _ ChatItem {meta = CIMeta {itemSharedMsgId, msgVerified}}) =
        delEvent <$> itemSharedMsgId
        where
          delEvent msgId =
            let evt = XMsgDel msgId Nothing (toMsgScope gInfo <$> chatScopeInfo) onlyHistory
             in (groupMsgSigning (onlyHistory || itemSigned) g evt, evt)
          itemSigned = case msgVerified of Just (MVSigned _) -> True; _ -> False
  APIDeleteMemberChatItem gId itemIds -> withUser $ \user -> withGroupLock "deleteChatItem" gId $ do
    (g@(GIK gInfo _), items) <- getCommandGroupChatItems user gId itemIds
    -- TODO [knocking] check scope is Nothing for all items? (prohibit moderation in support chats?)
    ms <- withFastStore' $ \db -> getGroupMembers db cxt user gInfo
    let recipients = filter memberCurrent ms
    deletions <- delGroupChatItemsForMembers user g Nothing recipients items
    pure $ CRChatItemsDeleted user deletions True False
  APIArchiveReceivedReports gId -> withUser $ \user -> withFastStore $ \db -> do
    g <- getGroupInfo db cxt user gId
    deleteTs <- liftIO getCurrentTime
    ciIds <- liftIO $ markReceivedGroupReportsDeleted db user g deleteTs
    pure $ CRGroupChatItemsDeleted user g ciIds True (Just $ membership g)
  APIDeleteReceivedReports gId itemIds mode -> withUser $ \user -> withGroupLock "deleteReports" gId $ do
    (g@(GIK gInfo _), items) <- getCommandGroupChatItems user gId itemIds
    unless (all isRcvReport items) $ throwCmdError "some items are not received reports"
    -- TODO [knocking] scope can be different for each item if reports are from different members
    -- TODO            (currently we pass Nothing as scope which is wrong)
    deletions <- case mode of
      CIDMInternal -> deleteGroupCIs user gInfo Nothing items Nothing =<< liftIO getCurrentTime
      CIDMInternalMark -> markGroupCIsDeleted user gInfo Nothing items Nothing =<< liftIO getCurrentTime
      CIDMHistory -> throwChatError CEInvalidChatItemDelete
      CIDMBroadcast -> do
        ms <- withFastStore' $ \db -> getGroupModerators db cxt user gInfo
        let recipients = filter memberCurrent ms
        delGroupChatItemsForMembers user g Nothing recipients items
    pure $ CRChatItemsDeleted user deletions True False
    where
      isRcvReport = \case
        CChatItem _ ChatItem {content = CIRcvMsgContent (MCReport {})} -> True
        _ -> False
  APIChatItemReaction (ChatRef cType chatId scope) itemId add reaction -> withUser $ \user -> case cType of
    CTDirect ->
      withContactLock "chatItemReaction" chatId $
        withFastStore (\db -> (,) <$> getContact db cxt user chatId <*> getDirectChatItem db user chatId itemId) >>= \case
          (ct, CChatItem md ci@ChatItem {meta = CIMeta {itemSharedMsgId = Just itemSharedMId}}) -> do
            unless (featureAllowed SCFReactions forUser ct) $
              throwCmdError $ "feature not allowed " <> T.unpack (chatFeatureNameText CFReactions)
            unless (ciReactionAllowed ci) $
              throwCmdError "reaction not allowed - chat item has no content"
            rs <- withFastStore' $ \db -> getDirectReactions db ct itemSharedMId True
            checkReactionAllowed rs
            (SndMessage {msgId}, _) <- sendDirectContactMessage user ct $ XMsgReact itemSharedMId Nothing Nothing reaction add
            createdAt <- liftIO getCurrentTime
            reactions <- withFastStore' $ \db -> do
              setDirectReaction db ct itemSharedMId True reaction add msgId createdAt
              liftIO $ getDirectCIReactions db ct itemSharedMId
            let ci' = CChatItem md ci {reactions}
                r = ACIReaction SCTDirect SMDSnd (DirectChat ct) $ CIReaction CIDirectSnd ci' createdAt reaction
            pure $ CRChatItemReaction user add r
          _ -> throwCmdError "reaction not possible - no shared item ID"
    CTGroup ->
      withGroupLock "chatItemReaction" chatId $ do
        -- TODO [knocking] check chat item scope?
        (gik@(GIK g@GroupInfo {membership} _), CChatItem md ci) <- withFastStore $ \db -> do
          gik@(GIK g _) <- getGroupInfoKeys db cxt user chatId
          (gik,) <$> getGroupCIWithReactions db user g itemId
        chatScopeInfo <- mapM (getChatScopeInfo cxt user) scope
        recipients <- getGroupRecipients cxt user g chatScopeInfo groupKnockingVersion
        case ci of
          ChatItem {meta = CIMeta {itemSharedMsgId = Just itemSharedMId}} -> do
            unless (groupFeatureAllowed SGFReactions g) $
              throwCmdError $ "feature not allowed " <> T.unpack (chatFeatureNameText CFReactions)
            unless (ciReactionAllowed ci) $
              throwCmdError "reaction not allowed - chat item has no content"
            let itemMemberId = memberId' <$> chatItemMember g ci
            rs <- withFastStore' $ \db -> getGroupReactions db g membership itemMemberId itemSharedMId True
            checkReactionAllowed rs
            SndMessage {msgId} <- sendGroupMessage user gik scope recipients False (XMsgReact itemSharedMId itemMemberId (toMsgScope g <$> chatScopeInfo) reaction add)
            createdAt <- liftIO getCurrentTime
            reactions <- withFastStore' $ \db -> do
              setGroupReaction db g membership itemMemberId itemSharedMId True reaction add msgId createdAt
              liftIO $ getGroupCIReactions db g itemMemberId itemSharedMId
            let ci' = CChatItem md ci {reactions}
                r = ACIReaction SCTGroup SMDSnd (GroupChat g chatScopeInfo) $ CIReaction CIGroupSnd ci' createdAt reaction
            pure $ CRChatItemReaction user add r
          _ -> throwCmdError "invalid reaction"
    CTLocal -> throwCmdError "not supported"
    CTContactRequest -> throwCmdError "not supported"
    CTContactConnection -> throwCmdError "not supported"
    where
      checkReactionAllowed rs = do
        when ((reaction `elem` rs) == add) $
          throwCmdError $ "reaction already " <> if add then "added" else "removed"
        when (add && length rs >= maxMsgReactions) $
          throwCmdError "too many reactions"
  APIGetReactionMembers userId groupId itemId reaction -> withUserId userId $ \user -> do
    memberReactions <- withStore $ \db -> do
      CChatItem _ ChatItem {meta = CIMeta {itemSharedMsgId = Just itemSharedMId}} <- getGroupChatItem db user groupId itemId
      liftIO $ getReactionMembers db cxt user groupId itemSharedMId reaction
    pure $ CRReactionMembers user memberReactions
  -- TODO [knocking] forward from scope?
  APIPlanForwardChatItems (ChatRef fromCType fromChatId _scope) itemIds -> withUser $ \user -> case fromCType of
    CTDirect -> planForward user . snd =<< getCommandDirectChatItems user fromChatId itemIds
    CTGroup -> planForward user . snd =<< getCommandGroupChatItems user fromChatId itemIds
    CTLocal -> planForward user . snd =<< getCommandLocalChatItems user fromChatId itemIds
    CTContactRequest -> throwCmdError "not supported"
    CTContactConnection -> throwCmdError "not supported"
    where
      planForward :: User -> [CChatItem c] -> CM ChatResponse
      planForward user items = do
        (itemIds', forwardErrors) <- unzip <$> mapM planItemForward items
        let forwardConfirmation = case catMaybes forwardErrors of
              [] -> Nothing
              errs -> Just $ case mainErr of
                FFENotAccepted _ -> FCFilesNotAccepted fileIds
                FFEInProgress -> FCFilesInProgress filesCount
                FFEMissing -> FCFilesMissing filesCount
                FFEFailed -> FCFilesFailed filesCount
                where
                  mainErr = minimum errs
                  fileIds = catMaybes $ map (\case FFENotAccepted ftId -> Just ftId; _ -> Nothing) errs
                  filesCount = length $ filter (mainErr ==) errs
        pure CRForwardPlan {user, itemsCount = length itemIds, chatItemIds = catMaybes itemIds', forwardConfirmation}
        where
          planItemForward :: CChatItem c -> CM (Maybe ChatItemId, Maybe ForwardFileError)
          planItemForward (CChatItem _ ci) = forwardMsgContent ci >>= maybe (pure (Nothing, Nothing)) (forwardContentPlan ci)
          forwardContentPlan :: ChatItem c d -> MsgContent -> CM (Maybe ChatItemId, Maybe ForwardFileError)
          forwardContentPlan ChatItem {file, meta = CIMeta {itemId}} mc = case file of
            Nothing -> pure (Just itemId, Nothing)
            Just CIFile {fileId, fileStatus, fileSource} -> case ciFileForwardError fileId fileStatus of
              Just err -> pure $ itemIdWithoutFile err
              Nothing -> case fileSource of
                Just CryptoFile {filePath} -> do
                  exists <- doesFileExist =<< lift (toFSFilePath filePath)
                  pure $ if exists then (Just itemId, Nothing) else itemIdWithoutFile FFEMissing
                Nothing -> pure $ itemIdWithoutFile FFEMissing
            where
              itemIdWithoutFile err = (if hasContent then Just itemId else Nothing, Just err)
              hasContent = case mc of
                MCText _ -> True
                MCLink {} -> True
                MCImage {} -> True
                MCVideo {text} -> text /= ""
                MCVoice {text} -> text /= ""
                MCFile t -> t /= ""
                MCReport {} -> True
                MCChat {} -> True
                MCUnknown {} -> True
  -- TODO [knocking] forward from / to scope
  APIForwardChatItems toChat@(ChatRef toCType toChatId toScope) sendAsGroup fromChat@(ChatRef fromCType fromChatId _fromScope) itemIds itemTTL -> withUser $ \user -> case toCType of
    CTDirect -> do
      cmrs <- prepareForward user
      case L.nonEmpty cmrs of
        Just cmrs' ->
          withContactLock "forwardChatItem, to contact" toChatId $
            sendContactContentMessages user toChatId False itemTTL cmrs'
        Nothing -> pure $ CRNewChatItems user []
    CTGroup -> do
      cmrs <- prepareForward user
      case L.nonEmpty cmrs of
        Just cmrs' ->
          withGroupLock "forwardChatItem, to group" toChatId $ do
            gInfo <- withFastStore $ \db -> getGroupInfoKeys db cxt user toChatId
            sendGroupContentMessages user gInfo toScope sendAsGroup False itemTTL False cmrs'
        Nothing -> pure $ CRNewChatItems user []
    CTLocal -> do
      cmrs <- prepareForward user
      case L.nonEmpty cmrs of
        Just cmrs' ->
          createNoteFolderContentItems user toChatId cmrs'
        Nothing -> pure $ CRNewChatItems user []
    CTContactRequest -> throwCmdError "not supported"
    CTContactConnection -> throwCmdError "not supported"
    where
      prepareForward :: User -> CM [ComposedMessageReq]
      prepareForward user = case fromCType of
        CTDirect -> withContactLock "forwardChatItem, from contact" fromChatId $ do
          (ct, items) <- getCommandDirectChatItems user fromChatId itemIds
          catMaybes <$> mapM (\ci -> ciComposeMsgReq ct ci <$$> prepareMsgReq ci) items
          where
            ciComposeMsgReq :: Contact -> CChatItem 'CTDirect -> (MsgContent, Maybe CryptoFile) -> ComposedMessageReq
            ciComposeMsgReq ct (CChatItem md ci) (mc', file) =
              let itemId = chatItemId' ci
                  ciff = forwardCIFF ci $ Just (CIFFContact (forwardName ct) (toMsgDirection md) (Just fromChatId) (Just itemId))
               in (composedMessage file mc', ciff, msgContentTexts mc', M.empty)
              where
                forwardName :: Contact -> ContactName
                forwardName Contact {profile = LocalProfile {displayName, localAlias}}
                  | localAlias /= "" = localAlias
                  | otherwise = displayName
        -- TODO [knocking] from scope?
        CTGroup -> withGroupLock "forwardChatItem, from group" fromChatId $ do
          (GIK gInfo _, items) <- getCommandGroupChatItems user fromChatId itemIds
          catMaybes <$> mapM (\ci -> ciComposeMsgReq gInfo ci <$$> prepareMsgReq ci) items
          where
            ciComposeMsgReq :: GroupInfo -> CChatItem 'CTGroup -> (MsgContent, Maybe CryptoFile) -> ComposedMessageReq
            ciComposeMsgReq gInfo (CChatItem md ci@ChatItem {mentions, formattedText, meta = CIMeta {itemSharedMsgId}}) (mc, file) = do
              let itemId = chatItemId' ci
                  fwdMemberId = memberId' <$> chatItemMember gInfo ci
                  fwdGroupType = itemSharedMsgId *> sourceGroupType gInfo
                  ciff = forwardCIFF ci $ Just (CIFFGroup (forwardName gInfo) (toMsgDirection md) (Just fromChatId) (Just itemId) fwdMemberId itemSharedMsgId fwdGroupType)
                  -- updates text to reflect current mentioned member names
                  (mc', _, mentions') = updatedMentionNames mc formattedText mentions
                  -- only includes mentions when forwarding to the same group
                  ciMentions = if toChat == fromChat then mentions' else M.empty
                  -- no need to have mentions in ComposedMessage, they are in ciMentions
               in (ComposedMessage file Nothing mc' M.empty, ciff, msgContentTexts mc', ciMentions)
              where
                forwardName :: GroupInfo -> ContactName
                forwardName GroupInfo {groupProfile = GroupProfile {displayName}} = displayName
                sourceGroupType :: GroupInfo -> Maybe GroupType
                sourceGroupType GroupInfo {groupProfile = GroupProfile {publicGroup}} = (\PublicGroupProfile {groupType} -> groupType) <$> publicGroup
        CTLocal -> do
          (_, items) <- getCommandLocalChatItems user fromChatId itemIds
          catMaybes <$> mapM (\ci -> ciComposeMsgReq ci <$$> prepareMsgReq ci) items
          where
            ciComposeMsgReq :: CChatItem 'CTLocal -> (MsgContent, Maybe CryptoFile) -> ComposedMessageReq
            ciComposeMsgReq (CChatItem _ ci) (mc', file) =
              let ciff = forwardCIFF ci Nothing
               in (composedMessage file mc', ciff, msgContentTexts mc', M.empty)
        CTContactRequest -> throwCmdError "not supported"
        CTContactConnection -> throwCmdError "not supported"
        where
          prepareMsgReq :: CChatItem c -> CM (Maybe (MsgContent, Maybe CryptoFile))
          prepareMsgReq (CChatItem md ci) = forwardMsgContent ci $>>= forwardContent ci . dropOwnerSig
            where
              dropOwnerSig = \case
                mc@MCChat {text, chatLink}
                  | SMDSnd <- md, fromChat == toChat -> mc
                  | otherwise -> MCChat {text, chatLink, ownerSig = Nothing}
                mc -> mc
          forwardCIFF :: ChatItem c d -> Maybe CIForwardedFrom -> Maybe CIForwardedFrom
          forwardCIFF ChatItem {meta = CIMeta {itemForwarded}} ciff = case itemForwarded of
            Nothing -> ciff
            Just CIFFUnknown -> ciff
            Just prevCIFF -> Just prevCIFF
          forwardContent :: ChatItem c d -> MsgContent -> CM (Maybe (MsgContent, Maybe CryptoFile))
          forwardContent ChatItem {file} mc = case file of
            Nothing -> pure $ Just (mc, Nothing)
            Just CIFile {fileName, fileStatus, fileSource = Just fromCF@CryptoFile {filePath}}
              | ciFileLoaded fileStatus ->
                  chatReadVar filesFolder >>= \case
                    Nothing ->
                      ifM (doesFileExist filePath) (pure $ Just (mc, Just fromCF)) (pure contentWithoutFile)
                    Just filesFolder -> do
                      let fsFromPath = filesFolder </> filePath
                      ifM
                        (doesFileExist fsFromPath)
                        ( do
                            newFileName <- liftIO $ maybe (pure fileName) (generateNewFileName fileName) $ mediaFilePrefix mc
                            fsNewPath <- liftIO $ filesFolder `uniqueCombine` newFileName
                            liftIO $ B.writeFile fsNewPath "" -- create empty file
                            encrypt <- chatReadVar encryptLocalFiles
                            cfArgs <- if encrypt then Just <$> (atomically . CF.randomArgs =<< asks random) else pure Nothing
                            let toCF = CryptoFile fsNewPath cfArgs
                            -- to keep forwarded file in case original is deleted
                            liftIOEither $ runExceptT $ withExceptT (ChatError . CEInternalError . show) $ copyCryptoFile (fromCF {filePath = fsFromPath} :: CryptoFile) toCF
                            pure $ Just (mc, Just (toCF {filePath = takeFileName fsNewPath} :: CryptoFile))
                        )
                        (pure contentWithoutFile)
            _ -> pure contentWithoutFile
            where
              contentWithoutFile = case mc of
                MCImage {} -> Just (mc, Nothing)
                MCLink {} -> Just (mc, Nothing)
                _ | contentText /= "" -> Just (MCText contentText, Nothing)
                _ -> Nothing
              contentText = msgContentText mc
          copyCryptoFile :: CryptoFile -> CryptoFile -> ExceptT CF.FTCryptoError IO ()
          copyCryptoFile fromCF@CryptoFile {filePath = fsFromPath, cryptoArgs = fromArgs} toCF@CryptoFile {cryptoArgs = toArgs} = do
            fromSizeFull <- getFileSize fsFromPath
            let fromSize = fromSizeFull - maybe 0 (const $ toInteger C.authTagSize) fromArgs
            CF.withFile fromCF ReadMode $ \fromH ->
              CF.withFile toCF WriteMode $ \toH -> do
                copyChunks fromH toH fromSize
                forM_ fromArgs $ \_ -> CF.hGetTag fromH
                forM_ toArgs $ \_ -> liftIO $ CF.hPutTag toH
            where
              copyChunks :: CF.CryptoFileHandle -> CF.CryptoFileHandle -> Integer -> ExceptT CF.FTCryptoError IO ()
              copyChunks r w size = do
                let chSize = min size U.chunkSize
                    chSize' = fromIntegral chSize
                    size' = size - chSize
                ch <- liftIO $ CF.hGet r chSize'
                when (B.length ch /= chSize') $ throwError $ CF.FTCEFileIOError "encrypting file: unexpected EOF"
                liftIO . CF.hPut w $ LB.fromStrict ch
                when (size' > 0) $ copyChunks r w size'
          mediaFilePrefix :: MsgContent -> Maybe FilePath
          mediaFilePrefix = \case
            MCImage {} -> Just imageFilePrefix
            MCVoice {} -> Just voiceFilePrefix
            MCVideo {} -> Just videoFilePrefix
            _ -> Nothing
          generateNewFileName fileName prefix = do
            currentDate <- liftIO getCurrentTime
            let formattedDate = formatTime defaultTimeLocale "%Y%m%d_%H%M%S" currentDate
            let ext = takeExtension fileName
            pure $ prefix <> formattedDate <> ext
  APIShareChatMsgContent (ChatRef CTGroup groupId _) toSendRef -> withUser $ \user -> do
    GIK GroupInfo {groupProfile = gp@GroupProfile {publicGroup}, membership = GroupMember {memberId, memberRole}} gks <-
      withFastStore $ \db -> getGroupInfoKeys db cxt user groupId
    case publicGroup of
      Nothing -> throwCmdError "not a public group"
      Just PublicGroupProfile {groupLink} -> do
        let signingKeys = case (memberRole, gks) of
              (GROwner, GKPublicGroup {groupRootKey = GRKPrivate _, memberPrivKey}) -> Just memberPrivKey
              _ -> Nothing
        ownerSig <-
          pure signingKeys $>>= \memberPrivKey ->
            mkLinkOwnerSig memberPrivKey groupLink (Just memberId) <$$> shareChatBinding user toSendRef
        let text = safeDecodeUtf8 $ strEncode groupLink
        pure $ CRChatMsgContent user MCChat {text, chatLink = MCLGroup groupLink gp, ownerSig}
  APIShareChatMsgContent _ _ -> throwCmdError "sharing is only supported for public groups"
  APIShareMyAddress toSendRef -> withUser $ \user -> do
    UserContactLink {connLinkContact = CCLink _ sl_, addressSettings} <- withFastStore (`getUserAddress` user)
    case sl_ of
      Nothing -> throwCmdError "your address has no short link to share"
      Just connLink -> do
        conn <- withFastStore $ \db -> getUserAddressConnection db cxt user
        ownerSig <-
          withAgent (`getConnLinkPrivKey` aConnId conn) $>>= \privKey ->
            mkLinkOwnerSig privKey connLink Nothing <$$> shareChatBinding user toSendRef
        let business = businessAddress addressSettings
            profile = userProfileDirect user Nothing Nothing True
            text = safeDecodeUtf8 $ strEncode connLink
        pure $ CRChatMsgContent user MCChat {text, chatLink = MCLContact {connLink, profile, business}, ownerSig}
  APIUserRead userId -> withUserId userId $ \user -> withFastStore' (`setUserChatsRead` user) >> ok user
  UserRead -> withUser $ \User {userId} -> processChatCommand cxt nm $ APIUserRead userId
  APIChatRead chatRef@(ChatRef cType chatId scope_) -> withUser $ \_ -> case cType of
    CTDirect -> do
      user <- withFastStore $ \db -> getUserByContactId db chatId
      ts <- liftIO getCurrentTime
      timedItems <- withFastStore' $ \db -> do
        timedItems <- getDirectUnreadTimedItems db user chatId
        updateDirectChatItemsRead db user chatId
        setDirectChatItemsDeleteAt db user chatId timedItems ts
      forM_ timedItems $ \(itemId, deleteAt) -> startProximateTimedItemThread user (chatRef, itemId) deleteAt
      ok user
    CTGroup -> do
      (user, gInfo) <- withFastStore $ \db -> do
        user <- getUserByGroupId db chatId
        gInfo <- getGroupInfo db cxt user chatId
        pure (user, gInfo)
      ts <- liftIO getCurrentTime
      case scope_ of
        Nothing -> do
          timedItems <- withFastStore' $ \db -> do
            timedItems <- getGroupUnreadTimedItems db user chatId Nothing
            updateGroupChatItemsRead db user gInfo
            setGroupChatItemsDeleteAt db user chatId timedItems ts
          forM_ timedItems $ \(itemId, deleteAt) -> startProximateTimedItemThread user (chatRef, itemId) deleteAt
          ok user
        Just scope -> do
          scopeInfo <- getChatScopeInfo cxt user scope
          (gInfo', m', timedItems) <- withFastStore' $ \db -> do
            timedItems <- getGroupUnreadTimedItems db user chatId (Just scope)
            (gInfo', m') <- updateSupportChatItemsRead db cxt user gInfo scopeInfo
            timedItems' <- setGroupChatItemsDeleteAt db user chatId timedItems ts
            pure (gInfo', m', timedItems')
          forM_ timedItems $ \(itemId, deleteAt) -> startProximateTimedItemThread user (chatRef, itemId) deleteAt
          pure $ CRMemberSupportChatRead user gInfo' m'
    CTLocal -> do
      user <- withFastStore $ \db -> getUserByNoteFolderId db chatId
      withFastStore' $ \db -> updateLocalChatItemsRead db user chatId
      ok user
    CTContactRequest -> throwCmdError "not supported"
    CTContactConnection -> throwCmdError "not supported"
  APIChatItemsRead chatRef@(ChatRef cType chatId scope) itemIds -> withUser $ \_ -> case cType of
    CTDirect -> do
      (user, ct) <- withFastStore $ \db -> do
        user <- getUserByContactId db chatId
        ct <- getContact db cxt user chatId
        pure (user, ct)
      timedItems <- withFastStore' $ \db -> do
        timedItems <- updateDirectChatItemsReadList db user chatId itemIds
        setDirectChatItemsDeleteAt db user chatId timedItems =<< getCurrentTime
      forM_ timedItems $ \(itemId, deleteAt) -> startProximateTimedItemThread user (chatRef, itemId) deleteAt
      pure $ CRItemsReadForChat user (AChatInfo SCTDirect $ DirectChat ct)
    CTGroup -> do
      (user, gInfo) <- withFastStore $ \db -> do
        user <- getUserByGroupId db chatId
        gInfo <- getGroupInfo db cxt user chatId
        pure (user, gInfo)
      chatScopeInfo <- mapM (getChatScopeInfo cxt user) scope
      (timedItems, gInfo') <- withFastStore $ \db -> do
        (timedItems, gInfo') <- updateGroupChatItemsReadList db cxt user gInfo chatScopeInfo itemIds
        timedItems' <- liftIO $ setGroupChatItemsDeleteAt db user chatId timedItems =<< getCurrentTime
        pure (timedItems', gInfo')
      forM_ timedItems $ \(itemId, deleteAt) -> startProximateTimedItemThread user (chatRef, itemId) deleteAt
      pure $ CRItemsReadForChat user (AChatInfo SCTGroup $ GroupChat gInfo' Nothing)
    CTLocal -> throwCmdError "not supported"
    CTContactRequest -> throwCmdError "not supported"
    CTContactConnection -> throwCmdError "not supported"
  APIChatUnread (ChatRef cType chatId scope) unreadChat -> withUser $ \user -> case cType of
    CTDirect -> do
      withFastStore $ \db -> do
        ct <- getContact db cxt user chatId
        liftIO $ updateContactUnreadChat db user ct unreadChat
      ok user
    -- TODO [knocking] set support chat as unread?
    CTGroup | isNothing scope -> do
      withFastStore $ \db -> do
        gInfo <- getGroupInfo db cxt user chatId
        liftIO $ updateGroupUnreadChat db user gInfo unreadChat
      ok user
    CTLocal -> do
      withFastStore $ \db -> do
        nf <- getNoteFolder db user chatId
        liftIO $ updateNoteFolderUnreadChat db user nf unreadChat
      ok user
    _ -> throwCmdError "not supported"
  APIDeleteChat cRef@(ChatRef cType chatId scope) cdm notice_ -> withUser $ \user@User {userId} -> case cType of
    CTDirect -> do
      ct <- withFastStore $ \db -> getContact db cxt user chatId
      when (any invalidNotice notice_) $ throwCmdError "notice ttl must be positive"
      when (isJust notice_ && not (noticeSupported ct)) $ throwCmdError "contact does not support notice"
      filesInfo <- withFastStore' $ \db -> getContactFileInfo db user ct
      withContactLock "deleteChat direct" chatId $
        case cdm of
          CDMFull notify -> do
            deleteCIFiles user filesInfo
            sendDelDeleteConns ct notify
            -- functions below are called in separate transactions to prevent crashes on android
            -- (possibly, race condition on integrity check?)
            withFastStore' $ \db -> do
              deleteContactConnections db user ct
              deleteContactFiles db user ct
            withFastStore $ \db -> deleteContact db user ct
            pure $ CRContactDeleted user ct
          CDMEntity notify -> do
            cancelFilesInProgress user filesInfo
            sendDelDeleteConns ct notify
            ct' <- withFastStore $ \db -> do
              liftIO $ deleteContactConnections db user ct
              liftIO $ void $ updateContactStatus db user ct CSDeletedByUser
              getContact db cxt user chatId
            pure $ CRContactDeleted user ct'
          CDMMessages -> do
            when (isJust notice_) $ throwCmdError "notice requires deleting the contact"
            void $ processChatCommand cxt nm $ APIClearChat cRef
            withFastStore' $ \db -> setContactChatDeleted db user ct True
            pure $ CRContactDeleted user ct {chatDeleted = True}
          CDMArchive -> do
            when (isJust notice_) $ throwCmdError "notice requires deleting the contact"
            withFastStore' $ \db -> setContactChatDeleted db user ct True
            pure $ CRContactDeleted user ct {chatDeleted = True}
      where
        noticeSupported ct = contactReady ct && contactActive ct && any (\Connection {peerChatVRange} -> maxVersion peerChatVRange >= linkNoticeVersion) (contactConn ct)
        sendDelDeleteConns ct notify = do
          let doSendDel = contactReady ct && contactActive ct && (notify || isJust notice_)
          when doSendDel $ void (sendDirectContactMessage user ct (XDirectDel (isJust notice_) notice_)) `catchAllErrors` const (pure ())
          contactConnIds <- map aConnId <$> withFastStore' (\db -> getContactConnections db cxt userId ct)
          deleteAgentConnectionsAsync' contactConnIds doSendDel
    CTContactConnection -> withConnectionLock "deleteChat contactConnection" chatId $ do
      when (isJust notice_) $ throwCmdError "notice is not supported for pending connections"
      when (cdm == CDMArchive) $ throwCmdError "archive is not supported for pending connections"
      conn@PendingContactConnection {pccAgentConnId = AgentConnId acId} <- withFastStore $ \db -> getPendingContactConnection db userId chatId
      deleteAgentConnectionAsync acId
      withFastStore' $ \db -> deletePendingContactConnection db userId chatId
      pure $ CRContactConnectionDeleted user conn
    CTGroup | isNothing scope -> do
      g@(GIK gInfo@GroupInfo {membership, businessChat} _) <- withFastStore $ \db -> getGroupInfoKeys db cxt user chatId
      let isOwner = memberRole' membership == GROwner
          canDelete = isOwner || not (memberCurrent membership)
          doSendDel = memberActive membership && isOwner
      unless canDelete $ throwChatError $ CEGroupUserRole gInfo GROwner
      filesInfo <- withFastStore' $ \db -> getGroupFileInfo db user gInfo
      let sendDelDeleteConns = do
            (members, recipients) <- getRecipients gInfo
            msgSigned <-
              if doSendDel
                then (\SndMessage {signedMsg_} -> isJust signedMsg_) <$> sendGroupMessage' user g recipients XGrpDel
                else pure False
            deleteGroupLinkIfExists user gInfo
            deleteMembersConnections' user members doSendDel
            updateCIGroupInvitationStatus user gInfo CIGISRejected `catchAllErrors` \_ -> pure ()
            pure msgSigned
      case cdm of
        CDMFull _ -> do
          removeCustomer gInfo businessChat
          withGroupLock "deleteChat group" chatId $ do
            deleteCIFiles user filesInfo
            -- the roster blob file has no chat item, so it is missed by getGroupFileInfo above
            cleanupGroupRosterFile user gInfo
            msgSigned <- sendDelDeleteConns
            withFastStore' $ \db -> deleteGroupChatItems db user gInfo
            withFastStore' $ \db -> cleanupHostGroupLinkConn db user gInfo
            withFastStore' $ \db -> deleteGroupMembers db user gInfo
            withFastStore' $ \db -> deleteGroup db user gInfo
            pure $ CRGroupDeletedUser user gInfo msgSigned (not doSendDel)
        CDMEntity _
          | doSendDel -> do
              removeCustomer gInfo businessChat
              withGroupLock "deleteChat group" chatId $ do
                cancelFilesInProgress user filesInfo
                msgSigned <- sendDelDeleteConns
                withFastStore' $ \db -> cleanupHostGroupLinkConn db user gInfo
                withFastStore' $ \db -> updateGroupMemberStatus db userId membership GSMemGroupDeleted
                pure $ CRGroupDeletedUser user gInfo {membership = membership {memberStatus = GSMemGroupDeleted}} msgSigned False
          | otherwise -> throwCmdError "keeping the conversation requires an active owner"
        _ -> throwCmdError "only full deletion or keeping the conversation is supported for groups"
      where
        getRecipients gInfo
          | useRelays' gInfo = do
              relays <- withFastStore' $ \db -> getGroupRelayMembers db cxt user gInfo
              pure (relays, relays)
          | otherwise = do
              ms <- withFastStore' $ \db -> getGroupMembers db cxt user gInfo
              pure (ms, filter memberCurrentOrPending ms)
        removeCustomer gInfo businessChat = forM_ notice_ $ \notice -> case businessChat of
          Just BusinessChatInfo {chatType = BCCustomer, customerId} -> do
            GroupMember {groupMemberId} <- withFastStore $ \db -> getGroupMemberByMemberId db cxt user gInfo customerId
            void $ processChatCommand cxt nm $ APIRemoveMembers chatId [groupMemberId] False (Just notice)
          _ -> throwCmdError "notice is supported only for business chats"
    _ -> throwCmdError "not supported"
  APIClearChat (ChatRef cType chatId scope) -> withUser $ \user@User {userId} -> case cType of
    CTDirect -> do
      ct <- withFastStore $ \db -> getContact db cxt user chatId
      filesInfo <- withFastStore' $ \db -> getContactFileInfo db user ct
      deleteCIFiles user filesInfo
      withFastStore' $ \db -> deleteContactCIs db user ct
      pure $ CRChatCleared user (AChatInfo SCTDirect $ DirectChat ct)
    CTGroup | isNothing scope -> do
      gInfo <- withFastStore $ \db -> getGroupInfo db cxt user chatId
      filesInfo <- withFastStore' $ \db -> getGroupFileInfo db user gInfo
      deleteCIFiles user filesInfo
      withFastStore' $ \db -> deleteGroupChatItemsMessages db user gInfo
      membersToDelete <- withFastStore' $ \db -> getGroupMembersForExpiration db cxt user gInfo
      forM_ membersToDelete $ \m -> withFastStore' $ \db -> deleteGroupMember db user m
      pure $ CRChatCleared user (AChatInfo SCTGroup $ GroupChat gInfo Nothing)
    CTLocal -> do
      nf <- withFastStore $ \db -> getNoteFolder db user chatId
      filesInfo <- withFastStore' $ \db -> getNoteFolderFileInfo db user nf
      deleteFilesLocally filesInfo
      withFastStore' $ \db -> deleteNoteFolderFiles db userId nf
      withFastStore' $ \db -> deleteNoteFolderCIs db user nf
      pure $ CRChatCleared user (AChatInfo SCTLocal $ LocalChat nf)
    _ -> throwCmdError "not supported"
  APIAcceptContact incognito connReqId -> withUser $ \user@User {userId} -> do
    uclData_ <- withFastStore $ \db -> do
      uclId_ <- getUserContactLinkIdByCReq db connReqId
      forM uclId_ $ \uclId -> do -- address may be deleted
        uclGLinkInfo <- getUserContactLinkById db userId uclId
        pure (uclId, uclGLinkInfo)
    withContactRequestLock "acceptContact" connReqId $ case uclData_ of
      Nothing -> do -- address was deleted
        when incognito $ throwCmdError "incognito not allowed when address is not found"
        cReq <- withFastStore $ \db -> getContactRequest db user connReqId
        (ct, _sqSecured) <- acceptCReq user cReq True
        pure $ CRAcceptingContactRequest user ct
      Just (uclId, (ucl@UserContactLink {shortLinkDataSet}, gLinkInfo_)) -> do
        when (shortLinkDataSet && incognito) $ throwCmdError "incognito not allowed for address with short link data"
        withUserContactLock "acceptContact" uclId $ do
          cReq <- withFastStore $ \db -> getContactRequest db user connReqId
          let contactUsed = isNothing gLinkInfo_ -- for redundancy, as group link requests are auto-accepted
          (ct, sqSecured) <- acceptCReq user cReq contactUsed
          when sqSecured $ sendWelcomeMsg user ct ucl cReq
          pure $ CRAcceptingContactRequest user ct
    where
      acceptCReq user cReq contactUsed = do
        (ct, conn, sqSecured) <- acceptContactRequest nm user cReq incognito
        ct' <- withStore' $ \db -> do
          updateContactAccepted db user ct contactUsed
          conn' <-
            if sqSecured
              then updateConnectionStatusFromTo db conn ConnNew ConnSndReady
              else pure conn
          pure ct {contactUsed, activeConn = Just conn'}
        pure (ct', sqSecured)
      sendWelcomeMsg user ct ucl UserContactRequest {welcomeSharedMsgId} =
        forM_ (autoReply $ addressSettings ucl) $ \mc -> case welcomeSharedMsgId of
          Just smId ->
            void $ sendDirectContactMessage user ct $ XMsgUpdate smId mc M.empty Nothing Nothing Nothing Nothing
          Nothing -> do
            (msg, _) <- sendDirectContactMessage user ct $ XMsgNew $ mcSimple mc
            ci <- saveSndChatItem user (CDDirectSnd ct) msg (CISndMsgContent mc)
            toView $ CEvtNewChatItems user [AChatItem SCTDirect SMDSnd (DirectChat ct) ci]
  APIRejectContact connReqId notify -> withUser $ \user -> do
    uclId_ <- withFastStore $ \db -> getUserContactLinkIdByCReq db connReqId
    withContactRequestLock "rejectContact" connReqId $ case uclId_ of
      Nothing -> rejectCReq user -- address was deleted
      Just uclId -> withUserContactLock "rejectContact" uclId $ rejectCReq user
    where
      rejectCReq user = do
        cReq@UserContactRequest {agentInvitationId = AgentInvId invId, contactId_} <-
          withFastStore $ \db -> getContactRequest db user connReqId
        withAgent $ \a -> rejectContact a NRMInteractive (aUserId user) invId (if notify then Just (strEncode CRRUserRejected) else Nothing)
        ct_ <-
          withFastStore $ \db -> do
            ct_ <- forM contactId_ $ \contactId -> do
              ct <- getContact db cxt user contactId
              deleteContact db user ct
              pure ct
            liftIO $ deleteContactRequest db user connReqId
            pure ct_
        pure $ CRContactRequestRejected user cReq ct_
  APISendServiceRequest userId sendTarget requestTimeout signKey request -> withUserId userId $ \user ->
    CRServiceResponse user <$> sendServiceRequestTo nm user sendTarget requestTimeout (C.unStored <$> signKey) request
  APISendServiceResponse userId requestId responseData -> withUserId userId $ \user -> do
    let AgentInvId invId = requestId
    connId <- withAgent $ \a -> sendServiceReplyAsync a "" (aUserId user) invId (LB.toStrict $ J.encode responseData)
    pure $ CRServiceReplyAccepted user (AgentConnId connId)
  APIGetWallet userId -> withUserId userId $ \user ->
    CRWallet user <$> withFastStore (`getWalletInfo` user)
  APICreateWallet -> withUser $ \user -> do
    entropy <- liftIO . newEntropy =<< asks random
    CRWallet user <$> withFastStore (`createWallet` entropy)
  APICreateWalletAccount userId -> withUserId userId $ \user -> do
    (entropy, n, _) <- withFastStore (`createAccount` user)
    g <- asks random
    CRWalletAddress user <$> liftError' (ChatError . CEInternalError) (deriveAccount g entropy n)
  APIExportWalletMnemonic -> withUser $ \user -> do
    now <- liftIO getCurrentTime
    CRWalletMnemonic user . masterMnemonic <$> withFastStore (\db -> setWalletWordsShown db now >> getWalletEntropy db)
  APIDeleteWallet -> withUser_ $ do
    deleted <- withFastStore $ \db -> ifM (liftIO $ hasNameOrders db) (pure False) (True <$ deleteWallet db)
    unless deleted $ throwCmdError "the wallet holds the keys of name orders"
    ok_
  APICheckNameCode userId code -> withUserId userId $ \user -> case parseNameOwnerCode code of
    Just ownerCode -> CRNameMoveCheck user <$> checkMovedName nm user ownerCode
    Nothing -> CRNameCodeCheck user <$> checkNameCode nm user code
  APISearchName userId (StrJSON domain) -> withUserId userId $ \user ->
    CRNameSearch user <$> searchName nm user domain
  APICreateNameOrder userId (StrJSON domain) opens code -> withUserId userId $ \user ->
    CRNameOrder user <$> draftNameOrder nm user domain opens code
  APIRegisterNameWithCode userId nameOrderId termsHash -> withUserId userId $ \user ->
    CRNameOrder user <$> registerNameWithCode nm user nameOrderId termsHash
  APIPayNameInBrowser userId nameOrderId termsHash -> withUserId userId $ \user ->
    uncurry (CRNameBrowserOrder user) <$> payNameInBrowser nm user nameOrderId termsHash
  APIDeleteNameOrder userId nameOrderId -> withUserId userId $ \user ->
    ok user <* deleteBrowserNameOrder nm user nameOrderId
  APIGetNameOrders userId -> withUserId userId $ \user -> do
    now <- namesNow
    orders <- withFastStore $ \db -> getNameOrders db user now
    wordsShown <- either (const False) (\WalletInfo {wordsShown} -> wordsShown) <$> withFastStore' (\db -> runExceptT $ getWalletInfo db user)
    when (any (nameOrderActive . storedNameOrder) orders) $ lift $ startNameOrderWork user
    pure $ CRNameOrders user (map storedNameOrder orders) wordsShown
  APIGetNameTerms userId (StrJSON domain) -> withUserId userId $ \user ->
    CRNameTerms user <$> orderableNameTerms nm user domain
  APISelectOrderName userId nameOrderId (StrJSON domain) opens termsHash -> withUserId userId $ \user ->
    CRNameOrder user <$> selectOrderName nm user nameOrderId domain opens termsHash
  APISignNameOrder userId nameOrderId termsHash -> withUserId userId $ \user ->
    CRNameOrder user <$> signNameOrderAgain nm user nameOrderId termsHash
  APIMoveName userId code termsHash -> withUserId userId $ \user ->
    maybe (throwNameOrderError NOEInvalidCode) (\ownerCode -> CRNameOrder user <$> moveName nm user ownerCode termsHash) $ parseNameOwnerCode code
  APIRemoveOrderName userId nameOrderId -> withUserId userId $ \user -> do
    serviceNow <- namesNow
    StoredNameOrder {nameOrder = NameOrder {opens, stage}} <- withStore $ \db -> getNameOrder db user serviceNow nameOrderId
    removed <- case (opens, stage) of
      (NOAddress, NOSPlaced {registration = RGRegistered {shownOn = NSOThis}}) -> pure $ APISetUserDomain userId Nothing
      (NOChannel {groupId}, NOSPlaced {registration = RGRegistered {shownOn = NSOThis}}) -> channelClaim user groupId Nothing
      _ -> throwNameOrderError NOENameNotShown
    _ <- processChatCommand cxt nm removed
    user' <- withStore (`getUser` userId)
    CRNameOrder user' . storedNameOrder <$> withStore (\db -> getNameOrder db user' serviceNow nameOrderId)
  CheckNameCode code -> withUser $ \User {userId} -> processChatCommand cxt nm $ APICheckNameCode userId code
  SearchName domain -> withUser $ \User {userId} -> processChatCommand cxt nm $ APISearchName userId domain
  RegisterName (StrJSON domain) code opens termsHash_ -> withUser $ \user@User {userId} -> do
    order@NameOrder {nameOrderId} <- draftNameOrder nm user domain opens (Just code)
    case termsHash_ of
      Just termsHash -> processChatCommand cxt nm $ APIRegisterNameWithCode userId nameOrderId termsHash
      Nothing -> pure $ CRNameOrder user order
  GetNameOrders -> withUser $ \User {userId} -> processChatCommand cxt nm $ APIGetNameOrders userId
  APISendCallInvitation contactId callType -> withUser $ \user -> do
    -- party initiating call
    ct <- withFastStore $ \db -> getContact db cxt user contactId
    assertDirectAllowed user MDSnd ct XCallInv_
    if featureAllowed SCFCalls forUser ct
      then do
        calls <- asks currentCalls
        withContactLock "sendCallInvitation" contactId $ do
          g <- asks random
          callId <- atomically $ CallId <$> C.randomBytes 16 g
          callUUID <- UUID.toText <$> liftIO V4.nextRandom
          dhKeyPair <- atomically $ if encryptedCall callType then Just <$> C.generateKeyPair g else pure Nothing
          ChatConfig {callVRange = callVR} <- asks config
          let invitation = CallInvitation {callType, callDhPubKey = fst <$> dhKeyPair, callVRange = Just $ CallVersionRange callVR}
              callState = CallInvitationSent {localCallType = callType, localDhPrivKey = snd <$> dhKeyPair}
          (msg, _) <- sendDirectContactMessage user ct (XCallInv callId invitation)
          ci <- saveSndChatItem user (CDDirectSnd ct) msg (CISndCall CISCallPending 0)
          let call' = Call {contactId, callId, callUUID, chatItemId = chatItemId' ci, callState, callTs = chatItemTs' ci}
          call_ <- atomically $ TM.lookupInsert contactId call' calls
          forM_ call_ $ \call -> updateCallItemStatus user ct call WCSDisconnected Nothing
          toView $ CEvtNewChatItems user [AChatItem SCTDirect SMDSnd (DirectChat ct) ci]
          ok user
      else throwCmdError $ "feature not allowed " <> T.unpack (chatFeatureNameText CFCalls)
  SendCallInvitation cName callType -> withUser $ \user -> do
    contactId <- withFastStore $ \db -> getContactIdByName db user cName
    processChatCommand cxt nm $ APISendCallInvitation contactId callType
  APIRejectCall contactId ->
    -- party accepting call
    withCurrentCall contactId $ \user ct Call {chatItemId, callState} -> case callState of
      CallInvitationReceived {} -> do
        let aciContent = ACIContent SMDRcv $ CIRcvCall CISCallRejected 0
        withFastStore' $ \db -> setDirectChatItemRead db user contactId chatItemId
        timed_ <- contactCITimed ct
        updateDirectChatItemView user ct chatItemId aciContent False False timed_ Nothing
        forM_ (timed_ >>= timedDeleteAt') $
          startProximateTimedItemThread user (ChatRef CTDirect contactId Nothing, chatItemId)
        pure Nothing
      _ -> throwChatError . CECallState $ callStateTag callState
  APISendCallOffer contactId WebRTCCallOffer {callType, rtcSession} ->
    -- party accepting call
    withCurrentCall contactId $ \user ct call@Call {callId, chatItemId, callState} -> case callState of
      CallInvitationReceived {peerCallType, localDhPubKey, sharedKey, callVersion} -> do
        let callDhPubKey = if encryptedCall callType then localDhPubKey else Nothing
            offer = CallOffer {callType, rtcSession, callDhPubKey, callVersion}
            callState' = CallOfferSent {localCallType = callType, peerCallType, localCallSession = rtcSession, sharedKey}
            aciContent = ACIContent SMDRcv $ CIRcvCall CISCallAccepted 0
        (SndMessage {msgId}, _) <- sendDirectContactMessage user ct (XCallOffer callId offer)
        withFastStore' $ \db -> setDirectChatItemRead db user contactId chatItemId
        updateDirectChatItemView user ct chatItemId aciContent False False Nothing $ Just msgId
        pure $ Just call {callState = callState'}
      _ -> throwChatError . CECallState $ callStateTag callState
  APISendCallAnswer contactId rtcSession ->
    -- party initiating call
    withCurrentCall contactId $ \user ct call@Call {callId, chatItemId, callState} -> case callState of
      CallOfferReceived {localCallType, peerCallType, peerCallSession, sharedKey} -> do
        let callState' = CallNegotiated {localCallType, peerCallType, localCallSession = rtcSession, peerCallSession, sharedKey}
            aciContent = ACIContent SMDSnd $ CISndCall CISCallNegotiated 0
        (SndMessage {msgId}, _) <- sendDirectContactMessage user ct (XCallAnswer callId CallAnswer {rtcSession})
        updateDirectChatItemView user ct chatItemId aciContent False False Nothing $ Just msgId
        pure $ Just call {callState = callState'}
      _ -> throwChatError . CECallState $ callStateTag callState
  APISendCallExtraInfo contactId rtcExtraInfo ->
    -- any call party
    withCurrentCall contactId $ \user ct call@Call {callId, callState} -> case callState of
      CallOfferSent {localCallType, peerCallType, localCallSession, sharedKey} -> do
        -- TODO update the list of ice servers in localCallSession
        void . sendDirectContactMessage user ct $ XCallExtra callId CallExtraInfo {rtcExtraInfo}
        let callState' = CallOfferSent {localCallType, peerCallType, localCallSession, sharedKey}
        pure $ Just call {callState = callState'}
      CallNegotiated {localCallType, peerCallType, localCallSession, peerCallSession, sharedKey} -> do
        -- TODO update the list of ice servers in localCallSession
        void . sendDirectContactMessage user ct $ XCallExtra callId CallExtraInfo {rtcExtraInfo}
        let callState' = CallNegotiated {localCallType, peerCallType, localCallSession, peerCallSession, sharedKey}
        pure $ Just call {callState = callState'}
      _ -> throwChatError . CECallState $ callStateTag callState
  APIEndCall contactId ->
    -- any call party
    withCurrentCall contactId $ \user ct call@Call {callId} -> do
      (SndMessage {msgId}, _) <- sendDirectContactMessage user ct (XCallEnd callId)
      updateCallItemStatus user ct call WCSDisconnected $ Just msgId
      pure Nothing
  APIGetCallInvitations -> withUser' $ \_ -> lift $ do
    calls <- asks currentCalls >>= readTVarIO
    let invs = mapMaybe callInvitation $ M.elems calls
    rcvCallInvitations <- rights <$> mapM rcvCallInvitation invs
    pure $ CRCallInvitations rcvCallInvitations
    where
      callInvitation Call {contactId, callUUID, callState, callTs} = case callState of
        CallInvitationReceived {peerCallType, sharedKey} -> Just (contactId, callUUID, callTs, peerCallType, sharedKey)
        _ -> Nothing
      rcvCallInvitation (contactId, callUUID, callTs, peerCallType, sharedKey) = runExceptT . withFastStore $ \db -> do
        user <- getUserByContactId db contactId
        contact <- getContact db cxt user contactId
        pure RcvCallInvitation {user, contact, callType = peerCallType, sharedKey, callUUID, callTs}
  APICallStatus contactId receivedStatus ->
    withCurrentCall contactId $ \user ct call ->
      updateCallItemStatus user ct call receivedStatus Nothing $> Just call
  APIUpdateProfile userId profile -> withUserProfileLock "updateProfile" $ withUserId userId (`updateProfile` profile)
  APISetUserDomain userId strDomain_ -> withUserProfileLock "setUserDomain" $ withUserId userId $ \user@User {profile = p@LocalProfile {contactLink, contactDomain}} -> do
    let domain_ = unStrJSON <$> strDomain_
    if (claimDomain <$> contactDomain) == domain_
      then pure $ CRUserProfileNoChange user
      else do
        cl' <- case domain_ of
          Nothing -> pure contactLink
          Just domain -> do
            UserContactLink {shortLinkDataSet, connLinkContact = CCLink _ sl_} <- withFastStore (`getUserAddress` user)
            case sl_ of
              Just sl | shortLinkDataSet -> do
                NameRecord {nrSimplexContact} <- resolveNameRecord user nm domain
                unless (nameResolvesTo sl nrSimplexContact) $ throwChatError $ CESimplexDomainNotReady domain SDENoValidLink
                pure $ Just (CLShort sl)
              _ -> throwCmdError "create the address short link and add it to name"
        let p' = (fromLocalProfile p :: Profile) {contactDomain = mkDomainClaim <$> domain_, contactLink = cl'}
        updateProfile_ user p' True $ withFastStore $ \db -> do
          user' <- updateUserProfile db user p'
          liftIO $ setUserSimplexDomain db user' domain_
  APISetContactPrefs contactId prefs' -> withUser $ \user -> do
    ct <- withFastStore $ \db -> getContact db cxt user contactId
    updateContactPrefs user ct prefs'
  APISetContactAlias contactId localAlias -> withUser $ \user@User {userId} -> do
    ct' <- withFastStore $ \db -> do
      ct <- getContact db cxt user contactId
      liftIO $ updateContactAlias db userId ct localAlias
    pure $ CRContactAliasUpdated user ct'
  APISetGroupAlias gId localAlias -> withUser $ \user@User {userId} -> do
    gInfo' <- withFastStore $ \db -> do
      gInfo <- getGroupInfo db cxt user gId
      liftIO $ updateGroupAlias db userId gInfo localAlias
    pure $ CRGroupAliasUpdated user gInfo'
  APISetConnectionAlias connId localAlias -> withUser $ \user@User {userId} -> do
    conn' <- withFastStore $ \db -> do
      conn <- getPendingContactConnection db userId connId
      liftIO $ updateContactConnectionAlias db userId conn localAlias
    pure $ CRConnectionAliasUpdated user conn'
  APISetUserUIThemes uId uiThemes -> withUser $ \user@User {userId} -> do
    user'@User {userId = uId'} <- withFastStore $ \db -> do
      user' <- getUser db uId
      liftIO $ setUserUIThemes db user' uiThemes
      pure user'
    when (userId == uId') $ chatWriteVar currentUser $ Just (user :: User) {uiThemes}
    ok user'
  APISetChatUIThemes (ChatRef cType chatId scope) uiThemes -> withUser $ \user -> case cType of
    CTDirect -> do
      withFastStore $ \db -> do
        ct <- getContact db cxt user chatId
        liftIO $ setContactUIThemes db user ct uiThemes
      ok user
    CTGroup | isNothing scope -> do
      withFastStore $ \db -> do
        g <- getGroupInfo db cxt user chatId
        liftIO $ setGroupUIThemes db user g uiThemes
      ok user
    _ -> throwCmdError "not supported"
  APISetGroupCustomData groupId customData_ -> withUser $ \user -> do
    withFastStore $ \db -> do
      g <- getGroupInfo db cxt user groupId
      liftIO $ setGroupCustomData db user g customData_
    ok user
  APISetContactCustomData contactId customData_ -> withUser $ \user -> do
    withFastStore $ \db -> do
      ct <- getContact db cxt user contactId
      liftIO $ setContactCustomData db user ct customData_
    ok user
  APIGetNtfToken -> withUser' $ \_ -> crNtfToken <$> withAgent getNtfToken
  APIRegisterToken token mode -> withUser $ \_ ->
    CRNtfTokenStatus <$> withAgent (\a -> registerNtfToken a nm token mode)
  APIVerifyToken token nonce code -> withUser $ \_ -> withAgent (\a -> verifyNtfToken a nm token nonce code) >> ok_
  APICheckToken token -> withUser $ \_ ->
    CRNtfTokenStatus <$> withAgent (\a -> checkNtfToken a nm token)
  APIDeleteToken token -> withUser $ \_ -> withAgent (`deleteNtfToken` token) >> ok_
  APIGetNtfConns nonce encNtfInfo -> withUser $ \_ -> do
    ntfInfos <- withAgent $ \a -> getNotificationConns a nonce encNtfInfo
    (errs, ntfMsgs) <- lift $ partitionEithers <$> withStoreBatch' (\db -> map (getMsgConn db) (L.toList ntfInfos))
    unless (null errs) $ toView $ CEvtChatErrors errs
    pure $ CRNtfConns $ catMaybes ntfMsgs
    where
      getMsgConn :: DB.Connection -> NotificationInfo -> IO (Maybe NtfConn)
      getMsgConn db NotificationInfo {ntfConnId, ntfDbQueueId, ntfMsgMeta = nMsgMeta} = do
        let agentConnId = AgentConnId ntfConnId
            mkNtfConn user connEntity = NtfConn {user, agentConnId, agentDbQueueId = ntfDbQueueId, connEntity, expectedMsg_ = expectedMsgInfo <$> nMsgMeta}
        getUserByAConnId db agentConnId
          $>>= \user -> fmap (mkNtfConn user) . eitherToMaybe <$> runExceptT (getConnectionEntity db cxt user agentConnId)
  APIGetConnNtfMessages connMsgs -> withUser $ \_ -> do
    msgs <- lift $ withAgent' (`getConnectionMessages` connMsgs)
    let ntfMsgs = L.map receivedMsgInfo msgs
    pure $ CRConnNtfMessages ntfMsgs
  GetUserProtoServers (AProtocolType p) -> withUser $ \user -> withServerProtocol p $ do
    srvs <- withFastStore (`getUserServers` user)
    liftIO $ CRUserServers user <$> groupByOperator (onlyProtocolServers p srvs)
  SetUserProtoServers (AProtocolType (p :: SProtocolType p)) srvs -> withUser $ \user@User {userId} -> withServerProtocol p $ do
    userServers_ <- liftIO . groupByOperator =<< withFastStore (`getUserServers` user)
    case L.nonEmpty userServers_ of
      Nothing -> throwCmdError "no servers"
      Just userServers -> case srvs of
        [] -> throwCmdError "no servers"
        _ -> do
          srvs' <- mapM aUserServer srvs
          processChatCommand cxt nm $ APISetUserServers userId $ L.map (updatedServers p srvs') userServers
    where
      aUserServer :: AProtoServerWithAuth -> CM (AUserServer p)
      aUserServer (AProtoServerWithAuth p' srv) = case testEquality p p' of
        Just Refl -> pure $ AUS SDBNew $ newUserServer srv
        Nothing -> throwCmdError $ "incorrect server protocol: " <> B.unpack (strEncode srv)
  APITestProtoServer userId srv@(AProtoServerWithAuth _ server) -> withUserId userId $ \user -> do
    r <- lift $ withAgent' $ \a -> testProtocolServer a nm (aUserId user) server
    pure $ uncurry (CRServerTestResult user srv) $ either ((,Nothing) . Just) (Nothing,) r
  TestProtoServer srv -> withUser $ \User {userId} ->
    processChatCommand cxt nm $ APITestProtoServer userId srv
  APITestChatRelay userId address -> withUserId userId $ \user -> do
    let failAt step e = pure $ CRChatRelayTestResult user Nothing (Just $ RelayTestFailure step e)
    r <- tryAllErrors $ getShortLinkConnReq nm user address
    case r of
      Left e -> failAt RTSGetLink e
      Right (FixedLinkData {rootKey}, _, cReq, sLinkData_) ->
        case sLinkData_ of
          Just (SLDRelayAddress RelayAddressLinkData {relayProfile}) -> do
            let failWithProfile step e =
                  pure $ CRChatRelayTestResult user (Just relayProfile) (Just $ RelayTestFailure step e)
            lift (withAgent' (`connRequestAgentVersion` cReq)) >>= \case
              Nothing -> failWithProfile RTSConnect (ChatError $ CERelayTestError "invalid connection request")
              Just _ -> do
                let chatV = initialChatVersion
                subMode <- chatReadVar subscriptionMode
                (connId, _) <- withAgent $ \a -> prepareConnectionToJoin a (aUserId user) True cReq PQSupportOff
                conn@Connection {connId = testCId} <- withFastStore $ \db ->
                  createRelayTestConnection db cxt user connId ConnPrepared chatV subMode
                challenge <- drgRandomBytes 32
                testVar <- newEmptyTMVarIO
                let acId = aConnId conn
                    relayTest = RelayTest {challenge, rootKey, result = testVar}
                chatRelayTests_ <- asks chatRelayTests
                atomically $ TM.insert acId relayTest chatRelayTests_
                testResult <- tryAllErrors $ do
                  dm <- encodeConnInfo $ XGrpRelayTest challenge Nothing
                  void $ withAgent $ \a -> joinConnection a nm (aUserId user) acId True cReq dm PQSupportOff subMode
                  liftIO $ timeout 40000000 $ atomically $ takeTMVar testVar
                atomically $ TM.delete acId chatRelayTests_
                withFastStore' $ \db -> deleteConnectionRecord db user testCId
                deleteAgentConnectionAsync acId
                case testResult of
                  Left e -> failWithProfile RTSConnect e
                  Right Nothing -> failWithProfile RTSWaitResponse (ChatError $ CERelayTestError "timeout")
                  Right (Just Nothing) -> pure $ CRChatRelayTestResult user (Just relayProfile) Nothing
                  Right (Just (Just failure)) -> pure $ CRChatRelayTestResult user (Just relayProfile) (Just failure)
          _ -> failAt RTSDecodeLink (ChatError $ CERelayTestError "no relay address link data")
  TestChatRelay address -> withUser $ \User {userId} ->
    processChatCommand cxt nm $ APITestChatRelay userId address
  APIAllowRelayGroup groupId -> withUser $ \user -> do
    gInfo' <- withStore $ \db -> allowRelayGroup db cxt user groupId
    pure $ CRRelayGroupAllowed user gInfo'
  GetUserChatRelays -> withUser $ \user -> do
    srvs <- withFastStore (`getUserServers` user)
    liftIO $ CRUserServers user <$> groupByOperator (onlyRelays srvs)
  SetUserChatRelays relays -> withUser $ \user@User {userId} -> do
    userServers_ <- liftIO . groupByOperator =<< withFastStore (`getUserServers` user)
    case L.nonEmpty userServers_ of
      Nothing -> throwCmdError "no relays"
      Just userServers -> case relays of
        [] -> throwCmdError "no relays"
        _ -> do
          let relays' = map aUserRelay relays
          processChatCommand cxt nm $ APISetUserServers userId $ L.map (updatedRelays relays') userServers
    where
      aUserRelay :: CLINewRelay -> AUserChatRelay
      aUserRelay CLINewRelay {address, name} = AUCR SDBNew $ newChatRelay (mkRelayProfile name Nothing) [""] address
  APIGetServerOperators -> CRServerOperatorConditions <$> withFastStore getServerOperators
  APISetServerOperators operators -> do
    as <- asks randomAgentServers
    (opsConds, srvs) <- withFastStore $ \db -> do
      liftIO $ setServerOperators db operators
      opsConds <- getServerOperators db
      let ops = serverOperators opsConds
          ops' = map Just ops <> [Nothing]
          opDomains = operatorDomains ops
      liftIO $ fmap (opsConds,) . mapM (getServers db as ops' opDomains) =<< getUsers db
    lift $ withAgent' $ \a -> forM_ srvs $ \(auId, (smp', xftp')) -> do
      setProtocolServers a auId smp'
      setProtocolServers a auId xftp'
    pure $ CRServerOperatorConditions opsConds
    where
      getServers :: DB.Connection -> RandomAgentServers -> [Maybe ServerOperator] -> [(Text, ServerOperator)] -> User -> IO (UserId, (NonEmpty (ServerCfg 'PSMP), NonEmpty (ServerCfg 'PXFTP)))
      getServers db as ops opDomains user = do
        smpSrvs <- getProtocolServers db SPSMP user
        xftpSrvs <- getProtocolServers db SPXFTP user
        chatRelays <- getChatRelays db user
        uss <- groupByOperator (ops, smpSrvs, xftpSrvs, chatRelays)
        pure $ (aUserId user,) $ useServers as opDomains uss
  SetServerOperators operatorsRoles -> do
    ops <- serverOperators <$> withFastStore getServerOperators
    ops' <- mapM (updateOp ops) operatorsRoles
    processChatCommand cxt nm $ APISetServerOperators ops'
    where
      updateOp :: [ServerOperator] -> ServerOperatorRoles -> CM ServerOperator
      updateOp ops r =
        case find (\ServerOperator {operatorId = DBEntityId opId} -> operatorId' r == opId) ops of
          Just op -> pure op {enabled = enabled' r, smpRoles = smpRoles' r, xftpRoles = xftpRoles' r}
          Nothing -> throwError $ ChatErrorStore $ SEOperatorNotFound $ operatorId' r
  APIGetUserServers userId -> withUserId userId $ \user -> withFastStore $ \db -> do
    CRUserServers user <$> (liftIO . groupByOperator =<< getUserServers db user)
  APISetUserServers userId userServers -> withUserId userId $ \user -> do
    (errors, warnings) <- validateAllUsersServers userId $ L.toList userServers
    unless (null errors) $ throwCmdError $ "user servers validation error(s): " <> show errors
    unless (null warnings) $ logWarn $ "user servers validation warning(s): " <> tshow warnings
    uss <- withFastStore $ \db -> do
      ts <- liftIO getCurrentTime
      mapM (setUserServers db user ts) userServers
    as <- asks randomAgentServers
    lift $ withAgent' $ \a -> do
      let auId = aUserId user
          opDomains = operatorDomains $ mapMaybe operator' $ L.toList uss
          (smp', xftp') = useServers as opDomains uss
      setProtocolServers a auId smp'
      setProtocolServers a auId xftp'
    ok_
  APIValidateServers userId userServers -> withUserId userId $ \user ->
    uncurry (CRUserServersValidation user) <$> validateAllUsersServers userId userServers
  APIGetUsageConditions -> do
    (usageConditions, acceptedConditions) <- withFastStore $ \db -> do
      usageConditions <- getCurrentUsageConditions db
      acceptedConditions <- liftIO $ getLatestAcceptedConditions db
      pure (usageConditions, acceptedConditions)
    -- TODO if db commit is different from source commit, conditionsText should be nothing in response
    pure
      CRUsageConditions
        { usageConditions,
          conditionsText = usageConditionsText,
          acceptedConditions
        }
  APISetConditionsNotified condId -> do
    currentTs <- liftIO getCurrentTime
    withFastStore' $ \db -> setConditionsNotified db condId currentTs
    ok_
  APIAcceptConditions condId opIds -> withFastStore $ \db -> do
    currentTs <- liftIO getCurrentTime
    acceptConditions db condId opIds currentTs
    CRServerOperatorConditions <$> getServerOperators db
  APISetChatTTL userId (ChatRef cType chatId scope) newTTL_ ->
    withUserId userId $ \user -> checkStoreNotChanged $ withChatLock "setChatTTL" $ do
      (oldTTL_, globalTTL, ttlCount) <- withStore $ \db -> do
        oldTTL <- getSetChatTTL db user
        globalTTL <- liftIO $ getChatItemTTL db user
        ttlCount <- liftIO $ getChatTTLCount db user
        pure (oldTTL, globalTTL, ttlCount)
      let newTTL = fromMaybe globalTTL newTTL_
          oldTTL = fromMaybe globalTTL oldTTL_
      when (newTTL > 0 && (newTTL < oldTTL || oldTTL == 0)) $ do
        lift $ setExpireCIFlag user False
        expireChat user globalTTL `catchAllErrors` eToView
      lift $ setChatItemsExpiration user globalTTL ttlCount
      ok user
    where
      getSetChatTTL db currentUser = case cType of
        CTDirect -> do
          Contact {contactId} <- getContact db cxt currentUser chatId
          liftIO $ getDirectChatTTL db contactId <* setDirectChatTTL db contactId newTTL_
        CTGroup | isNothing scope -> do
          GroupInfo {groupId} <- getGroupInfo db cxt currentUser chatId
          liftIO $ getGroupChatTTL db groupId <* setGroupChatTTL db groupId newTTL_
        _ -> pure Nothing
      expireChat user globalTTL = do
        currentTs <- liftIO getCurrentTime
        case cType of
          CTDirect -> expireContactChatItems user cxt globalTTL chatId
          CTGroup | isNothing scope ->
            let createdAtCutoff = addUTCTime (-43200 :: NominalDiffTime) currentTs
              in expireGroupChatItems user cxt globalTTL createdAtCutoff chatId
          _ -> throwCmdError "not supported"
  SetChatTTL chatName newTTL -> withUser' $ \user@User {userId} -> do
    chatRef <- getChatRef user chatName
    processChatCommand cxt nm $ APISetChatTTL userId chatRef newTTL
  GetChatTTL chatName -> withUser' $ \user -> do
    -- TODO [knocking] support scope in CLI apis
    ChatRef cType chatId _ <- getChatRef user chatName
    ttl <- case cType of
      CTDirect -> withFastStore' (`getDirectChatTTL` chatId)
      CTGroup -> withFastStore' (`getGroupChatTTL` chatId)
      _ -> throwCmdError "not supported"
    pure $ CRChatItemTTL user ttl
  APISetChatItemTTL userId newTTL -> withUserId userId $ \user ->
    checkStoreNotChanged $
      withChatLock "setChatItemTTL" $ do
        (oldTTL, ttlCount) <- withFastStore' $ \db ->
          (,) <$> getChatItemTTL db user <* setChatItemTTL db user newTTL <*> getChatTTLCount db user
        when (newTTL > 0 && (newTTL < oldTTL || oldTTL == 0)) $ do
          lift $ setExpireCIFlag user False
          expireChatItems user newTTL True
        lift $ setChatItemsExpiration user newTTL ttlCount
        ok user
  SetChatItemTTL newTTL_ -> withUser' $ \User {userId} -> do
    processChatCommand cxt nm $ APISetChatItemTTL userId newTTL_
  APIGetChatItemTTL userId -> withUserId' userId $ \user -> do
    ttl <- withFastStore' (`getChatItemTTL` user)
    pure $ CRChatItemTTL user (Just ttl)
  GetChatItemTTL -> withUser' $ \User {userId} -> do
    processChatCommand cxt nm $ APIGetChatItemTTL userId
  APISetNetworkConfig cfg -> withUser' $ \_ -> withAgent (`setNetworkConfig` cfg) >> ok_
  APIGetNetworkConfig -> withUser' $ \_ ->
    CRNetworkConfig <$> lift getNetworkConfig
  SetNetworkConfig simpleNetCfg -> do
    cfg <- (`updateNetworkConfig` simpleNetCfg) <$> lift getNetworkConfig
    void . processChatCommand cxt nm $ APISetNetworkConfig cfg
    pure $ CRNetworkConfig cfg
  APISetNetworkInfo info -> lift (withAgent' (`setUserNetworkInfo` info)) >> ok_
  ReconnectAllServers -> withUser' $ \_ -> lift (withAgent' reconnectAllServers) >> ok_
  ReconnectServer userId srv -> withUserId userId $ \user -> do
    lift (withAgent' $ \a -> reconnectSMPServer a (aUserId user) srv)
    ok_
  APISetChatSettings (ChatRef cType chatId scope) chatSettings -> withUser $ \user -> case cType of
    CTDirect -> do
      ct <- withFastStore $ \db -> do
        ct <- getContact db cxt user chatId
        liftIO $ updateContactSettings db user chatId chatSettings
        pure ct
      forM_ (contactConnId ct) $ \connId ->
        withAgent $ \a -> toggleConnectionNtfs a connId (chatHasNtfs chatSettings)
      ok user
    CTGroup | isNothing scope -> do
      ms <- withFastStore $ \db -> do
        gInfo <- getGroupInfo db cxt user chatId
        ms <- liftIO $ getMembers db gInfo
        liftIO $ updateGroupSettings db user chatId chatSettings
        pure ms
      forM_ (filter memberActive ms) $ \m -> forM_ (memberConnId m) $ \connId ->
        withAgent (\a -> toggleConnectionNtfs a connId $ chatHasNtfs chatSettings) `catchAllErrors` eToView
      ok user
      where
        getMembers db gInfo
          | useRelays' gInfo = getGroupRelayMembers db cxt user gInfo
          | otherwise = getGroupMembers db cxt user gInfo
    _ -> throwCmdError "not supported"
  APISetMemberSettings gId gMemberId settings -> withUser $ \user -> do
    m <- withFastStore $ \db -> do
      liftIO $ updateGroupMemberSettings db user gId gMemberId settings
      getGroupMember db cxt user gId gMemberId
    let ntfOn = not (memberBlocked m)
    toggleNtf m ntfOn
    ok user
  APIContactInfo contactId -> withUser $ \user@User {userId} -> do
    -- [incognito] print user's incognito profile for this contact
    ct@Contact {activeConn} <- withFastStore $ \db -> getContact db cxt user contactId
    incognitoProfile <- case activeConn of
      Nothing -> pure Nothing
      Just Connection {customUserProfileId} ->
        forM customUserProfileId $ \profileId -> withFastStore (\db -> getProfileById db userId profileId)
    connectionStats <- mapM (withAgent . flip getConnectionServers) (contactConnId ct)
    pure $ CRContactInfo user ct connectionStats (fmap fromLocalProfile incognitoProfile)
  APIContactQueueInfo contactId -> withUser $ \user -> do
    ct@Contact {activeConn} <- withFastStore $ \db -> getContact db cxt user contactId
    case activeConn of
      Just conn -> getConnQueueInfo user conn
      Nothing -> throwChatError $ CEContactNotActive ct
  APIGroupInfo gId -> withUser $ \user ->
    CRGroupInfo user <$> withFastStore (\db -> getGroupInfo db cxt user gId)
  APIGetUpdatedGroupLinkData groupId -> withUser $ \user -> do
    gInfo@GroupInfo {groupProfile = p} <- withFastStore $ \db -> getGroupInfo db cxt user groupId
    case p of
      GroupProfile {publicGroup = Just PublicGroupProfile {groupLink = sLnk, publicGroupId}} | useRelays' gInfo -> do
        (FixedLinkData {linkEntityId}, ContactLinkData _ UserContactData {relays = currentRelayLinks}, _, sLinkData_) <- getShortLinkConnReq' nm user sLnk
        unless ((B64UrlByteString <$> linkEntityId) == Just publicGroupId) $ throwChatError CEInvalidConnReq
        gInfo' <- case shortLinkGroupData =<< sLinkData_ of
          Just sLinkData -> (\(g, _, _) -> g) <$> updateGroupFromLinkData user gInfo sLinkData Nothing
          _ -> pure gInfo
        when (memberRole' (membership gInfo) /= GROwner && memberCurrent (membership gInfo)) $
          withGroupLock "syncSubscriberRelays" groupId $
            syncSubscriberRelays user gInfo' currentRelayLinks
        pure $ CRGroupInfo user gInfo'
      _ -> throwCmdError "group link data not available"
  APIGroupMemberInfo gId gMemberId -> withUser $ \user -> do
    (g, m) <- withFastStore $ \db -> (,) <$> getGroupInfo db cxt user gId <*> getGroupMember db cxt user gId gMemberId
    connectionStats <- mapM (withAgent . flip getConnectionServers) (memberConnId m)
    pure $ CRGroupMemberInfo user g m connectionStats
  APIGroupMemberQueueInfo gId gMemberId -> withUser $ \user -> do
    GroupMember {activeConn} <- withFastStore $ \db -> getGroupMember db cxt user gId gMemberId
    case activeConn of
      Just conn -> getConnQueueInfo user conn
      Nothing -> throwChatError CEGroupMemberNotActive
  APISwitchContact contactId -> withUser $ \user -> do
    ct <- withFastStore $ \db -> getContact db cxt user contactId
    case contactConnId ct of
      Just connId -> do
        connectionStats <- withAgent $ \a -> switchConnectionAsync a "" connId
        pure $ CRContactSwitchStarted user ct connectionStats
      Nothing -> throwChatError $ CEContactNotActive ct
  APISwitchGroupMember gId gMemberId -> withUser $ \user -> do
    (g, m) <- withFastStore $ \db -> (,) <$> getGroupInfo db cxt user gId <*> getGroupMember db cxt user gId gMemberId
    case memberConnId m of
      Just connId -> do
        connectionStats <- withAgent (\a -> switchConnectionAsync a "" connId)
        pure $ CRGroupMemberSwitchStarted user g m connectionStats
      _ -> throwChatError CEGroupMemberNotActive
  APIAbortSwitchContact contactId -> withUser $ \user -> do
    ct <- withFastStore $ \db -> getContact db cxt user contactId
    case contactConnId ct of
      Just connId -> do
        connectionStats <- withAgent $ \a -> abortConnectionSwitch a connId
        pure $ CRContactSwitchAborted user ct connectionStats
      Nothing -> throwChatError $ CEContactNotActive ct
  APIAbortSwitchGroupMember gId gMemberId -> withUser $ \user -> do
    (g, m) <- withFastStore $ \db -> (,) <$> getGroupInfo db cxt user gId <*> getGroupMember db cxt user gId gMemberId
    case memberConnId m of
      Just connId -> do
        connectionStats <- withAgent $ \a -> abortConnectionSwitch a connId
        pure $ CRGroupMemberSwitchAborted user g m connectionStats
      _ -> throwChatError CEGroupMemberNotActive
  APISyncContactRatchet contactId force -> withUser $ \user -> withContactLock "syncContactRatchet" contactId $ do
    ct <- withFastStore $ \db -> getContact db cxt user contactId
    case contactConn ct of
      Just conn@Connection {pqSupport} -> do
        cStats@ConnectionStats {ratchetSyncState = rss} <- withAgent $ \a -> synchronizeRatchet a (aConnId conn) pqSupport force
        createInternalChatItem user (CDDirectSnd ct) (CISndConnEvent $ SCERatchetSync rss Nothing) Nothing
        pure $ CRContactRatchetSyncStarted user ct cStats
      Nothing -> throwChatError $ CEContactNotActive ct
  APISyncGroupMemberRatchet gId gMemberId force -> withUser $ \user -> withGroupLock "syncGroupMemberRatchet" gId $ do
    (g, m) <- withFastStore $ \db -> (,) <$> getGroupInfo db cxt user gId <*> getGroupMember db cxt user gId gMemberId
    case memberConnId m of
      Just connId -> do
        cStats@ConnectionStats {ratchetSyncState = rss} <- withAgent $ \a -> synchronizeRatchet a connId PQSupportOff force
        (g', m', scopeInfo) <- mkGroupChatScope g m
        createInternalChatItem user (CDGroupSnd g' scopeInfo) (CISndConnEvent . SCERatchetSync rss . Just $ groupMemberRef m') Nothing
        pure $ CRGroupMemberRatchetSyncStarted user g' m' cStats
      _ -> throwChatError CEGroupMemberNotActive
  APIGetContactCode contactId -> withUser $ \user -> do
    ct@Contact {activeConn} <- withFastStore $ \db -> getContact db cxt user contactId
    case activeConn of
      Just conn@Connection {connId} -> do
        code <- getConnectionCode $ aConnId conn
        ct' <- case contactSecurityCode ct of
          Just SecurityCode {securityCode}
            | sameVerificationCode code securityCode -> pure ct
            | otherwise -> do
                withFastStore' $ \db -> setConnectionVerified db user connId Nothing
                pure (ct :: Contact) {activeConn = Just $ (conn :: Connection) {connectionCode = Nothing}}
          _ -> pure ct
        pure $ CRContactCode user ct' code
      Nothing -> throwChatError $ CEContactNotActive ct
  APIGetGroupMemberCode gId gMemberId -> withUser $ \user -> do
    (g, m@GroupMember {activeConn}) <- withFastStore $ \db -> (,) <$> getGroupInfo db cxt user gId <*> getGroupMember db cxt user gId gMemberId
    if useRelays' g
      then do
        code <- getChannelMemberCode g m
        m' <- case memberSecurityCode m of
          Just SecurityCode {securityCode}
            | sameVerificationCode code securityCode -> pure m
            | otherwise -> do
                withFastStore' $ \db -> setGroupMemberVerified db user (groupMemberId' m) Nothing
                pure m {memberVerifiedCode = Nothing}
          _ -> pure m
        pure $ CRGroupMemberCode user g m' code
      else case activeConn of
        Just conn@Connection {connId} -> do
          code <- getConnectionCode $ aConnId conn
          m' <- case memberSecurityCode m of
            Just SecurityCode {securityCode}
              | sameVerificationCode code securityCode -> pure m
              | otherwise -> do
                  withFastStore' $ \db -> setConnectionVerified db user connId Nothing
                  pure (m :: GroupMember) {activeConn = Just $ (conn :: Connection) {connectionCode = Nothing}}
            _ -> pure m
          pure $ CRGroupMemberCode user g m' code
        _ -> throwChatError CEGroupMemberNotActive
  APIVerifyContact contactId code -> withUser $ \user -> do
    ct@Contact {activeConn} <- withFastStore $ \db -> getContact db cxt user contactId
    case activeConn of
      Just conn -> verifyConnectionCode user conn code
      Nothing -> throwChatError $ CEContactNotActive ct
  APIVerifyGroupMember gId gMemberId code -> withUser $ \user -> do
    (g, m@GroupMember {activeConn}) <- withFastStore $ \db -> (,) <$> getGroupInfo db cxt user gId <*> getGroupMember db cxt user gId gMemberId
    if useRelays' g
      then verifyChannelMemberCode user g m code
      else case activeConn of
        Just conn -> verifyConnectionCode user conn code
        _ -> throwChatError CEGroupMemberNotActive
  APIEnableContact contactId -> withUser $ \user -> do
    ct@Contact {activeConn} <- withFastStore $ \db -> getContact db cxt user contactId
    case activeConn of
      Just conn -> do
        withFastStore' $ \db -> setAuthErrCounter db user conn 0
        ok user
      Nothing -> throwChatError $ CEContactNotActive ct
  APIEnableGroupMember gId gMemberId -> withUser $ \user -> do
    GroupMember {activeConn} <- withFastStore $ \db -> getGroupMember db cxt user gId gMemberId
    case activeConn of
      Just conn -> do
        withFastStore' $ \db -> setAuthErrCounter db user conn 0
        ok user
      _ -> throwChatError CEGroupMemberNotActive
  SetShowMessages cName ntfOn -> updateChatSettings cName (\cs -> cs {enableNtfs = ntfOn})
  SetSendReceipts cName rcptsOn_ -> updateChatSettings cName (\cs -> cs {sendRcpts = rcptsOn_})
  SetShowMemberMessages gName mName showMessages -> withUser $ \user -> do
    (gId, mId) <- getGroupAndMemberId user gName mName
    gInfo <- withFastStore $ \db -> getGroupInfo db cxt user gId
    m <- withFastStore $ \db -> getGroupMember db cxt user gId mId
    let GroupInfo {membership = GroupMember {memberRole = membershipRole}} = gInfo
    when (membershipRole >= GRModerator) $ throwChatError $ CECantBlockMemberForSelf gInfo m showMessages
    let settings = (memberSettings m) {showMessages}
    processChatCommand cxt nm $ APISetMemberSettings gId mId settings
  ContactInfo cName -> withContactName cName APIContactInfo
  ShowGroupInfo gName -> withUser $ \user -> do
    groupId <- withFastStore $ \db -> getGroupIdByName db user gName
    processChatCommand cxt nm $ APIGroupInfo groupId
  GroupMemberInfo gName mName -> withMemberName gName mName APIGroupMemberInfo
  ContactQueueInfo cName -> withContactName cName APIContactQueueInfo
  GroupMemberQueueInfo gName mName -> withMemberName gName mName APIGroupMemberQueueInfo
  SwitchContact cName -> withContactName cName APISwitchContact
  SwitchGroupMember gName mName -> withMemberName gName mName APISwitchGroupMember
  AbortSwitchContact cName -> withContactName cName APIAbortSwitchContact
  AbortSwitchGroupMember gName mName -> withMemberName gName mName APIAbortSwitchGroupMember
  SyncContactRatchet cName force -> withContactName cName $ \ctId -> APISyncContactRatchet ctId force
  SyncGroupMemberRatchet gName mName force -> withMemberName gName mName $ \gId mId -> APISyncGroupMemberRatchet gId mId force
  GetContactCode cName -> withContactName cName APIGetContactCode
  GetGroupMemberCode gName mName -> withMemberName gName mName APIGetGroupMemberCode
  VerifyContact cName code -> withContactName cName (`APIVerifyContact` code)
  VerifyGroupMember gName mName code -> withMemberName gName mName $ \gId mId -> APIVerifyGroupMember gId mId code
  EnableContact cName -> withContactName cName APIEnableContact
  EnableGroupMember gName mName -> withMemberName gName mName $ \gId mId -> APIEnableGroupMember gId mId
  ChatHelp section -> pure $ CRChatHelp section
  Welcome -> withUser $ pure . CRWelcome
  APIAddContact userId incognito -> withUserId userId $ \user -> do
    -- [incognito] generate profile for connection
    incognitoProfile <- if incognito then Just <$> liftIO (generateIncognitoProfile user) else pure Nothing
    subMode <- chatReadVar subscriptionMode
    (preparedReq, preparedParams@PreparedLinkParams {plpLinkKey = LinkKey linkKey}) <- withAgent $ \a -> prepareInvitationLink a (aUserId user) IKUsePQ Nothing
    linkProfile <- presentUserBadge user incognitoProfile (Just $ PHLink linkKey) $ userProfileDirect user incognitoProfile Nothing True
    let userData = contactShortLinkData linkProfile {contactDomain = Nothing} Nothing
        userLinkData = UserInvLinkData userData
    (connId, ccLink) <- withAgent $ \a -> createInvitationForLink a nm (aUserId user) True preparedReq preparedParams userLinkData subMode
    ccLink' <- shortenCreatedLink ccLink
    -- TODO PQ pass minVersion from the current range
    conn <- withFastStore' $ \db -> createDirectConnection db user connId ccLink' Nothing ConnNew incognitoProfile subMode initialChatVersion PQSupportOn
    pure $ CRInvitation user ccLink' conn
  AddContact incognito -> withUser $ \User {userId} ->
    processChatCommand cxt nm $ APIAddContact userId incognito
  APISetConnectionIncognito connId incognito -> withUser $ \user@User {userId} -> do
    conn <- withFastStore $ \db -> getPendingContactConnection db userId connId
    let PendingContactConnection {pccConnStatus, customUserProfileId, connLinkInv} = conn
    case (pccConnStatus, customUserProfileId, incognito) of
      (ConnNew, Nothing, True) -> do
        incognitoProfile <- liftIO $ generateIncognitoProfile user
        sLnk <- updatePCCShortLinkData conn $ userProfileDirect user (Just incognitoProfile) Nothing True
        conn' <- withFastStore' $ \db -> do
          pId <- createIncognitoProfile db user incognitoProfile
          updatePCCIncognito db user conn (Just pId) sLnk
        pure $ CRConnectionIncognitoUpdated user conn' (Just incognitoProfile)
      (ConnNew, Just pId, False) -> do
        sLnk <- updatePCCShortLinkData conn =<< presentUserBadge user Nothing (linkPresHeader <$> (connShortLink' =<< connLinkInv)) (userProfileDirect user Nothing Nothing True)
        conn' <- withFastStore' $ \db -> do
          deletePCCIncognitoProfile db user pId
          updatePCCIncognito db user conn Nothing sLnk
        pure $ CRConnectionIncognitoUpdated user conn' Nothing
      _ -> throwChatError CEConnectionIncognitoChangeProhibited
  APIChangeConnectionUser connId newUserId -> withUser $ \user@User {userId} -> do
    conn <- withFastStore $ \db -> getPendingContactConnection db userId connId
    let PendingContactConnection {pccConnStatus, connLinkInv} = conn
    case (pccConnStatus, connLinkInv) of
      (ConnNew, Just _ccLink) -> do
        newUser <- privateGetUser newUserId
        conn' <- recreateConn user conn newUser
        pure $ CRConnectionUserChanged user conn conn' newUser
      _ -> throwChatError CEConnectionUserChangeProhibited
    where
      recreateConn user conn@PendingContactConnection {customUserProfileId, connLinkInv} newUser = do
        subMode <- chatReadVar subscriptionMode
        let short = isJust $ connShortLink' =<< connLinkInv
        (agConnId, ccLink) <-
          if short
            then do
              (preparedReq, preparedParams@PreparedLinkParams {plpLinkKey = LinkKey linkKey}) <- withAgent $ \a -> prepareInvitationLink a (aUserId newUser) IKPQOn Nothing
              userLinkData <- UserInvLinkData . (`contactShortLinkData` Nothing) <$> presentUserBadge newUser Nothing (Just $ PHLink linkKey) (userProfileDirect newUser Nothing Nothing True)
              withAgent $ \a -> createInvitationForLink a nm (aUserId newUser) True preparedReq preparedParams userLinkData subMode
            else withAgent $ \a -> createConnection a nm (aUserId newUser) True False SCMInvitation Nothing Nothing IKPQOn True subMode
        ccLink' <- shortenCreatedLink ccLink
        conn' <- withFastStore' $ \db -> do
          deleteConnectionRecord db user connId
          forM_ customUserProfileId $ \profileId ->
            deletePCCIncognitoProfile db user profileId
          createDirectConnection db newUser agConnId ccLink' Nothing ConnNew Nothing subMode initialChatVersion PQSupportOn
        deleteAgentConnectionAsync (aConnId' conn)
        pure conn'
  APIConnectPlan userId (Just ct) resolveMode linkOwnerSig_ -> withUserId userId $ \user -> do
    (ccLink, planSimplexName, otherSimplexName, plan) <- connectPlan user ct resolveMode linkOwnerSig_ Nothing
    pure $ CRConnectionPlan user ccLink planSimplexName otherSimplexName plan
  APIConnectPlan _ Nothing _ _ -> throwChatError CEInvalidConnReq
  APIPrepareContact userId accLink verifiedDomain contactSLinkData -> withUserId userId $ \user -> do
    let ContactShortLinkData {profile = profile@Profile {contactDomain}, message, business, chatLayout} = contactSLinkData
        vDomain = unStrJSON <$> verifiedDomain
        domain_ = if vDomain == (claimDomain <$> contactDomain) then vDomain else Nothing
    welcomeSharedMsgId <- forM message $ \_ -> getSharedMsgId
    case accLink of
      ACCL SCMContact ccLink
        | business -> do
            let Profile {preferences} = profile
                groupPreferences = maybe defaultBusinessGroupPrefs businessGroupPrefs preferences
                groupProfile = businessGroupProfile profile groupPreferences chatLayout
            gVar <- asks random
            (gInfo, hostMember_, moved) <- withStore $ \db -> do
              (g, hm_) <- createPreparedGroup db gVar cxt user groupProfile True ccLink welcomeSharedMsgId False GRMember Nothing domain_
              (g, hm_,) <$> if isJust domain_ then liftIO (setOtherNameChatsMoved db user (GroupChat g Nothing)) else pure ([], [])
            nameMovedToView user moved
            hostMember <- maybe (throwCmdError "no host member") pure hostMember_
            void $ createChatItem user (CDGroupSnd gInfo Nothing) False CIChatBanner Nothing Nothing (Just epochStart)
            let cd = CDGroupRcv gInfo Nothing hostMember
                createItem sharedMsgId content = createChatItem user cd True content sharedMsgId Nothing Nothing
                cInfo = GroupChat gInfo Nothing
            void $ createGroupFeatureItems_ user cd True CIRcvGroupFeature gInfo
            aci <- mapM (createItem welcomeSharedMsgId . CIRcvMsgContent) message
            let chat = case aci of
                  Just (AChatItem SCTGroup dir _ ci) -> Chat cInfo [CChatItem dir ci] emptyChatStats {unreadCount = 1, minUnreadItemId = chatItemId' ci}
                  _ -> Chat cInfo [] emptyChatStats
            pure $ CRNewPreparedChat user $ AChat SCTGroup chat
      ACCL m (CCLink cReq sLnk) -> do
        let ctLayout = case m of SCMContact -> chatLayout; SCMInvitation -> Nothing
        (ct, moved) <- withStore $ \db -> do
          ct <- createPreparedContact db cxt user (linkPresHeader <$> sLnk) profile accLink welcomeSharedMsgId ctLayout (True <$ domain_)
          (ct,) <$> if isJust domain_ then liftIO (setOtherNameChatsMoved db user (DirectChat ct)) else pure ([], [])
        nameMovedToView user moved
        void $ createChatItem user (CDDirectSnd ct) False CIChatBanner Nothing Nothing (Just epochStart)
        let cd = CDDirectRcv ct
            createItem sharedMsgId content = createChatItem user cd False content sharedMsgId Nothing Nothing
            cInfo = DirectChat ct
        void $ createItem Nothing $ CIRcvDirectE2EEInfo $ e2eInfoEncrypted $ connRequestPQEncryption cReq
        void $ createFeatureEnabledItems_ user ct
        aci <- mapM (createItem welcomeSharedMsgId . CIRcvMsgContent) message
        let chat = case aci of
              Just (AChatItem SCTDirect dir _ ci) -> Chat cInfo [CChatItem dir ci] emptyChatStats {unreadCount = 1, minUnreadItemId = chatItemId' ci}
              _ -> Chat cInfo [] emptyChatStats
        pure $ CRNewPreparedChat user $ AChat SCTDirect chat
  APIPrepareGroup userId ccLink direct verifiedDomain groupSLinkData -> withUserId userId $ \user -> do
    let GroupShortLinkData {groupProfile = gp@GroupProfile {description}} = groupSLinkData
        vDomain = unStrJSON <$> verifiedDomain
        domain_ = if vDomain == groupClaim gp then vDomain else Nothing
    welcomeSharedMsgId <- forM description $ \_ -> getSharedMsgId
    (gInfo, hostMember_) <- preparedGroupFromLink user ccLink direct groupSLinkData welcomeSharedMsgId domain_
    void $ createChatItem user (CDGroupSnd gInfo Nothing) False CIChatBanner Nothing Nothing (Just epochStart)
    let cd = maybe (CDChannelRcv gInfo Nothing) (CDGroupRcv gInfo Nothing) hostMember_
        cInfo = GroupChat gInfo Nothing
    void $ createGroupFeatureItems_ user cd True CIRcvGroupFeature gInfo
    aci <- forM description $ \descr -> createChatItem user cd True (CIRcvMsgContent $ MCText descr) welcomeSharedMsgId Nothing Nothing
    let chat = case aci of
          Just (AChatItem SCTGroup dir _ ci) -> Chat cInfo [CChatItem dir ci] emptyChatStats {unreadCount = 1, minUnreadItemId = chatItemId' ci}
          _ -> Chat cInfo [] emptyChatStats
    pure $ CRNewPreparedChat user $ AChat SCTGroup chat
  APIChangePreparedContactUser contactId newUserId -> withUser $ \user -> do
    ct@Contact {preparedContact} <- withFastStore $ \db -> getContact db cxt user contactId
    when (isNothing preparedContact) $ throwCmdError "contact doesn't have link to connect"
    when (isJust $ contactConn ct) $ throwCmdError "contact already has connection"
    newUser <- privateGetUser newUserId
    (ct', moved) <- withFastStore $ \db -> do
      ct'@Contact {profile = LocalProfile {contactDomainVerified}} <- updatePreparedContactUser db cxt user ct newUser
      (ct',) <$> if contactDomainVerified == Just DVVerified then liftIO (setOtherNameChatsMoved db newUser (DirectChat ct')) else pure ([], [])
    nameMovedToView newUser moved
    -- create changed feature items (new user may have different preferences)
    lift $ createContactChangedFeatureItems user ct ct'
    pure $ CRContactUserChanged user ct newUser ct'
  APIChangePreparedGroupUser groupId newUserId -> withUser $ \user -> do
    gInfo <- withFastStore $ \db -> getGroupInfo db cxt user groupId
    when (isNothing $ preparedGroup gInfo) $ throwCmdError "group doesn't have link to connect"
    hostMember_ <-
      if useRelays' gInfo
        then pure Nothing
        else do
          hostMember <- withFastStore $ \db -> getHostMember db cxt user groupId
          when (isJust $ memberConn hostMember) $ throwCmdError "host member already has connection"
          pure $ Just hostMember
    newUser <- privateGetUser newUserId
    (gInfo', moved) <- withFastStore $ \db -> do
      gInfo'@GroupInfo {groupDomainVerified} <- updatePreparedGroupUser db cxt user gInfo hostMember_ newUser
      (gInfo',) <$> if groupDomainVerified == Just DVVerified then liftIO (setOtherNameChatsMoved db newUser (GroupChat gInfo' Nothing)) else pure ([], [])
    nameMovedToView newUser moved
    pure $ CRGroupUserChanged user gInfo newUser gInfo'
  APIConnectPreparedContact contactId incognito msgContent_ -> withUser $ \user -> do
    ct@Contact {preparedContact} <- withFastStore $ \db -> getContact db cxt user contactId
    case preparedContact of
      Nothing -> throwCmdError "contact doesn't have link to connect"
      Just PreparedContact {connLinkToConnect = ACCL SCMInvitation ccLink} -> do
        (_, customUserProfile) <- connectViaInvitation user incognito ccLink (Just contactId) `catchAllErrors` \e -> do
          -- get updated contact, in case connection was started - in UI it would lock ability to change
          -- user or incognito profile for contact, in case server received request while client got network error
          ct' <- withFastStore $ \db -> getContact db cxt user contactId
          toView $ CEvtChatInfoUpdated user (AChatInfo SCTDirect $ DirectChat ct')
          throwError e
        -- get updated contact with connection
        ct' <- withFastStore $ \db -> getContact db cxt user contactId
        -- create changed feature items (connecting incognito sends default preferences, instead of user preferences)
        lift . when incognito $ createContactChangedFeatureItems user ct ct'
        forM_ msgContent_ $ \mc -> do
          let evt = XMsgNew $ mcSimple mc
          (msg, _) <- sendDirectContactMessage user ct' evt
          ci <- saveSndChatItem user (CDDirectSnd ct') msg (CISndMsgContent mc)
          toView $ CEvtNewChatItems user [AChatItem SCTDirect SMDSnd (DirectChat ct') ci]
        pure $ CRStartedConnectionToContact user ct' customUserProfile
      Just PreparedContact {connLinkToConnect = ACCL SCMContact ccLink, welcomeSharedMsgId, requestSharedMsgId} -> do
        msg_ <- forM msgContent_ $ \mc -> case requestSharedMsgId of
          Just smId -> pure (smId, mc)
          Nothing -> do
            smId <- getSharedMsgId
            withFastStore' $ \db -> setRequestSharedMsgIdForContact db contactId smId
            pure (smId, mc)
        r <- connectViaContact user (Just $ PCEContact ct) incognito ccLink welcomeSharedMsgId msg_ `catchAllErrors` \e -> do
          -- get updated contact, in case connection was started - in UI it would lock ability to change
          -- user or incognito profile for contact, in case server received request while client got network error
          ct' <- withFastStore $ \db -> getContact db cxt user contactId
          toView $ CEvtChatInfoUpdated user (AChatInfo SCTDirect $ DirectChat ct')
          throwError e
        case r of
          CVRSentInvitation _conn customUserProfile -> do
            -- get updated contact with connection
            ct' <- withFastStore $ \db -> getContact db cxt user contactId
            -- create changed feature items (connecting incognito sends default preferences, instead of user preferences)
            lift . when incognito $ createContactChangedFeatureItems user ct ct'
            forM_ msg_ $ \(sharedMsgId, mc) -> do
              ci <- createChatItem user (CDDirectSnd ct') False (CISndMsgContent mc) (Just sharedMsgId) Nothing Nothing
              toView $ CEvtNewChatItems user [ci]
            pure $ CRStartedConnectionToContact user ct' customUserProfile
          CVRConnectedContact ct' -> pure $ CRContactAlreadyExists user ct'
  APIConnectPreparedGroup {groupId, incognito, ownerContact, msgContent_} -> withUser $ \user -> do
    g@(GIK gInfo _) <- withFastStore $ \db -> getGroupInfoKeys db cxt user groupId
    case gInfo of
      GroupInfo {preparedGroup = Nothing} -> throwCmdError "group doesn't have link to connect"
      GroupInfo {useRelays = BoolDef True, preparedGroup = Just PreparedGroup {connLinkToConnect}} -> do
        checkLinkNotice $ connFullLink connLinkToConnect
        sLnk <- case connShortLink' connLinkToConnect of
          Just sl -> pure sl
          Nothing -> throwChatError $ CEException "failed to retrieve relays: no short link"
        (FixedLinkData {linkEntityId, rootKey}, ContactLinkData _ UserContactData {owners, relays}, mainCReq@(CRContactUri crData e2e), sLinkData_) <- getShortLinkConnReq nm user sLnk
        let groupSLinkData_ = shortLinkGroupData =<< sLinkData_
        -- Validate link entity ID matches group profile's publicGroupId (relay groups must have both)
        case groupSLinkData_ of
          Just sLinkData@GroupShortLinkData {groupProfile = GroupProfile {publicGroup = Just PublicGroupProfile {publicGroupId}}}
            | (B64UrlByteString <$> linkEntityId) == Just publicGroupId -> void $ updateGroupFromLinkData user gInfo sLinkData Nothing
          _ -> throwChatError CEInvalidConnReq
        let publicGroupData_ = groupSLinkData_ >>= \GroupShortLinkData {publicGroupData} -> publicGroupData
            publicMemberCount_ = (\PublicGroupData {publicMemberCount} -> publicMemberCount) <$> publicGroupData_
        -- Prepare group record once before connecting to relays (updatePreparedRelayedGroup):
        -- set group link info and incognito profile, generate and store membership keys
        incognitoProfile <- if incognito then Just <$> liftIO (generateIncognitoProfile user) else pure Nothing
        let cReqHash = contactCReqHash $ CRContactUri crData {crScheme = SSSimplex} e2e
        g'@(GIK gInfo' _) <- withFastStore $ \db -> do
          g'@(GIK gInfo' _) <- updatePreparedRelayedGroup db cxt user gInfo mainCReq cReqHash incognitoProfile rootKey publicMemberCount_
          -- Pre-emptively create owner members with trusted keys from link data
          forM_ owners $ \OwnerAuth {ownerId, ownerKey} -> do
            let ctId_ = case ownerContact of
                  Just GroupOwnerContact {contactId, memberId}
                    | memberId == MemberId ownerId -> Just contactId
                  _ -> Nothing
            void $ createLinkOwnerMember db cxt user gInfo' ctId_ (MemberId ownerId) ownerKey
          pure g'
        rs <- withGroupLock "connectPreparedGroup" groupId $
          mapConcurrently (connectToRelay user g') relays
        let relayFailed = \case (_, _, Left _) -> True; _ -> False
            (failed, succeeded) = partition relayFailed rs
        if null succeeded
          then do
            -- Updated group info (connLinkPreparedConnection) - in UI it would lock ability to change
            -- user or incognito profile for group, in case server received request while client got network error
            toView $ CEvtChatInfoUpdated user (AChatInfo SCTGroup $ GroupChat gInfo' Nothing)
            -- Prefer throwing temporary network connection error to enable retry
            case find isTempErr failed <|> listToMaybe failed of
              Just (_, _, Left e) -> throwError e
              _ -> throwChatError $ CEException "no relay connection results" -- shouldn't happen
          else do
            gInfo'' <- withFastStore $ \db -> do
              liftIO $ setPreparedGroupStartedConnection db groupId
              getGroupInfo db cxt user groupId
            -- Async retry failed relays with temporary errors
            let retryable = [(l, m) | r@(l, m, _) <- failed, isTempErr r]
            void $ mapConcurrently (uncurry $ retryRelayConnectionAsync gInfo') retryable
            let relayResults = [RelayConnectionResult m (leftToMaybe r) | (_, m, r) <- rs]
            pure $ CRStartedConnectionToGroup user gInfo'' incognitoProfile relayResults
        where
          leftToMaybe (Left e) = Just e
          leftToMaybe _ = Nothing
          isTempErr = \case
            (_, _, Left ChatErrorAgent {agentError = e}) -> temporaryOrHostError e
            _ -> False
          retryRelayConnectionAsync gInfo' relayLink relayMember@GroupMember {activeConn} = do
            forM_ activeConn $ \conn -> do
              deleteAgentConnectionAsync $ aConnId conn
              withStore' $ \db -> deleteConnectionRecord db user (dbConnId conn)
            createRelayConnectionAsync user gInfo' relayMember relayLink
      GroupInfo {preparedGroup = Just PreparedGroup {connLinkToConnect, welcomeSharedMsgId, requestSharedMsgId}} -> do
        hostMember <- withFastStore $ \db -> getHostMember db cxt user groupId
        msg_ <- forM msgContent_ $ \mc -> case requestSharedMsgId of
          Just smId -> pure (smId, mc)
          Nothing -> do
            smId <- getSharedMsgId
            withFastStore' $ \db -> setRequestSharedMsgIdForGroup db groupId smId
            pure (smId, mc)
        r <- connectViaContact user (Just $ PCEGroup g hostMember) incognito connLinkToConnect welcomeSharedMsgId msg_ `catchAllErrors` \e -> do
          -- get updated group info, in case connection was started (connLinkPreparedConnection) - in UI it would lock ability to change
          -- user or incognito profile for group or business chat, in case server received request while client got network error
          gInfo' <- withFastStore $ \db -> getGroupInfo db cxt user groupId
          toView $ CEvtChatInfoUpdated user (AChatInfo SCTGroup $ GroupChat gInfo' Nothing)
          throwError e
        case r of
          CVRSentInvitation _conn customUserProfile -> do
            -- get updated group info (connLinkStartedConnection and incognito membership)
            gInfo' <- withFastStore $ \db -> do
              liftIO $ setPreparedGroupStartedConnection db groupId
              getGroupInfo db cxt user groupId
            forM_ msg_ $ \(sharedMsgId, mc) -> do
              ci <- createChatItem user (CDGroupSnd gInfo' Nothing) False (CISndMsgContent mc) (Just sharedMsgId) Nothing Nothing
              toView $ CEvtNewChatItems user [ci]
            pure $ CRStartedConnectionToGroup user gInfo' customUserProfile []
          CVRConnectedContact _ct -> throwChatError $ CEException "contact already exists when connecting to group"
  APIConnect userId incognito (Just acl) -> withUserId userId $ \user -> case acl of
    ACCL SCMInvitation ccLink -> do
      (conn, incognitoProfile) <- connectViaInvitation user incognito ccLink Nothing
      let pcc = mkPendingContactConnection conn $ Just ccLink
      pure $ CRSentConfirmation user pcc incognitoProfile
    ACCL SCMContact ccLink@(CCLink _ sLnk) -> do
      case sLnk of
        Just (CSLContact _ CCTChannel _ _) -> throwChatError $ CECommandError "channel links must be connected via APIConnectPreparedGroup"
        _ -> pure ()
      connectViaContact user Nothing incognito ccLink Nothing Nothing >>= \case
        CVRConnectedContact ct -> pure $ CRContactAlreadyExists user ct
        CVRSentInvitation conn incognitoProfile -> pure $ CRSentInvitation user (mkPendingContactConnection conn Nothing) incognitoProfile
  APIConnect _ _ Nothing -> throwChatError CEInvalidConnReq
  Connect incognito (Just ct) -> withUser $ \user -> do
    let con m cReq = pure (ACCL m (CCLink cReq Nothing), Nothing, Nothing, CPInvitationLink (ILPOk Nothing Nothing))
    (ccLink, planSimplexName, otherSimplexName, plan) <- connectPlan user ct PRMUnknown Nothing Nothing `catchAllErrors` \e -> case ct of
      ACTarget m (CTFullContact cReq) -> con m cReq
      ACTarget m (CTInv (CLFull cReq)) -> con m cReq
      _ -> throwError e
    connectWithPlan user incognito ccLink planSimplexName otherSimplexName plan
  Connect _ Nothing -> throwChatError CEInvalidConnReq
  APIVerifyContactDomain contactId -> withUser $ \user -> do
    ct@Contact {profile = LocalProfile {contactDomain}, preparedContact} <- withFastStore $ \db -> getContact db cxt user contactId
    let connLink_ = preparedContact >>= \PreparedContact {connLinkToConnect = ACCL m (CCLink _ sLnk_)} -> ACSL m <$> sLnk_
    domain <- maybe (throwCmdError "contact has no name to verify") pure contactDomain
    (verified, reason) <- verifyEntityDomain user nm NTContact domain connLink_
    (ct', moved) <- case verified of
      Just v -> withFastStore' $ \db -> do
        ct' <- setContactDomainVerified db user ct v
        (ct',) <$> if v then setOtherNameChatsMoved db user (DirectChat ct') else pure ([], [])
      Nothing -> pure (ct, ([], []))
    nameMovedToView user moved
    pure $ CRContactDomainVerified user ct' reason
  APIVerifyGroupDomain groupId -> withUser $ \user -> do
    g@GroupInfo {groupProfile = GroupProfile {publicGroup}} <- withFastStore $ \db -> getGroupInfo db cxt user groupId
    PublicGroupProfile {groupLink, publicGroupAccess} <- maybe (throwCmdError "not a public group") pure publicGroup
    claim <- maybe (throwCmdError "group has no name to verify") pure $ publicGroupAccess >>= groupDomainClaim
    -- checks the profile link, not the link we joined through (which may have rotated)
    (verified, reason) <-
      tryAllErrors (resolveNameRecord user nm (claimDomain claim)) >>= \case
        Right NameRecord {nrSimplexChannel}
          | nameResolvesTo groupLink nrSimplexChannel -> pure (True, Nothing)
          | otherwise -> pure (False, Just "the name does not resolve to the link in the group profile")
        Left (ChatErrorAgent {agentError = SMP _ (NAME SMP.NOT_FOUND)}) -> pure (False, Just "the name is not registered")
        Left e -> throwError e
    (g', moved) <- withFastStore' $ \db -> do
      g' <- setGroupDomainVerified db user g verified
      (g',) <$> if verified then setOtherNameChatsMoved db user (GroupChat g' Nothing) else pure ([], [])
    nameMovedToView user moved
    pure $ CRGroupDomainVerified user g' reason
  APIConnectContactViaAddress userId incognito contactId -> withUserId userId $ \user -> do
    ct@Contact {profile = LocalProfile {contactLink}, groupDirectInv} <- withFastStore $ \db -> getContact db cxt user contactId
    when (isJust groupDirectInv) $ throwCmdError "contact is a member contact request"
    ccLink <- case contactLink of
      Just (CLFull cReq) -> pure $ CCLink cReq Nothing
      Just (CLShort sLnk@(CSLContact _ CCTContact _ _)) -> do
        (_, _, cReq, _) <- getShortLinkConnReq nm user sLnk
        pure $ CCLink cReq $ Just sLnk
      Just (CLShort _) -> throwChatError CEInvalidConnReq
      Nothing -> throwCmdError "no address in contact profile"
    connectContactViaAddress user incognito ct ccLink `catchAllErrors` \e -> do
      -- get updated contact, in case connection was started - in UI it would lock ability to change incognito choice
      -- on next connection attempt, in case server received request while client got network error
      ct' <- withFastStore $ \db -> getContact db cxt user contactId
      toView $ CEvtChatInfoUpdated user (AChatInfo SCTDirect $ DirectChat ct')
      throwError e
  ConnectSimplex incognito -> withUser $ \user -> do
    plan <- contactRequestPlan user adminContactReq Nothing Nothing `catchAllErrors` const (pure $ CPContactAddress (CAPOk Nothing Nothing) Nothing)
    connectWithPlan user incognito (ACCL SCMContact (CCLink adminContactReq Nothing)) Nothing Nothing plan
  DeleteContact cName cdm -> withContactName cName $ \ctId -> APIDeleteChat (ChatRef CTDirect ctId Nothing) cdm Nothing
  ClearContact cName -> withContactName cName $ \chatId -> APIClearChat $ ChatRef CTDirect chatId Nothing
  APIListContacts userId -> withUserId userId $ \user ->
    CRContactsList user <$> withFastStore' (\db -> getUserContacts db cxt user)
  ListContacts -> withUser $ \User {userId} ->
    processChatCommand cxt nm $ APIListContacts userId
  APICreateMyAddress userId server_ pqRatchet_ -> withUserId userId $ \user@User {userChatRelay} -> do
    withFastStore' (\db -> runExceptT $ getUserAddress db user) >>= \case
      Left SEUserContactLinkNotFound -> pure ()
      Left e -> throwError $ ChatErrorStore e
      Right _ -> throwError $ ChatErrorStore SEDuplicateContactLink
    subMode <- chatReadVar subscriptionMode
    rootKey@(rootPubKey, rootPrivKey) <- atomically . C.generateKeyPair =<< asks random
    let entityId = C.sha256Hash $ C.pubKeyBytes rootPubKey
    -- TODO [address DR] remove this option and switch to IKUsePQ True
    let (pqInitKeys, useDR) = case pqRatchet_ of
          Just True -> (IKUsePQ, True)
          Just False -> (IKPQOn, True)
          Nothing -> (IKPQOn, False)
    (ccLink, preparedParams) <- withAgent $ \a -> prepareConnectionLink a (aUserId user) rootKey entityId True Nothing pqInitKeys useDR server_
    ccLink' <- shortenCreatedLink ccLink
    -- TODO [relays] relay: add identity, key to link data?
    userData <-
      if isTrue userChatRelay
        then pure $ relayShortLinkData (userProfileDirect user Nothing Nothing True)
        else (`contactShortLinkData` Nothing) <$> presentUserBadge user Nothing (linkPresHeader <$> connShortLink' ccLink) (userProfileDirect user Nothing Nothing True)
    let userLinkData = UserContactLinkData UserContactData {direct = True, owners = [], relays = [], userData, ratchetKeys = Nothing}
    connId <- withAgent $ \a -> createConnectionForLink a nm (aUserId user) True ccLink preparedParams userLinkData subMode
    let ccLink'' = if isTrue userChatRelay then setShortLinkType CCTRelay ccLink' else ccLink'
    withFastStore $ \db -> createUserContactLink db user connId ccLink'' subMode rootPrivKey
    pure $ CRUserContactLinkCreated user ccLink''
  CreateMyAddress ratchetKeys_ -> withUser $ \User {userId} ->
    processChatCommand cxt nm $ APICreateMyAddress userId Nothing ratchetKeys_
  APIDeleteMyAddress userId -> withUserProfileLock "deleteMyAddress" $ withUserId userId $ \user@User {profile = p} -> do
    conn <- withFastStore $ \db -> getUserAddressConnection db cxt user
    withChatLock "deleteMyAddress" $ do
      deleteAgentConnectionAsync $ aConnId conn
      withFastStore' (`deleteUserAddress` user)
    let p' = (fromLocalProfile p :: Profile) {contactLink = Nothing, contactDomain = Nothing}
    r <- updateProfile_ user p' False $ withFastStore' $ \db -> setUserProfileContactLink db user Nothing
    let user' = case r of
          CRUserProfileUpdated u' _ _ _ -> u'
          _ -> user
    pure $ CRUserContactLinkDeleted user'
  DeleteMyAddress -> withUser $ \User {userId} ->
    processChatCommand cxt nm $ APIDeleteMyAddress userId
  APIShowMyAddress userId -> withUserId' userId $ \user ->
    CRUserContactLink user <$> withFastStore (`getUserAddress` user)
  ShowMyAddress -> withUser' $ \User {userId} ->
    processChatCommand cxt nm $ APIShowMyAddress userId
  APIAddMyAddressShortLink userId pqRatchet_ -> withUserId' userId $ \user -> do
    -- TODO [address DR] remove the option, and use IKUsePQ
    let pqInitKeys = (\case True -> IKUsePQ; False -> IKPQOn) <$> pqRatchet_
    CRUserContactLink user <$> (withFastStore (`getUserAddress` user) >>= setMyAddressData False pqInitKeys user)
  APIRotateAddressRatchetKeys userId -> withUserId' userId $ \user ->
    CRUserContactLink user <$> (withFastStore (`getUserAddress` user) >>= setMyAddressData True (Just IKUsePQ) user)
  APISetProfileAddress userId False -> withUserProfileLock "setProfileAddress" $ withUserId userId $ \user@User {profile = p} -> do
    let p' = (fromLocalProfile p :: Profile) {contactLink = Nothing, contactDomain = Nothing}
    updateProfile_ user p' True $ withFastStore' $ \db -> setUserProfileContactLink db user Nothing
  APISetProfileAddress userId True -> withUserProfileLock "setProfileAddress" $ withUserId userId $ \user@User {profile = p} -> do
    ucl <- withFastStore (`getUserAddress` user)
    -- TODO [short links] replace with short links
    let p' = (fromLocalProfile p :: Profile) {contactLink = Just $ profileContactLink ucl}
    updateProfile_ user p' True $ withFastStore' $ \db -> setUserProfileContactLink db user $ Just ucl
  SetProfileAddress onOff -> withUser $ \User {userId} ->
    processChatCommand cxt nm $ APISetProfileAddress userId onOff
  APISetAddressSettings userId pqRatchet_ settings@AddressSettings {businessAddress, autoAccept} -> withUserId userId $ \user -> do
    ucl@UserContactLink {userContactLinkId, shortLinkDataSet, addressSettings} <- withFastStore (`getUserAddress` user)
    forM_ autoAccept $ \AutoAccept {acceptIncognito} -> do
      when (shortLinkDataSet && acceptIncognito) $ throwCmdError "incognito not allowed for address with short link data"
      when (businessAddress && acceptIncognito) $ throwCmdError "requests to business address cannot be accepted incognito"
    if addressSettings == settings
      then pure $ CRUserContactLinkUpdated user ucl
      else do
        let ucl' = ucl {addressSettings = settings}
            pqInitKeys = (\case True -> IKUsePQ; False -> IKPQOn) <$> pqRatchet_
        ucl'' <- if shortLinkDataSet then setMyAddressData False pqInitKeys user ucl' else pure ucl'
        withFastStore' $ \db -> updateUserAddressSettings db userContactLinkId settings
        pure $ CRUserContactLinkUpdated user ucl''
  SetAddressSettings pqRatchet_ settings chatLayout_ -> withUser $ \user@User {userId} -> do
    UserContactLink {addressSettings = AddressSettings {chatLayout}} <- withFastStore (`getUserAddress` user)
    processChatCommand cxt nm $ APISetAddressSettings userId pqRatchet_ (settings :: AddressSettings) {chatLayout = fromMaybe chatLayout chatLayout_}
  AcceptContact incognito cName -> withUser $ \User {userId} -> do
    connReqId <- withFastStore $ \db -> getContactRequestIdByName db userId cName
    processChatCommand cxt nm $ APIAcceptContact incognito connReqId
  RejectContact cName notify -> withUser $ \User {userId} -> do
    connReqId <- withFastStore $ \db -> getContactRequestIdByName db userId cName
    processChatCommand cxt nm $ APIRejectContact connReqId notify
  ForwardMessage toChatName fromContactName forwardedMsg -> withUser $ \user -> do
    contactId <- withFastStore $ \db -> getContactIdByName db user fromContactName
    forwardedItemId <- withFastStore $ \db -> getDirectChatItemIdByText' db user contactId forwardedMsg
    toChatRef <- getChatRef user toChatName
    asGroup <- getSendAsGroup user toChatRef
    processChatCommand cxt nm $ APIForwardChatItems toChatRef asGroup (ChatRef CTDirect contactId Nothing) (forwardedItemId :| []) Nothing
  ForwardGroupMessage toChatName fromGroupName fromMemberName_ forwardedMsg -> withUser $ \user -> do
    groupId <- withFastStore $ \db -> getGroupIdByName db user fromGroupName
    forwardedItemId <- withFastStore $ \db -> getGroupChatItemIdByText db user groupId fromMemberName_ forwardedMsg
    toChatRef <- getChatRef user toChatName
    asGroup <- getSendAsGroup user toChatRef
    processChatCommand cxt nm $ APIForwardChatItems toChatRef asGroup (ChatRef CTGroup groupId Nothing) (forwardedItemId :| []) Nothing
  ForwardLocalMessage toChatName forwardedMsg -> withUser $ \user -> do
    folderId <- withFastStore (`getUserNoteFolderId` user)
    forwardedItemId <- withFastStore $ \db -> getLocalChatItemIdByText' db user folderId forwardedMsg
    toChatRef <- getChatRef user toChatName
    asGroup <- getSendAsGroup user toChatRef
    processChatCommand cxt nm $ APIForwardChatItems toChatRef asGroup (ChatRef CTLocal folderId Nothing) (forwardedItemId :| []) Nothing
  SharePublicGroup shareGroupName toChatName -> withUser $ \user -> do
    groupId <- withFastStore $ \db -> getGroupIdByName db user shareGroupName
    toChatRef <- getChatRef user toChatName
    sendRef <- case toChatRef of
      ChatRef CTDirect ctId _ -> pure $ SRDirect ctId
      ChatRef CTGroup gId scope_ -> do
        gInfo <- withFastStore $ \db -> getGroupInfo db cxt user gId
        pure $ SRGroup gId scope_ (useRelays' gInfo)
      _ -> throwCmdError "unsupported share target"
    processChatCommand cxt nm (APIShareChatMsgContent (ChatRef CTGroup groupId Nothing) sendRef) >>= \case
      CRChatMsgContent _ mc ->
        processChatCommand cxt nm $ APISendMessages sendRef False Nothing False [composedMessage Nothing mc]
      r -> pure r
  ShareMyAddress toChatName -> withUser $ \user -> do
    toChatRef <- getChatRef user toChatName
    sendRef <- case toChatRef of
      ChatRef CTDirect ctId _ -> pure $ SRDirect ctId
      ChatRef CTGroup gId scope_ -> do
        gInfo <- withFastStore $ \db -> getGroupInfo db cxt user gId
        pure $ SRGroup gId scope_ (useRelays' gInfo)
      _ -> throwCmdError "unsupported share target"
    processChatCommand cxt nm (APIShareMyAddress sendRef) >>= \case
      CRChatMsgContent _ mc ->
        processChatCommand cxt nm $ APISendMessages sendRef False Nothing False [composedMessage Nothing mc]
      r -> pure r
  SendMessage sendName msg -> withUser $ \user -> do
    let mc = MCText msg
    case sendName of
      SNDirect name ->
        withFastStore' (\db -> runExceptT $ getContactIdByName db user name) >>= \case
          Right ctId -> do
            let sendRef = SRDirect ctId
            processChatCommand cxt nm $ APISendMessages sendRef False Nothing False [composedMessage Nothing mc]
          Left _ ->
            withFastStore' (\db -> runExceptT $ getActiveMembersByName db cxt user name) >>= \case
              Right [(gInfo, member)] -> do
                let GroupInfo {localDisplayName = gName} = gInfo
                    GroupMember {localDisplayName = mName} = member
                processChatCommand cxt nm $ SendMemberContactMessage gName mName msg
              Right (suspectedMember : _) ->
                throwChatError $ CEContactNotFound name (Just suspectedMember)
              _ ->
                throwChatError $ CEContactNotFound name Nothing
      SNGroup name scope_ -> do
        (gInfo, cScope_, mentions) <- withFastStore $ \db -> do
          gInfo <- getGroupInfoByName db cxt user name
          let gId = groupId' gInfo
          cScope_ <-
            forM scope_ $ \(GSNMemberSupport mName_) ->
              GCSMemberSupport <$> mapM (getGroupMemberIdByName db user gId) mName_
          (gInfo, cScope_,) <$> liftIO (getMessageMentions db user gId msg)
        let sendRef = SRGroup (groupId' gInfo) cScope_ (sendAsGroup' gInfo cScope_)
        processChatCommand cxt nm $ APISendMessages sendRef False Nothing False [ComposedMessage Nothing Nothing mc mentions]
      SNLocal -> do
        folderId <- withFastStore (`getUserNoteFolderId` user)
        processChatCommand cxt nm $ APICreateChatItems folderId [composedMessage Nothing mc]
  SendMemberContactMessage gName mName msg -> withUser $ \user -> do
    (gId, mId) <- getGroupAndMemberId user gName mName
    m <- withFastStore $ \db -> getGroupMember db cxt user gId mId
    let mc = MCText msg
    case memberContactId m of
      Nothing -> do
        g <- withFastStore $ \db -> getGroupInfo db cxt user gId
        unless (groupFeatureUserAllowed SGFDirectMessages g) $ throwCmdError "direct messages not allowed"
        toView $ CEvtNoMemberContactCreating user g m
        processChatCommand cxt nm (APICreateMemberContact gId mId) >>= \case
          CRNewMemberContact _ ct@Contact {contactId} _ _ -> do
            toViewTE $ TENewMemberContact user ct g m
            processChatCommand cxt nm $ APISendMemberContactInvitation contactId (Just mc)
          cr -> pure cr
      Just ctId -> do
        let sendRef = SRDirect ctId
        processChatCommand cxt nm $ APISendMessages sendRef False Nothing False [composedMessage Nothing mc]
  AcceptMemberContact cName -> withUser $ \user -> do
    contactId <- withFastStore $ \db -> getContactIdByName db user cName
    processChatCommand cxt nm $ APIAcceptMemberContact contactId
  SendLiveMessage chatName msg -> withUser $ \user -> do
    (chatRef, mentions) <- getChatRefAndMentions user chatName msg
    withSendRef user chatRef $ \sendRef -> do
      let mc = MCText msg
      processChatCommand cxt nm $ APISendMessages sendRef True Nothing False [ComposedMessage Nothing Nothing mc mentions]
  SendMessageBroadcast mc -> withUser $ \user -> do
    contacts <- withFastStore' $ \db -> getUserContacts db cxt user
    withChatLock "sendMessageBroadcast" $ do
      let ctConns_ = L.nonEmpty $ foldr addContactConn [] contacts
      case ctConns_ of
        Nothing -> do
          timestamp <- liftIO getCurrentTime
          pure CRBroadcastSent {user, msgContent = mc, successes = 0, failures = 0, timestamp}
        Just (ctConns :: NonEmpty (Contact, Connection)) -> do
          let idsEvts = L.map ctSndEvent ctConns
          -- TODO Broadcast rework
          -- In createNewSndMessage and encodeChatMessage we could use Nothing for sharedMsgId,
          -- then we could reuse message body across broadcast.
          -- Encoding different sharedMsgId and reusing body is meaningless as referencing will not work anyway.
          -- As an improvement, single message record with its sharedMsgId could be created for new "broadcast" entity.
          -- Then all recipients could refer to broadcast message using same sharedMsgId.
          sndMsgs <- lift $ createSndMessages idsEvts
          let msgReqs_ :: NonEmpty (Either ChatError ChatMsgReq) = L.zipWith (fmap . ctMsgReq) ctConns sndMsgs
          (errs, ctSndMsgs :: [(Contact, SndMessage)]) <-
            partitionEithers . L.toList . zipWith3' combineResults ctConns sndMsgs <$> deliverMessagesB msgReqs_
          timestamp <- liftIO getCurrentTime
          let hasLink = msgContentHasLink mc $ parseMaybeMarkdownList $ msgContentText mc
          lift . void $ withStoreBatch' $ \db -> map (createCI db user hasLink timestamp) ctSndMsgs
          pure CRBroadcastSent {user, msgContent = mc, successes = length ctSndMsgs, failures = length errs, timestamp}
    where
      addContactConn :: Contact -> [(Contact, Connection)] -> [(Contact, Connection)]
      addContactConn ct ctConns = case contactSendConn_ ct of
        Right conn | directOrUsed ct -> (ct, conn) : ctConns
        _ -> ctConns
      ctSndEvent :: (Contact, Connection) -> (ConnOrGroupId, Maybe MsgSigning, ChatMsgEvent 'Json)
      ctSndEvent (_, Connection {connId}) = (ConnectionId connId, Nothing, XMsgNew $ mcSimple mc)
      ctMsgReq :: (Contact, Connection) -> SndMessage -> ChatMsgReq
      ctMsgReq (_, conn) SndMessage {msgId, msgBody} = (conn, MsgFlags {notification = hasNotification XMsgNew_}, (vrValue msgBody, [msgId]))
      combineResults :: (Contact, Connection) -> Either ChatError SndMessage -> Either ChatError ([Int64], PQEncryption) -> Either ChatError (Contact, SndMessage)
      combineResults (ct, _) (Right msg') (Right _) = Right (ct, msg')
      combineResults _ (Left e) _ = Left e
      combineResults _ _ (Left e) = Left e
      createCI :: DB.Connection -> User -> Bool -> UTCTime -> (Contact, SndMessage) -> IO ()
      createCI db user hasLink createdAt (ct, sndMsg) =
        void $ createNewSndChatItem db user (CDDirectSnd ct) False sndMsg (CISndMsgContent mc) Nothing Nothing Nothing False hasLink (roundDownToSecond createdAt) createdAt
  SendMessageQuote cName (AMsgDirection msgDir) quotedMsg msg -> withUser $ \user@User {userId} -> do
    contactId <- withFastStore $ \db -> getContactIdByName db user cName
    quotedItemId <- withFastStore $ \db -> getDirectChatItemIdByText db userId contactId msgDir quotedMsg
    let mc = MCText msg
    processChatCommand cxt nm $ APISendMessages (SRDirect contactId) False Nothing False [ComposedMessage Nothing (Just quotedItemId) mc M.empty]
  DeleteMessage chatName deletedMsg -> withUser $ \user -> do
    chatRef <- getChatRef user chatName
    deletedItemId <- getSentChatItemIdByText user chatRef deletedMsg
    processChatCommand cxt nm $ APIDeleteChatItem chatRef (deletedItemId :| []) CIDMBroadcast
  DeleteMemberMessage gName mName deletedMsg -> withUser $ \user -> do
    gId <- withFastStore $ \db -> getGroupIdByName db user gName
    deletedItemId <- withFastStore $ \db -> getGroupChatItemIdByText db user gId (Just mName) deletedMsg
    processChatCommand cxt nm $ APIDeleteMemberChatItem gId (deletedItemId :| [])
  EditMessage chatName editedMsg msg -> withUser $ \user -> do
    (chatRef, mentions) <- getChatRefAndMentions user chatName msg
    editedItemId <- getSentChatItemIdByText user chatRef editedMsg
    let mc = MCText msg
    processChatCommand cxt nm $ APIUpdateChatItem chatRef editedItemId False $ UpdatedMessage mc mentions
  UpdateLiveMessage chatName chatItemId live msg -> withUser $ \user -> do
    (chatRef, mentions) <- getChatRefAndMentions user chatName msg
    let mc = MCText msg
    processChatCommand cxt nm $ APIUpdateChatItem chatRef chatItemId live $ UpdatedMessage mc mentions
  ReactToMessage add reaction chatName msg -> withUser $ \user -> do
    chatRef <- getChatRef user chatName
    chatItemId <- getChatItemIdByText user chatRef msg
    processChatCommand cxt nm $ APIChatItemReaction chatRef chatItemId add reaction
  APINewGroup userId incognito gProfile -> withUserId userId $ \user -> do
    g <- asks random
    memberId <- liftIO $ MemberId <$> encodedRandomBytes g 12
    (_, memberPrivKey) <- atomically $ C.generateKeyPair g
    gInfo <- newGroup user incognito gProfile memberId GKGroup {memberPrivKey} Nothing
    createNewGroupItems user gInfo
    pure $ CRGroupCreated user gInfo
  NewGroup incognito gProfile -> withUser $ \User {userId} ->
    processChatCommand cxt nm $ APINewGroup userId incognito gProfile
  APINewPublicGroup userId incognito relayIds groupProfile -> withUserId userId $ \user -> do
    (gProfile', memberId, groupKeys, setupLink) <- prepareGroupLink user
    gInfo <- newGroup user incognito gProfile' memberId groupKeys (Just 1)
    (gLink, results) <- setupLink gInfo `catchAllErrors` \e -> do
      deleteInProgressGroup user gInfo
      throwError e
    case partitionEithers (map snd results) of
      ([], groupRelays) -> do
        createNewGroupItems user gInfo
        pure $ CRPublicGroupCreated user gInfo gLink groupRelays
      (errors@(e : _), _) -> do
        deleteInProgressGroup user gInfo
        -- If all errors are temporary (network, timeout, host), throw to allow retry
        if all isTempErr errors
          then throwError e
          else do
            let relayResults = map toRelayResult results
                toRelayResult (r, Left e') = AddRelayResult r (Just e')
                toRelayResult (r, Right _) = AddRelayResult r Nothing
            pure $ CRPublicGroupCreationFailed user relayResults
    where
      isTempErr :: ChatError -> Bool
      isTempErr = \case
        ChatErrorAgent {agentError = e} -> temporaryOrHostError e
        _ -> False
      prepareGroupLink :: User -> CM (GroupProfile, MemberId, GroupKeys, GroupInfo -> CM (GroupLink, [(UserChatRelay, Either ChatError GroupRelay)]))
      prepareGroupLink user = do
        gVar <- asks random
        groupLinkId <- GroupLinkId <$> drgRandomBytes 16
        subMode <- chatReadVar subscriptionMode
        -- generate root key pair; entity ID = sha256(rootPubKey) — see docs/rfcs/2026-03-28-group-identity-binding.md
        rootKey@(rootPubKey, rootPrivKey) <- atomically $ C.generateKeyPair gVar
        let entityId = C.sha256Hash $ C.pubKeyBytes rootPubKey
            crClientData = encodeJSON $ CRDataGroup groupLinkId
        -- prepare link with entityId as linkEntityId (no server request)
        (ccLink, preparedParams) <- withAgent $ \a -> prepareConnectionLink a (aUserId user) rootKey entityId True (Just crClientData) IKPQOff False Nothing
        ccLink' <- setShortLinkType CCTChannel <$> shortenCreatedLink ccLink
        sLnk <- case connShortLink' ccLink' of
          Just sl -> pure sl
          Nothing -> throwChatError $ CEException "failed to create relayed group link: no short link"
        -- generate owner key, OwnerAuth signed by root key
        memberId <- MemberId <$> liftIO (encodedRandomBytes gVar 12)
        (memberPrivKey, ownerAuth) <- liftIO $ SL.newOwnerAuth gVar (unMemberId memberId) rootPrivKey
        -- TODO [channel web] pass publicGroupAccess from owner's profile
        let groupProfile' = (groupProfile :: GroupProfile) {publicGroup = Just PublicGroupProfile {groupType = GTChannel, groupLink = sLnk, publicGroupId = B64UrlByteString entityId, publicGroupAccess = Nothing}}
            userData = encodeShortLinkData $ GroupShortLinkData {groupProfile = groupProfile', publicGroupData = Just (PublicGroupData 1)}
            userLinkData = UserContactLinkData UserContactData {direct = False, owners = [ownerAuth], relays = [], userData, ratchetKeys = Nothing}
        -- create connection with prepared link (single network call)
        connId <- withAgent $ \a -> createConnectionForLink a nm (aUserId user) True ccLink preparedParams userLinkData subMode
        let groupKeys = GKPublicGroup {groupRootKey = GRKPrivate rootPrivKey, memberPrivKey}
            setupLink gInfo = do
              -- TODO [relays] starting role should be communicated in protocol from owner to relays
              subRole <- asks $ channelSubscriberRole . config
              gLink <- withFastStore $ \db -> createGroupLink db gVar user gInfo connId ccLink' groupLinkId subRole subMode
              relays <- withFastStore $ \db -> mapM (getChatRelayById db user) (L.toList relayIds)
              results <- addRelays user (GIK gInfo groupKeys) sLnk relays
              pure (gLink, results)
        pure (groupProfile', memberId, groupKeys, setupLink)
  NewPublicGroup incognito relayIds gProfile -> withUser $ \User {userId} ->
    processChatCommand cxt nm $ APINewPublicGroup userId incognito relayIds gProfile
  APIGetGroupRelays groupId -> withUser $ \user -> do
    (gInfo, relays) <- withFastStore $ \db -> do
      gInfo <- getGroupInfo db cxt user groupId
      relays <- liftIO $ getGroupRelays db gInfo
      pure (gInfo, relays)
    pure $ CRGroupRelays user gInfo relays
  APIAddGroupRelays groupId relayIds -> withUser $ \user -> withGroupLock "addGroupRelays" groupId $ do
    (g@(GIK gInfo _), existingRelays) <- withFastStore $ \db -> do
      g@(GIK gi _) <- getGroupInfoKeys db cxt user groupId
      rs <- liftIO $ getGroupRelays db gi
      pure (g, rs)
    assertUserGroupRole gInfo GROwner
    unless (useRelays' gInfo) $ throwCmdError "group does not use relays"
    let existingRelayIds = map (\GroupRelay {userChatRelay = UserChatRelay {chatRelayId = DBEntityId rId}} -> rId) existingRelays
    when (any (`elem` existingRelayIds) relayIds) $ throwCmdError "some relays are already in the group"
    gLink@GroupLink {connLinkContact = ccLink} <- withFastStore $ \db -> getGroupLink db user gInfo
    sLnk <- case connShortLink' ccLink of
      Just sl -> pure sl
      Nothing -> throwChatError $ CEException "group link has no short link"
    relays <- withFastStore $ \db -> mapM (getChatRelayById db user) (L.toList relayIds)
    results <- addRelays user g sLnk relays
    case partitionEithers (map snd results) of
      ([], _) -> do
        relays' <- withFastStore $ \db -> liftIO $ getGroupRelays db gInfo
        pure $ CRGroupRelaysAdded user gInfo gLink relays'
      (errors@(e : _), _) -> do
        if all isTempErr errors
          then throwError e
          else do
            let toRelayResult (r, Left e') = AddRelayResult r (Just e')
                toRelayResult (r, Right _) = AddRelayResult r Nothing
            pure $ CRGroupRelaysAddFailed user (map toRelayResult results)
    where
      isTempErr :: ChatError -> Bool
      isTempErr = \case
        ChatErrorAgent {agentError = e} -> temporaryOrHostError e
        _ -> False
  APIAddMember groupId contactId memRole -> withUser $ \user -> withGroupLock "addMember" groupId $ do
    -- TODO for large groups: no need to load all members to determine if contact is a member
    ((group, gks), contact) <- withFastStore $ \db -> (,) <$> getGroupKeys_ db cxt user groupId <*> getContact db cxt user contactId
    let Group gInfo members = group
        Contact {localDisplayName = cName} = contact
    when (useRelays' gInfo) $ throwCmdError "can't invite contact to channel"
    assertDirectAllowed user MDSnd contact XGrpInv_
    assertUserGroupRole gInfo $ max GRAdmin memRole
    -- [incognito] forbid to invite contact to whom user is connected incognito
    when (contactConnIncognito contact) $ throwChatError CEContactIncognitoCantInvite
    -- [incognito] forbid to invite contacts if user joined the group using an incognito profile
    when (incognitoMembership gInfo) $ throwChatError CEGroupIncognitoCantInvite
    let sendInvitation = sendGrpInvitation user contact (GIK gInfo gks)
    case contactMember contact members of
      Nothing -> do
        gVar <- asks random
        subMode <- chatReadVar subscriptionMode
        (agentConnId, CCLink cReq _) <- withAgent $ \a -> createConnection a nm (aUserId user) True False SCMInvitation Nothing Nothing IKPQOff True subMode
        member <- withFastStore $ \db -> createNewContactMember db gVar user gInfo contact memRole agentConnId cReq subMode
        sendInvitation member cReq
        pure $ CRSentGroupInvitation user gInfo contact member
      Just member@GroupMember {groupMemberId, memberStatus, memberRole = mRole}
        | memberStatus == GSMemInvited -> do
            unless (mRole == memRole) $ withFastStore' $ \db -> updateGroupMemberRole db user member memRole
            withFastStore' (\db -> getMemberInvitation db user groupMemberId) >>= \case
              Just cReq -> do
                sendInvitation member {memberRole = memRole} cReq
                pure $ CRSentGroupInvitation user gInfo contact member {memberRole = memRole}
              Nothing -> throwChatError $ CEGroupCantResendInvitation gInfo cName
        | otherwise -> throwChatError $ CEGroupDuplicateMember cName
  APIAddMemberViaGroup groupId viaGroupId gmId memRole -> withUser $ \user -> withGroupLock "addMember" groupId $ do
    (g@(GIK gInfo _), viaGInfo, m) <- withFastStore $ \db ->
      (,,) <$> getGroupInfoKeys db cxt user groupId <*> getGroupInfo db cxt user viaGroupId <*> getGroupMember db cxt user viaGroupId gmId
    let GroupMember {localDisplayName = mName} = m
    when (viaGroupId == groupId) $ throwChatError $ CEGroupDuplicateMember mName
    when (useRelays' gInfo) $ throwCmdError "can't invite member to channel"
    when (useRelays' viaGInfo) $ throwCmdError "can't invite member from channel"
    assertUserGroupRole gInfo $ max GRAdmin memRole
    assertUserGroupRole viaGInfo GRAuthor
    unless (groupFeatureUserAllowed SGFDirectMessages viaGInfo) $ throwCmdError "direct messages not allowed"
    when (incognitoMembership viaGInfo) $ throwChatError CEContactIncognitoCantInvite
    when (incognitoMembership gInfo) $ throwChatError CEGroupIncognitoCantInvite
    mConn <- case memberConn m of
      Just conn | memberCurrent m -> pure conn
      _ -> throwChatError CEGroupMemberNotActive
    unless (m `supportsVersion` groupInvVersion) $ throwChatError CEPeerChatVRangeIncompatible
    let sendInvitation = sendGrpInvitationViaGroup user viaGInfo m mConn g
    withFastStore' (\db -> getMemberInvitedVia db cxt user gInfo m) >>= \case
      Nothing -> do
        gVar <- asks random
        subMode <- chatReadVar subscriptionMode
        (agentConnId, CCLink cReq _) <- withAgent $ \a -> createConnection a nm (aUserId user) True False SCMInvitation Nothing Nothing IKPQOff True subMode
        member <- withFastStore $ \db -> createNewMemberViaGroup db gVar cxt user gInfo m mConn memRole agentConnId cReq subMode
        sendInvitation member cReq
        pure $ CRSentGroupInvitationViaGroup user gInfo member viaGInfo m
      Just member@GroupMember {groupMemberId, memberStatus, memberRole = mRole}
        | memberStatus == GSMemInvited -> do
            unless (mRole == memRole) $ withFastStore' $ \db -> updateGroupMemberRole db user member memRole
            withFastStore' (\db -> getMemberInvitation db user groupMemberId) >>= \case
              Just cReq -> do
                sendInvitation member {memberRole = memRole} cReq
                pure $ CRSentGroupInvitationViaGroup user gInfo member {memberRole = memRole} viaGInfo m
              Nothing -> throwChatError $ CEGroupCantResendInvitation gInfo mName
        | otherwise -> throwChatError $ CEGroupDuplicateMember mName
  APIJoinGroup groupId enableNtfs -> withUser $ \user@User {userId} -> do
    withGroupLock "joinGroup" groupId $ do
      (invitation, ct_) <- withFastStore $ \db -> do
        inv@ReceivedGroupInvitation {fromMember} <- getGroupInvitation db cxt user groupId
        (inv,) <$> forM (memberContactId fromMember) (\_ -> getContactViaMember db cxt user fromMember)
      let ReceivedGroupInvitation {fromMember, connRequest, groupInfo = g@GroupInfo {membership, chatSettings}, groupKeys = gks} = invitation
          peerChatVRange_ = case ct_ of
            Nothing -> Right $ memberChatVRange' fromMember
            Just ct@Contact {activeConn} -> maybe (Left ct) (\Connection {peerChatVRange} -> Right peerChatVRange) activeConn
      case peerChatVRange_ of
        Right peerChatVRange -> do
          subMode <- chatReadVar subscriptionMode
          dm <- encodeXGrpAcpt user (GIK g gks) peerChatVRange
          agentConnId <- case memberConn fromMember of
            Nothing -> do
              (agentConnId, _) <- withAgent $ \a -> prepareConnectionToJoin a (aUserId user) True connRequest PQSupportOff
              let chatV = vr cxt `peerConnChatVersion` peerChatVRange
              void $ withFastStore' $ \db -> createMemberConnection db userId fromMember agentConnId chatV peerChatVRange subMode
              pure agentConnId
            Just conn -> pure $ aConnId conn
          withFastStore' $ \db -> do
            updateGroupMemberStatus db userId fromMember GSMemAccepted
            updateGroupMemberStatus db userId membership GSMemAccepted
            -- MFAll is default for new groups
            unless (enableNtfs == MFAll) $ updateGroupSettings db user groupId chatSettings {enableNtfs}
          void (withAgent $ \a -> joinConnection a nm (aUserId user) agentConnId (enableNtfs /= MFNone) connRequest dm PQSupportOff subMode)
            `catchAllErrors` \e -> do
              withFastStore' $ \db -> do
                updateGroupMemberStatus db userId fromMember GSMemInvited
                updateGroupMemberStatus db userId membership GSMemInvited
              throwError e
          updateCIGroupInvitationStatus user g CIGISAccepted `catchAllErrors` \case
            ChatErrorStore SEChatItemNotFoundByGroupId {} -> pure ()
            e -> eToView e
          pure $ CRUserAcceptedGroupSent user g {membership = membership {memberStatus = GSMemAccepted}} Nothing
        Left ct -> throwChatError $ CEContactNotActive ct
  APIAcceptMember groupId gmId role -> withUser $ \user@User {userId} -> do
    (g@(GIK gInfo _), m) <- withFastStore $ \db -> (,) <$> getGroupInfoKeys db cxt user groupId <*> getGroupMemberById db cxt user gmId
    -- same rule as role change (moderators grant up to member); pending member's role is a stand-in, so treat it as member
    assertUserGroupRole gInfo $ roleRequiredToChange GRMember role
    when (blockedByAdmin m) $ throwCmdError "can't accept blocked member, unblock first"
    case memberStatus m of
      GSMemPendingApproval | memberCategory m == GCInviteeMember -> do -- only host can approve
        let GroupInfo {groupProfile = GroupProfile {memberAdmission}} = gInfo
        case memberConn m of
          Just mConn ->
            case memberAdmission >>= review of
              Just MCAll -> do
                introduceToModerators cxt user g m
                withFastStore' $ \db -> updateGroupMemberStatus db userId m GSMemPendingReview
                let m' = m {memberStatus = GSMemPendingReview}
                pure $ CRMemberAccepted user gInfo m'
              Nothing -> do
                let msg = XGrpLinkAcpt GAAccepted role (memberId' m)
                void $ sendDirectMemberMessage mConn msg groupId
                introduceToRemaining cxt user g m {memberRole = role}
                when (groupFeatureAllowed SGFHistory gInfo) $ sendHistory user gInfo m
                (m', gInfo') <- withFastStore' $ \db -> do
                  m' <- updateGroupMemberAccepted db user m GSMemConnected role
                  gInfo' <- updateGroupMembersRequireAttention db user gInfo m m'
                  pure (m', gInfo')
                -- create item in both scopes
                createInternalChatItem user (CDGroupRcv gInfo' Nothing m') (CIRcvGroupEvent RGEMemberConnected) Nothing
                let scopeInfo = Just GCSIMemberSupport {groupMember_ = Just m'}
                    gEvent = SGEMemberAccepted gmId (fromLocalProfile $ memberProfile m')
                createInternalChatItem user (CDGroupSnd gInfo' scopeInfo) (CISndGroupEvent gEvent) Nothing
                pure $ CRMemberAccepted user gInfo' m'
          Nothing -> throwChatError CEGroupMemberNotActive
      GSMemPendingReview -> do
        let scope = Just $ GCSMemberSupport $ Just (groupMemberId' m)
        modMs <- withFastStore' $ \db -> getGroupModerators db cxt user gInfo
        let rcpModMs' = filter memberCurrent modMs
            msg = XGrpLinkAcpt GAAccepted role (memberId' m)
        void $ sendGroupMessage user g scope ([m] <> rcpModMs') False msg
        when (maxVersion (memberChatVRange m) < groupKnockingVersion) $
          forM_ (memberConn m) $ \mConn -> do
            let msg2 = XMsgNew $ mcSimple (MCText acceptedToGroupMessage)
            void $ sendDirectMemberMessage mConn msg2 groupId
        when (memberCategory m == GCInviteeMember) $ do
          introduceToRemaining cxt user g m {memberRole = role}
          when (groupFeatureAllowed SGFHistory gInfo) $ sendHistory user gInfo m
        (m', gInfo') <- withFastStore' $ \db -> do
          m' <- updateGroupMemberAccepted db user m newMemberStatus role
          gInfo' <- updateGroupMembersRequireAttention db user gInfo m m'
          pure (m', gInfo')
        -- create item in both scopes
        createInternalChatItem user (CDGroupRcv gInfo' Nothing m') (CIRcvGroupEvent RGEMemberConnected) Nothing
        let scopeInfo = Just GCSIMemberSupport {groupMember_ = Just m'}
            gEvent = SGEMemberAccepted gmId (fromLocalProfile $ memberProfile m')
        createInternalChatItem user (CDGroupSnd gInfo' scopeInfo) (CISndGroupEvent gEvent) Nothing
        pure $ CRMemberAccepted user gInfo' m'
        where
          newMemberStatus = case memberConn m of
            Just c | connReady c -> GSMemConnected
            _ -> GSMemAnnounced
      _ -> throwCmdError "member should be pending approval and invitee, or pending review and not invitee"
  APIDeleteMemberSupportChat groupId gmId -> withUser $ \user -> do
    (gInfo, m) <- withFastStore $ \db -> (,) <$> getGroupInfo db cxt user groupId <*> getGroupMemberById db cxt user gmId
    when (isNothing $ supportChat m) $ throwCmdError "member has no support chat"
    when (memberPending m) $ throwCmdError "member is pending"
    (gInfo', m') <- withFastStore' $ \db -> do
      gInfo' <-
        if gmRequiresAttention m
          then decreaseGroupMembersRequireAttention db user gInfo
          else pure gInfo
      m' <- deleteGroupMemberSupportChat db m
      pure (gInfo', m')
    pure $ CRMemberSupportChatDeleted user gInfo' m'
  APIMembersRole groupId memberIds newRole -> withUser $ \user ->
    withGroupLock "memberRole" groupId $ do
      -- TODO [relays] possible optimization is to read only required members + relays
      (g@(Group gInfo members), gks) <- withFastStore $ \db -> getGroupKeys_ db cxt user groupId
      when (selfSelected gInfo) $ throwCmdError "can't change role for self"
      let (invitedMems, currentMems, unchangedMems, maxRole, anyAdmin, anyPending, anyPrivilegedTarget, anyRelay, anyRosterChange, finalPrivilegedCount) = selectMembers members
      when (length invitedMems + length currentMems + length unchangedMems /= length memberIds) $ throwChatError CEGroupMemberNotFound
      when (length memberIds > 1 && (anyAdmin || newRole >= GRAdmin)) $
        throwCmdError "can't change role of multiple members when admins selected, or new role is admin"
      when anyPending $ throwCmdError "can't change role of members pending approval"
      when (newRole >= GRModerator && any blockedByAdmin (invitedMems <> currentMems <> unchangedMems)) $
        throwCmdError "can't make blocked member a moderator or above, unblock first"
      when (anyRelay || newRole == GRRelay) $ throwCmdError "relay role can't be changed"
      -- TODO [multi-owner] allow once owners are added via link data - until then promoted owner would lack link authority
      when (useRelays' gInfo && newRole == GROwner) $ throwCmdError "owner role can't be assigned in channels"
      -- TODO allow moderators (needs UI) - relay is rejected above (anyRelay), so drop the GRAdmin floor:
      -- TODO   assertUserGroupRole gInfo (roleRequiredToChange maxRole newRole)
      assertUserGroupRole gInfo $ maximum ([GRAdmin, maxRole, newRole] :: [GroupMemberRole])
      -- in relay groups the roster has a single signer, so only the owner may change member/moderator/admin roles
      when (useRelays' gInfo && (isRosterRole newRole || anyPrivilegedTarget) && memberRole' (membership gInfo) /= GROwner) $
        throwCmdError "only the group owner can change moderator and admin roles"
      when (useRelays' gInfo && isRosterRole newRole && finalPrivilegedCount > maxGroupRosterSize) $
        throwCmdError $ "the number of members, moderators and admins would exceed the limit of " <> show maxGroupRosterSize
      (errs1, changed1) <- changeRoleInvitedMems user (GIK gInfo gks) invitedMems
      let doBumpRoster = useRelays' gInfo && memberRole' (membership gInfo) == GROwner && anyRosterChange
      -- roster (with the change projected in) before the delta, so a relay stores the blob at this version before forwarding the delta
      rosterVer <- if doBumpRoster then Just <$> broadcastRoster user (GIK gInfo gks) (RDRoleChanged newRole currentMems) else pure Nothing
      (errs2, changed2, acis, msgSigned) <- changeRoleCurrentMems user g gks rosterVer currentMems
      unless (null acis) $ toView $ CEvtNewChatItems user acis
      let errs = errs1 <> errs2
      unless (null errs) $ toView $ CEvtChatErrors errs
      pure $ CRMembersRoleUser {user, groupInfo = gInfo, members = changed1 <> changed2, toRole = newRole, msgSigned} -- same order is not guaranteed
    where
      selfSelected GroupInfo {membership} = elem (groupMemberId' membership) memberIds
      -- anyPrivilegedTarget: a target currently member/moderator/admin (gates the owner-only check); anyRosterChange:
      -- a current member's role change that alters the roster blob - the only case that bumps the version, since a
      -- bump with no delta reads as a gap to subscribers; finalPrivilegedCount: moderators + admins after the change.
      selectMembers :: [GroupMember] -> ([GroupMember], [GroupMember], [GroupMember], GroupMemberRole, Bool, Bool, Bool, Bool, Bool, Int)
      selectMembers = foldr' addMember ([], [], [], GRObserver, False, False, False, False, False, 0)
        where
          addMember m@GroupMember {groupMemberId, memberStatus, memberRole} (invited, current, unchanged, maxRole, anyAdmin, anyPending, anyPrivTarget, anyRelay, anyRosterChange, privCount)
            | groupMemberId `elem` memberIds =
                let maxRole' = max maxRole memberRole
                    anyAdmin' = anyAdmin || memberRole >= GRAdmin
                    anyPending' = anyPending || memberPending m
                    anyPrivTarget' = anyPrivTarget || isRosterRole memberRole
                    anyRelay' = anyRelay || memberRole == GRRelay
                    privCount' = if isRosterRole newRole then privCount + 1 else privCount
                 in if
                      | memberRole == newRole -> (invited, current, m : unchanged, maxRole', anyAdmin', anyPending', anyPrivTarget', anyRelay', anyRosterChange, privCount')
                      | memberStatus == GSMemInvited -> (m : invited, current, unchanged, maxRole', anyAdmin', anyPending', anyPrivTarget', anyRelay', anyRosterChange, privCount')
                      -- a current member's role actually changes here; it alters the roster iff the old or new role is on it
                      | otherwise -> (invited, m : current, unchanged, maxRole', anyAdmin', anyPending', anyPrivTarget', anyRelay', anyRosterChange || isRosterRole newRole || isRosterRole memberRole, privCount')
            | otherwise = (invited, current, unchanged, maxRole, anyAdmin, anyPending, anyPrivTarget, anyRelay, anyRosterChange, if isRosterRole memberRole then privCount + 1 else privCount)
      changeRoleInvitedMems :: User -> GroupInfoKeys -> [GroupMember] -> CM ([ChatError], [GroupMember])
      changeRoleInvitedMems user gInfo@(GIK g _) memsToChange = do
        -- not batched, as we need to send different invitations to different connections anyway
        mems_ <- forM memsToChange $ \m -> (Right <$> changeRole m) `catchAllErrors` (pure . Left)
        pure $ partitionEithers mems_
        where
          changeRole :: GroupMember -> CM GroupMember
          changeRole m@GroupMember {groupMemberId, memberContactId, localDisplayName = cName} = do
            withFastStore (\db -> (,) <$> mapM (getContact db cxt user) memberContactId <*> liftIO (getMemberInvitation db user groupMemberId)) >>= \case
              (Just ct, Just cReq) -> do
                sendGrpInvitation user ct gInfo (m :: GroupMember) {memberRole = newRole} cReq
                withFastStore' $ \db -> updateGroupMemberRole db user m newRole
                pure (m :: GroupMember) {memberRole = newRole}
              _ -> throwChatError $ CEGroupCantResendInvitation g cName
      changeRoleCurrentMems :: User -> Group -> GroupKeys -> Maybe VersionRoster -> [GroupMember] -> CM ([ChatError], [GroupMember], [AChatItem], Bool)
      changeRoleCurrentMems user (Group gInfo members) gks rosterVer memsToChange = case L.nonEmpty memsToChange of
        Nothing -> pure ([], [], [], False)
        Just memsToChange' -> do
          let mKey m = if isJust rosterVer then MemberKey <$> memberPubKey m else Nothing
              events = L.map (\m@GroupMember {memberId} -> XGrpMemRole memberId newRole (mKey m) rosterVer) memsToChange'
              recipients = filter memberCurrent members
          (msgs_, _gsr) <- sendGroupMessages user (GIK gInfo gks) Nothing False recipients False events
          let signed = any (either (const False) (\SndMessage {signedMsg_} -> isJust signedMsg_)) msgs_
              itemsData = zipWith (fmap . sndItemData) memsToChange (L.toList msgs_)
          cis_ <- saveSndChatItems user (CDGroupSnd gInfo Nothing) False itemsData Nothing False
          when (length cis_ /= length memsToChange) $ logError "changeRoleCurrentMems: memsToChange and cis_ length mismatch"
          let acis = map (AChatItem SCTGroup SMDSnd (GroupChat gInfo Nothing)) $ rights cis_
          (errs, changed) <- lift $ partitionEithers <$> withStoreBatch' (\db -> map (updMember db) memsToChange)
          pure (errs, changed, acis, signed)
          where
            sndItemData :: GroupMember -> SndMessage -> NewSndChatItemData c
            sndItemData GroupMember {groupMemberId, memberProfile} msg =
              let content = CISndGroupEvent $ SGEMemberRole groupMemberId (fromLocalProfile memberProfile) newRole
                  ts = ciContentTexts content
               in NewSndChatItemData msg content ts M.empty Nothing Nothing Nothing
            updMember db m = do
              updateGroupMemberRole db user m newRole
              pure (m :: GroupMember) {memberRole = newRole}
  APIBlockMembersForAll groupId memberIds blockFlag -> withUser $ \user ->
    withGroupLock "blockForAll" groupId $ do
      -- TODO [relays] possible optimization is to read only required members + relays
      (Group gInfo members, gks) <- withFastStore $ \db -> getGroupKeys_ db cxt user groupId
      when (selfSelected gInfo) $ throwCmdError "can't block/unblock self"
      -- TODO [relays] consider sending restriction to all members (remove filtering), as we do in delivery jobs
      let (blockMems, remainingMems, maxRole, anyAdmin, anyPending) = selectMembers members
      when (length blockMems /= length memberIds) $ throwChatError CEGroupMemberNotFound
      when (length memberIds > 1 && anyAdmin) $ throwCmdError "can't block/unblock multiple members when admins selected"
      when (length memberIds > 1 && anyPending) $ throwCmdError "can't block/unblock multiple members when members pending approval selected"
      assertUserGroupRole gInfo $ max GRModerator maxRole
      blockMembers user (GIK gInfo gks) blockMems remainingMems
    where
      selfSelected GroupInfo {membership} = elem (groupMemberId' membership) memberIds
      selectMembers :: [GroupMember] -> ([GroupMember], [GroupMember], GroupMemberRole, Bool, Bool)
      selectMembers = foldr' addMember ([], [], GRObserver, False, False)
        where
          addMember m@GroupMember {groupMemberId, memberRole} (block, remaining, maxRole, anyAdmin, anyPending)
            | groupMemberId `elem` memberIds =
                let maxRole' = max maxRole memberRole
                    anyAdmin' = anyAdmin || memberRole >= GRAdmin
                    anyPending' = anyPending || memberPending m
                 in (m : block, remaining, maxRole', anyAdmin', anyPending')
            | otherwise = (block, m : remaining, maxRole, anyAdmin, anyPending)
      blockMembers :: User -> GroupInfoKeys -> [GroupMember] -> [GroupMember] -> CM ChatResponse
      blockMembers user g@(GIK gInfo _) blockMems remainingMems = case L.nonEmpty blockMems of
        Nothing -> throwCmdError "no members to block/unblock"
        Just blockMems' -> do
          let mrs = if blockFlag then MRSBlocked else MRSUnrestricted
              events = L.map (\GroupMember {memberId} -> XGrpMemRestrict memberId MemberRestrictions {restriction = mrs}) blockMems'
          (msgs_, _gsr) <- sendGroupMessages_ user g recipients False events
          let msgSigned = any (either (const False) (\SndMessage {signedMsg_} -> isJust signedMsg_)) msgs_
              itemsData = zipWith (fmap . sndItemData) blockMems (L.toList msgs_)
          cis_ <- saveSndChatItems user (CDGroupSnd gInfo Nothing) False itemsData Nothing False
          when (length cis_ /= length blockMems) $ logError "blockMembers: blockMems and cis_ length mismatch"
          let acis = map (AChatItem SCTGroup SMDSnd (GroupChat gInfo Nothing)) $ rights cis_
          unless (null acis) $ toView $ CEvtNewChatItems user acis
          (errs, blocked) <- lift $ partitionEithers <$> withStoreBatch' (\db -> map (updateGroupMemberBlocked db user gInfo mrs) blockMems)
          unless (null errs) $ toView $ CEvtChatErrors errs
          -- TODO not batched - requires agent batch api
          forM_ blocked $ \m -> toggleNtf m (not blockFlag)
          pure CRMembersBlockedForAllUser {user, groupInfo = gInfo, members = blocked, blocked = blockFlag, msgSigned}
        where
          recipients = case blockMems of
            [GroupMember {memberStatus = GSMemPendingApproval}] -> []
            [GroupMember {memberStatus = GSMemPendingReview}] -> filter (\m -> memberRole' m >= GRModerator && memberCurrent m) remainingMems
            _ -> filter memberCurrent remainingMems
          sndItemData :: GroupMember -> SndMessage -> NewSndChatItemData c
          sndItemData GroupMember {groupMemberId, memberProfile} msg =
            let content = CISndGroupEvent $ SGEMemberBlocked groupMemberId (fromLocalProfile memberProfile) blockFlag
                ts = ciContentTexts content
             in NewSndChatItemData msg content ts M.empty Nothing Nothing Nothing
  APIRemoveMembers {groupId, groupMemberIds, withMessages, notice} -> withUser $ \user ->
    withGroupLock "removeMembers" groupId $ do
      -- TODO [relays] possible optimization is to read only required members + relays
      (Group gInfo members, gks) <- withFastStore $ \db -> getGroupKeys_ db cxt user groupId
      let (count, invitedMems, pendingApprvMems, pendingRvwMems, currentMems, maxRole, anyAdmin, anyPrivilegedRemoved, anyRosterRemoved) = selectMembers gmIds members
          gmIds = S.fromList $ L.toList groupMemberIds
          memCount = length groupMemberIds
      when (count /= memCount) $ throwChatError CEGroupMemberNotFound
      when (memCount > 1 && anyAdmin) $ throwCmdError "can't remove multiple members when admins selected"
      assertUserGroupRole gInfo $ max GRAdmin maxRole
      when (useRelays' gInfo && anyPrivilegedRemoved && memberRole' (membership gInfo) /= GROwner) $
        throwCmdError "only the group owner can remove members, moderators and admins"
      when (any invalidNotice notice) $ throwCmdError "notice ttl must be positive"
      when (isJust notice && any noticeUnsupported (invitedMems <> pendingApprvMems <> pendingRvwMems <> currentMems)) $
        throwCmdError "notice is not supported for moderators, admins, owners, relays, members on old versions and members not in the group"
      (errs1, deleted1) <- deleteInvitedMems user invitedMems
      let recipients = filter memberCurrent members
      let doBumpRoster = useRelays' gInfo && memberRole' (membership gInfo) == GROwner && anyRosterRemoved
      -- roster (excluding the removed members) before the delta, so a relay stores the blob at this version before forwarding the delta
      rosterVer <- if doBumpRoster then Just <$> broadcastRoster user (GIK gInfo gks) (RDRemoved currentMems) else pure Nothing
      (errs2, deleted2, acis2, signed2) <- deleteMemsSend user (GIK gInfo gks) Nothing rosterVer recipients currentMems
      (errs3, deleted3, acis3, signed3) <-
        foldM (\acc m -> deletePendingMember acc user (GIK gInfo gks) [m] m) ([], [], [], False) pendingApprvMems
      let moderators = filter (\GroupMember {memberRole} -> memberRole >= GRModerator) members
      (errs4, deleted4, acis4, signed4) <-
        foldM (\acc m -> deletePendingMember acc user (GIK gInfo gks) (m : moderators) m) ([], [], [], False) pendingRvwMems
      let acis = acis2 <> acis3 <> acis4
          errs = errs1 <> errs2 <> errs3 <> errs4
          deleted = deleted1 <> deleted2 <> deleted3 <> deleted4
          msgSigned = signed2 || signed3 || signed4
      -- Read group info with updated membersRequireAttention and publicMemberCount
      gInfo' <-
        if useRelays' gInfo
          then updatePublicGroupData user gInfo gks
          else withFastStore $ \db -> getGroupInfo db cxt user groupId
      let acis' = map (updateACIGroupInfo gInfo') acis
      unless (null acis') $ toView $ CEvtNewChatItems user acis'
      unless (null errs) $ toView $ CEvtChatErrors errs
      pure $ CRUserDeletedMembers user gInfo' deleted withMessages msgSigned -- same order is not guaranteed
    where
      -- anyPrivilegedRemoved: any removed member is member/moderator/admin (gates the owner-only check); anyRosterRemoved:
      -- a current roster member is removed - the only case that alters the blob and so bumps the version (pending/
      -- invited members aren't on the roster, and a bump with no delta reads as a gap to subscribers).
      selectMembers :: S.Set GroupMemberId -> [GroupMember] -> (Int, [GroupMember], [GroupMember], [GroupMember], [GroupMember], GroupMemberRole, Bool, Bool, Bool)
      selectMembers gmIds = foldl' addMember (0, [], [], [], [], GRObserver, False, False, False)
        where
          addMember acc@(n, invited, pendingApprv, pendingRvw, current, maxRole, anyAdmin, anyPrivRemoved, anyRosterRemoved) m@GroupMember {groupMemberId, memberStatus, memberRole}
            | groupMemberId `S.member` gmIds =
                let maxRole' = max maxRole memberRole
                    anyAdmin' = anyAdmin || memberRole >= GRAdmin
                    anyPrivRemoved' = anyPrivRemoved || isRosterRole memberRole
                    n' = n + 1
                 in case memberStatus of
                      GSMemInvited -> (n', m : invited, pendingApprv, pendingRvw, current, maxRole', anyAdmin', anyPrivRemoved', anyRosterRemoved)
                      GSMemPendingApproval -> (n', invited, m : pendingApprv, pendingRvw, current, maxRole', anyAdmin', anyPrivRemoved', anyRosterRemoved)
                      GSMemPendingReview -> (n', invited, pendingApprv, m : pendingRvw, current, maxRole', anyAdmin', anyPrivRemoved', anyRosterRemoved)
                      -- removed current member: alters the roster blob iff it currently holds a roster role
                      _ -> (n', invited, pendingApprv, pendingRvw, m : current, maxRole', anyAdmin', anyPrivRemoved', anyRosterRemoved || isRosterRole memberRole)
            | otherwise = acc
      noticeUnsupported m = not (memberCurrentOrPending m) || isRelay m || memberRole' m >= GRModerator || not (m `supportsVersion` linkNoticeVersion)
      deleteInvitedMems :: User -> [GroupMember] -> CM ([ChatError], [GroupMember])
      deleteInvitedMems user memsToDelete = do
        deleteMembersConnections user memsToDelete
        lift $ partitionEithers <$> withStoreBatch' (\db -> map (delMember db) memsToDelete)
        where
          delMember db m = do
            deleteGroupMember db user m
            pure m {memberStatus = GSMemRemoved}
      deletePendingMember :: ([ChatError], [GroupMember], [AChatItem], Bool) -> User -> GroupInfoKeys -> [GroupMember] -> GroupMember -> CM ([ChatError], [GroupMember], [AChatItem], Bool)
      deletePendingMember (accErrs, accDeleted, accACIs, accSigned) user gInfo recipients m = do
        (m', scopeInfo) <- mkMemberSupportChatInfo m
        (errs, deleted, acis, signed) <- deleteMemsSend user gInfo (Just scopeInfo) Nothing recipients [m']
        pure (errs <> accErrs, deleted <> accDeleted, acis <> accACIs, accSigned || signed)
      deleteMemsSend :: User -> GroupInfoKeys -> Maybe GroupChatScopeInfo -> Maybe VersionRoster -> [GroupMember] -> [GroupMember] -> CM ([ChatError], [GroupMember], [AChatItem], Bool)
      deleteMemsSend user g@(GIK gInfo _) chatScopeInfo rosterVer recipients memsToDelete = case L.nonEmpty memsToDelete of
        Nothing -> pure ([], [], [], False)
        Just memsToDelete' -> do
          let chatScope = toChatScope <$> chatScopeInfo
              events = L.map (\GroupMember {memberId} -> XGrpMemDel (GrpMemDel memberId withMessages rosterVer (isJust notice) notice)) memsToDelete'
          (msgs_, _gsr) <- sendGroupMessages user g chatScope False recipients False events
          let signed = any (either (const False) (\SndMessage {signedMsg_} -> isJust signedMsg_)) msgs_
              itemsData_ = zipWith (fmap . sndItemData) memsToDelete (L.toList msgs_)
              skipUnwantedItem = \case
                Right Nothing -> Nothing
                Right (Just a) -> Just $ Right a
                Left e -> Just $ Left e
              itemsData = mapMaybe skipUnwantedItem itemsData_
          cis_ <- saveSndChatItems user (CDGroupSnd gInfo chatScopeInfo) False itemsData Nothing False
          -- MUST run before delMember so getGroupMemberFileInfo can still resolve file info under fullDelete.
          when withMessages $ deleteMessages user gInfo memsToDelete
          deleteMembersConnections' user memsToDelete True
          (errs, deleted) <- lift $ partitionEithers <$> withStoreBatch' (\db -> map (delMember db) memsToDelete)
          let acis = map (AChatItem SCTGroup SMDSnd (GroupChat gInfo chatScopeInfo)) $ rights cis_
          pure (errs, deleted, acis, signed)
          where
            fullDelete = withMessages && groupFeatureUserAllowed SGFFullDelete gInfo
            sndItemData :: GroupMember -> SndMessage -> Maybe (NewSndChatItemData c)
            sndItemData GroupMember {groupMemberId, memberProfile, memberStatus} msg
              | memberStatus == GSMemRemoved || memberStatus == GSMemLeft = Nothing
              | otherwise =
                  let content = CISndGroupEvent $ SGEMemberDeleted groupMemberId (fromLocalProfile memberProfile)
                      ts = ciContentTexts content
                   in Just $ NewSndChatItemData msg content ts M.empty Nothing Nothing Nothing
            delMember db m = do
              -- We're in a function used in batch member deletion, and since we're passing same gInfo for each member,
              -- voided result (updated group info) may have incorrect state of membersRequireAttention.
              -- To avoid complicating code by chaining group info updates,
              -- instead we re-read it once after deleting all members before response.
              if fullDelete
                then void $ fullyDeleteMemberRecordIO db user gInfo m
                else void $ deleteOrUpdateMemberRecordIO db user gInfo m
              pure m {memberStatus = GSMemRemoved}
      deleteMessages user gInfo@GroupInfo {membership} ms
        | groupFeatureUserAllowed SGFFullDelete gInfo = deleteGroupMembersCIs user gInfo ms
        | otherwise = markGroupMembersCIsDeleted user gInfo ms membership
  APILeaveGroup groupId -> withUser $ \user@User {userId} -> do
    g@(GIK gInfo@GroupInfo {membership} _) <- withFastStore $ \db -> getGroupInfoKeys db cxt user groupId
    filesInfo <- withFastStore' $ \db -> getGroupFileInfo db user gInfo
    withGroupLock "leaveGroup" groupId $ do
      cancelFilesInProgress user filesInfo
      msg <-
        if useRelays' gInfo && isRelay membership
          then leaveChannelRelay g
          else leaveGroupSendMsg user g
      (gInfo', scopeInfo) <- mkLocalGroupChatScope gInfo
      ci <- saveSndChatItem user (CDGroupSnd gInfo' scopeInfo) msg (CISndGroupEvent SGEUserLeft)
      toView $ CEvtNewChatItems user [AChatItem SCTGroup SMDSnd (GroupChat gInfo' scopeInfo) ci]
      -- TODO delete direct connections that were unused
      deleteGroupLinkIfExists user gInfo'
      let relayRejected = useRelays' gInfo && isRelay membership
      -- member records are not deleted to keep history
      withFastStore' $ \db -> do
        updateGroupMemberStatus db userId membership GSMemLeft
        when relayRejected $ updateRelayOwnStatus_ db gInfo RSRejected
      let relayOwnStatus' = if relayRejected then Just RSRejected else relayOwnStatus gInfo
      pure $ CRLeftMemberUser user gInfo' {membership = membership {memberStatus = GSMemLeft}, relayOwnStatus = relayOwnStatus'}
    where
      -- Relay leaving channel: create delivery job for cursor-based sending and async connection cleanup.
      leaveChannelRelay g@(GIK gInfo _) = do
        msg@SndMessage {msgBody, signedMsg_} <-
          liftEither . runIdentity =<< lift (createSndMessages $ Identity (GroupId groupId, groupMsgSigning False g XGrpLeave, XGrpLeave))
        let body = encodeBatchElement signedMsg_ msgBody
        withFastStore' $ \db -> do
          deleteGroupDeliveryTasks db gInfo
          deleteGroupDeliveryJobs db gInfo
          createMsgDeliveryJob db gInfo (DJSGroup {jobSpec = DJRelayRemoved}) [] (hasNotification XGrpLeave_) body
        lift . void $ getDeliveryJobWorker True (groupId, DWSGroup)
        pure msg
      leaveGroupSendMsg user g@(GIK gInfo _) = do
        (members, recipients) <- getRecipients user gInfo
        msg <- sendGroupMessage' user g recipients XGrpLeave
        deleteMembersConnections' user members True
        pure msg
      getRecipients user gInfo
        | useRelays' gInfo = do
            relays <- withFastStore' $ \db -> getGroupRelayMembers db cxt user gInfo
            pure (relays, relays)
        | otherwise = do
            ms <- withFastStore' $ \db -> getGroupMembers db cxt user gInfo
            pure (ms, filter memberCurrentOrPending ms)
  APIListMembers groupId -> withUser $ \user ->
    CRGroupMembers user <$> withFastStore (\db -> getGroup db cxt user groupId)
  -- -- validate: prohibit to delete/archive if member is pending (has to communicate approval or rejection)
  -- APIDeleteGroupConversations groupId _gcId -> withUser $ \user -> do
  --   _gInfo <- withFastStore $ \db -> getGroupInfo db cxt user groupId
  --   ok_ -- CRGroupConversationsArchived
  -- APIArchiveGroupConversations groupId _gcId -> withUser $ \user -> do
  --   _gInfo <- withFastStore $ \db -> getGroupInfo db cxt user groupId
  --   ok_ -- CRGroupConversationsDeleted
  AddMember gName cName memRole -> withUser $ \user -> do
    (groupId, contactId) <- withFastStore $ \db -> (,) <$> getGroupIdByName db user gName <*> getContactIdByName db user cName
    processChatCommand cxt nm $ APIAddMember groupId contactId memRole
  JoinGroup gName enableNtfs -> withUser $ \user -> do
    groupId <- withFastStore $ \db -> getGroupIdByName db user gName
    processChatCommand cxt nm $ APIJoinGroup groupId enableNtfs
  AcceptMember gName gMemberName memRole -> withMemberName gName gMemberName $ \gId gMemberId -> APIAcceptMember gId gMemberId memRole
  MemberRole gName gMemberName memRole -> withMemberName gName gMemberName $ \gId gMemberId -> APIMembersRole gId [gMemberId] memRole
  BlockForAll gName gMemberName blocked -> withMemberName gName gMemberName $ \gId gMemberId -> APIBlockMembersForAll gId [gMemberId] blocked
  RemoveMembers gName gMemberNames withMessages notice -> withUser $ \user -> do
    (gId, gMemberIds) <- withStore $ \db -> do
      gId <- getGroupIdByName db user gName
      gMemberIds <- mapM (getGroupMemberIdByName db user gId) gMemberNames
      pure (gId, gMemberIds)
    processChatCommand cxt nm $ APIRemoveMembers gId gMemberIds withMessages notice
  LeaveGroup gName -> withUser $ \user -> do
    groupId <- withFastStore $ \db -> getGroupIdByName db user gName
    processChatCommand cxt nm $ APILeaveGroup groupId
  AllowRelayGroup gName -> withUser $ \user -> do
    groupId <- withFastStore $ \db -> getGroupIdByName db user gName
    processChatCommand cxt nm $ APIAllowRelayGroup groupId
  DeleteGroup gName -> withUser $ \user -> do
    groupId <- withFastStore $ \db -> getGroupIdByName db user gName
    processChatCommand cxt nm $ APIDeleteChat (ChatRef CTGroup groupId Nothing) (CDMFull True) Nothing
  ClearGroup gName -> withUser $ \user -> do
    groupId <- withFastStore $ \db -> getGroupIdByName db user gName
    processChatCommand cxt nm $ APIClearChat (ChatRef CTGroup groupId Nothing)
  ListMembers gName -> withUser $ \user -> do
    groupId <- withFastStore $ \db -> getGroupIdByName db user gName
    processChatCommand cxt nm $ APIListMembers groupId
  ListMemberSupportChats gName -> withUser $ \user -> do
    groupId <- withFastStore $ \db -> getGroupIdByName db user gName
    (Group gInfo members) <- withFastStore $ \db -> getGroup db cxt user groupId
    let memberSupportChats = filter (isJust . supportChat) members
    pure $ CRMemberSupportChats user gInfo memberSupportChats
  APIListGroups userId contactId_ search_ -> withUserId userId $ \user ->
    CRGroupsList user <$> withFastStore' (\db -> getBaseGroupDetails db cxt user contactId_ search_)
  ListGroups cName_ search_ -> withUser $ \user@User {userId} -> do
    ct_ <- forM cName_ $ \cName -> withFastStore $ \db -> getContactByName db cxt user cName
    processChatCommand cxt nm $ APIListGroups userId (contactId' <$> ct_) search_
  APIUpdateGroupProfile groupId p' -> withUser $ \user -> do
    gInfo <- withFastStore $ \db -> getGroupInfoKeys db cxt user groupId
    runUpdateGroupProfile user gInfo p' False
  UpdateGroupNames gName GroupProfile {displayName, fullName, shortDescr} ->
    updateGroupProfileByName gName $ \p -> p {displayName, fullName, shortDescr}
  ShowGroupProfile gName -> withUser $ \user ->
    CRGroupProfile user <$> withFastStore (\db -> getGroupInfoByName db cxt user gName)
  UpdateGroupDescription gName description ->
    updateGroupProfileByName gName $ \p -> p {description}
  ShowGroupDescription gName -> withUser $ \user ->
    CRGroupDescription user <$> withFastStore (\db -> getGroupInfoByName db cxt user gName)
  APISetPublicGroupAccess gId access@PublicGroupAccess {groupDomainClaim = newClaim} -> withUser $ \user -> do
    gInfo@(GIK GroupInfo {groupProfile = p@GroupProfile {publicGroup}} _) <- withStore $ \db -> getGroupInfoKeys db cxt user gId
    case publicGroup of
      Just pg@PublicGroupProfile {groupLink, publicGroupAccess = existingAccess} -> do
        let domainChanged = (claimDomain <$> newClaim) /= (claimDomain <$> (existingAccess >>= groupDomainClaim))
        forM_ (claimDomain <$> newClaim) $ \newDomain ->
          when domainChanged $ do
            NameRecord {nrSimplexChannel} <- resolveNameRecord user nm newDomain
            unless (nameResolvesTo groupLink nrSimplexChannel) $ throwChatError $ CESimplexDomainNotReady newDomain SDENoValidLink
        runUpdateGroupProfile user gInfo p {publicGroup = Just pg {publicGroupAccess = Just access}} (isJust newClaim && domainChanged)
      Nothing -> throwChatError $ CECommandError "not a public group"
  APICreateGroupLink groupId mRole -> withUser $ \user -> withGroupLock "createGroupLink" groupId $ do
    gInfo@GroupInfo {groupProfile} <- withFastStore $ \db -> getGroupInfo db cxt user groupId
    assertUserGroupRole gInfo GRAdmin
    when (mRole > GRMember) $ throwChatError $ CEGroupMemberInitialRole gInfo mRole
    groupLinkId <- GroupLinkId <$> drgRandomBytes 16
    subMode <- chatReadVar subscriptionMode
    let userData = encodeShortLinkData $ GroupShortLinkData {groupProfile, publicGroupData = Nothing}
        userLinkData = UserContactLinkData UserContactData {direct = True, owners = [], relays = [], userData, ratchetKeys = Nothing}
        crClientData = encodeJSON $ CRDataGroup groupLinkId
    (connId, ccLink) <- withAgent $ \a -> createConnection a nm (aUserId user) True True SCMContact (Just userLinkData) (Just crClientData) IKPQOff False subMode
    ccLink' <- setShortLinkType CCTGroup <$> shortenCreatedLink ccLink
    gVar <- asks random
    gLink <- withFastStore $ \db -> createGroupLink db gVar user gInfo connId ccLink' groupLinkId mRole subMode
    pure $ CRGroupLinkCreated user gInfo gLink
  APIGroupLinkMemberRole groupId mRole' -> withUser $ \user -> withGroupLock "groupLinkMemberRole" groupId $ do
    gInfo <- withFastStore $ \db -> getGroupInfo db cxt user groupId
    gLnk@GroupLink {acceptMemberRole} <- withFastStore $ \db -> getGroupLink db user gInfo
    assertUserGroupRole gInfo GRAdmin
    when (mRole' > GRMember) $ throwChatError $ CEGroupMemberInitialRole gInfo mRole'
    gLnk' <-
      if mRole' /= acceptMemberRole
        then withFastStore' $ \db -> setGroupLinkMemberRole db user gLnk mRole'
        else pure gLnk
    pure $ CRGroupLink user gInfo gLnk'
  APIDeleteGroupLink groupId -> withUser $ \user -> withGroupLock "deleteGroupLink" groupId $ do
    gInfo <- withFastStore $ \db -> getGroupInfo db cxt user groupId
    deleteGroupLink' user gInfo
    pure $ CRGroupLinkDeleted user gInfo
  APIGetGroupLink groupId -> withUser $ \user -> do
    gInfo <- withFastStore $ \db -> getGroupInfo db cxt user groupId
    gLnk <- withFastStore $ \db -> getGroupLink db user gInfo
    pure $ CRGroupLink user gInfo gLnk
  APIAddGroupShortLink groupId -> withUser $ \user -> do
    (g@(GIK gInfo _), gLink) <- withFastStore $ \db -> do
      g@(GIK gInfo _) <- getGroupInfoKeys db cxt user groupId
      gLink <- getGroupLink db user gInfo
      pure (g, gLink)
    gLink' <- setGroupLinkData nm user g gLink
    pure $ CRGroupLink user gInfo gLink'
  APICreateMemberContact gId gMemberId -> withUser $ \user -> do
    (g, m) <- withFastStore $ \db -> (,) <$> getGroupInfo db cxt user gId <*> getGroupMember db cxt user gId gMemberId
    assertUserGroupRole g GRAuthor
    unless (groupFeatureUserAllowed SGFDirectMessages g) $ throwCmdError "direct messages not allowed"
    case memberConn m of
      Just mConn@Connection {peerChatVRange} -> do
        unless (maxVersion peerChatVRange >= initialChatVersion) $ throwChatError CEPeerChatVRangeIncompatible
        when (isJust $ memberContactId m) $ throwCmdError "member contact already exists"
        subMode <- chatReadVar subscriptionMode
        -- TODO PQ should negotitate contact connection with PQSupportOn?
        (connId, CCLink cReq _) <- withAgent $ \a -> createConnection a nm (aUserId user) True False SCMInvitation Nothing Nothing IKPQOff True subMode
        -- [incognito] reuse membership incognito profile
        ct <- withFastStore' $ \db -> createMemberContact db user connId cReq g m mConn subMode
        void $ createChatItem user (CDDirectSnd ct) False CIChatBanner Nothing Nothing (Just epochStart)
        -- TODO not sure it is correct to set connections status here?
        pure $ CRNewMemberContact user ct g m
      _ -> throwChatError CEGroupMemberNotActive
  APISendMemberContactInvitation contactId msgContent_ -> withUser $ \user -> do
    (g@GroupInfo {groupId}, m, ct, cReq) <- withFastStore $ \db -> getMemberContact db cxt user contactId
    when (contactGrpInvSent ct) $ throwCmdError "x.grp.direct.inv already sent"
    case memberConn m of
      Just mConn -> do
        -- TODO [knocking] send in correct scope - modiy API
        let msg = XGrpDirectInv cReq msgContent_ Nothing
        (sndMsg, _, _) <- sendDirectMemberMessage mConn msg groupId
        withFastStore' $ \db -> setContactGrpInvSent db ct True
        let ct' = ct {contactGrpInvSent = True}
        forM_ msgContent_ $ \mc -> do
          ci <- saveSndChatItem user (CDDirectSnd ct') sndMsg (CISndMsgContent mc)
          toView $ CEvtNewChatItems user [AChatItem SCTDirect SMDSnd (DirectChat ct') ci]
        pure $ CRNewMemberContactSentInv user ct' g m
      _ -> throwChatError CEGroupMemberNotActive
  APIAcceptMemberContact contactId -> withUser $ \user -> do
    (g, mConn, ct, groupDirectInv) <- withFastStore $ \db -> getMemberContactInvited db cxt user contactId
    when (groupDirectInvStartedConnection groupDirectInv) $ throwCmdError "connection already started"
    connectMemberContact user g mConn ct groupDirectInv `catchAllErrors` \e -> do
      -- get updated contact, in case connection was started
      ct' <- withFastStore $ \db -> getContact db cxt user contactId
      toView $ CEvtChatInfoUpdated user (AChatInfo SCTDirect $ DirectChat ct')
      throwError e
    -- get updated contact (groupDirectInvStartedConnection) with connection
    ct' <- withFastStore $ \db -> do
      liftIO $ setMemberContactStartedConnection db ct
      getContact db cxt user contactId
    pure $ CRMemberContactAccepted user ct'
    where
      connectMemberContact user gInfo mConn Contact {activeConn} GroupDirectInvitation {groupDirectInvLink = cReq} =
        withInvitationLock "connect" (strEncode cReq) $ do
          subMode <- chatReadVar subscriptionMode
          case activeConn of
            -- Nothing is legacy branch for exisiting contacts without prepared connection;
            -- for new member contacts connection is prepared immediately (on xGrpDirectInv),
            -- so incognito profile can be attached to it and be visible in UI before accepting
            Nothing -> joinNewConn subMode
            Just conn@Connection {connStatus} -> case connStatus of
              ConnPrepared -> joinPreparedConn subMode conn $ connPresHeader conn
              _ -> throwChatError $ CEException "connection already started (past prepared status)"
        where
          joinNewConn subMode = do
            -- possible improvement: use agent connRequestAgentVersion to determine pqSupport here;
            -- for joinPreparedConn below - same + encodeConnInfoPQ;
            -- same for auto-accept on xGrpDirectInv
            (acId, binding) <- withAgent $ \a -> prepareConnectionToJoin a (aUserId user) True cReq PQSupportOff
            conn <- withStore $ \db -> do
              connId <- liftIO $ createMemberContactConn db user acId Nothing gInfo mConn ConnPrepared contactId subMode
              getConnectionById db cxt user connId
            joinPreparedConn subMode conn $ pure $ Just $ directPresHeader binding
          joinPreparedConn subMode conn getPresHeader = do
            -- [incognito] send membership incognito profile
            p <- presentUserBadgeWith user (incognitoMembershipProfile gInfo) getPresHeader $ userProfileDirect user (fromLocalProfile <$> incognitoMembershipProfile gInfo) Nothing True
            dm <- encodeConnInfo $ XInfo p Nothing
            sqSecured <- withAgent $ \a -> joinConnection a nm (aUserId user) (aConnId conn) True cReq dm PQSupportOff subMode
            let newStatus = if sqSecured then ConnSndReady else ConnJoined
            void $ withFastStore' $ \db -> updateConnectionStatusFromTo db conn ConnPrepared newStatus
  SetPublicGroupAccess gName access -> withUser $ \user -> do
    groupId <- withFastStore $ \db -> getGroupIdByName db user gName
    processChatCommand cxt nm $ APISetPublicGroupAccess groupId access
  CreateGroupLink gName mRole -> withUser $ \user -> do
    groupId <- withFastStore $ \db -> getGroupIdByName db user gName
    processChatCommand cxt nm $ APICreateGroupLink groupId mRole
  GroupLinkMemberRole gName mRole -> withUser $ \user -> do
    groupId <- withFastStore $ \db -> getGroupIdByName db user gName
    processChatCommand cxt nm $ APIGroupLinkMemberRole groupId mRole
  DeleteGroupLink gName -> withUser $ \user -> do
    groupId <- withFastStore $ \db -> getGroupIdByName db user gName
    processChatCommand cxt nm $ APIDeleteGroupLink groupId
  ShowGroupLink gName -> withUser $ \user -> do
    groupId <- withFastStore $ \db -> getGroupIdByName db user gName
    processChatCommand cxt nm $ APIGetGroupLink groupId
  SendGroupMessageQuote gName cName quotedMsg msg -> withUser $ \user -> do
    (gInfo, quotedItemId, mentions) <-
      withFastStore $ \db -> do
        gInfo <- getGroupInfoByName db cxt user gName
        let gId = groupId' gInfo
        qiId <- getGroupChatItemIdByText db user gId cName quotedMsg
        (gInfo, qiId,) <$> liftIO (getMessageMentions db user gId msg)
    let mc = MCText msg
    processChatCommand cxt nm $ APISendMessages (SRGroup (groupId' gInfo) Nothing (sendAsGroup' gInfo Nothing)) False Nothing False [ComposedMessage Nothing (Just quotedItemId) mc mentions]
  ClearNoteFolder -> withUser $ \user -> do
    folderId <- withFastStore (`getUserNoteFolderId` user)
    processChatCommand cxt nm $ APIClearChat (ChatRef CTLocal folderId Nothing)
  LastChats count_ -> withUser' $ \user -> do
    ChatConfig {maxChats} <- asks config
    let count = fromMaybe maxChats count_
    (errs, previews) <- partitionEithers <$> withFastStore' (\db -> getChatPreviews db cxt user False (PTLast count) clqNoFilters)
    unless (null errs) $ toView $ CEvtChatErrors (map ChatErrorStore errs)
    pure $ CRChats previews
  LastMessages (Just chatName) count search -> withUser $ \user -> do
    chatRef <- getChatRef user chatName
    chatResp <- processChatCommand cxt nm $ APIGetChat chatRef Nothing (CPLast count) search
    pure $ CRChatItems user (Just chatName) (aChatItems . chat $ chatResp)
  LastMessages Nothing count search -> withUser $ \user -> do
    chatItems <- withFastStore $ \db -> getAllChatItems db cxt user (CPLast count) search
    pure $ CRChatItems user Nothing chatItems
  LastChatItemId (Just chatName) index -> withUser $ \user -> do
    chatRef <- getChatRef user chatName
    chatResp <- processChatCommand cxt nm $ APIGetChat chatRef Nothing (CPLast $ index + 1) Nothing
    pure $ CRChatItemId user (fmap aChatItemId . listToMaybe . aChatItems . chat $ chatResp)
  LastChatItemId Nothing index -> withUser $ \user -> do
    chatItems <- withFastStore $ \db -> getAllChatItems db cxt user (CPLast $ index + 1) Nothing
    pure $ CRChatItemId user (fmap aChatItemId . listToMaybe $ chatItems)
  ShowChatItem (Just itemId) -> withUser $ \user -> do
    chatItem <- withFastStore $ \db -> do
      chatRef <- getChatRefViaItemId db user itemId
      getAChatItem db cxt user chatRef itemId
    pure $ CRChatItems user Nothing ((: []) chatItem)
  ShowChatItem Nothing -> withUser $ \user -> do
    chatItems <- withFastStore $ \db -> getAllChatItems db cxt user (CPLast 1) Nothing
    pure $ CRChatItems user Nothing chatItems
  ShowChatItemInfo chatName msg -> withUser $ \user -> do
    chatRef <- getChatRef user chatName
    itemId <- getChatItemIdByText user chatRef msg
    processChatCommand cxt nm $ APIGetChatItemInfo chatRef itemId
  ShowLiveItems on -> withUser $ \_ ->
    asks showLiveItems >>= atomically . (`writeTVar` on) >> ok_
  SendFile chatName f -> withUser $ \user -> do
    chatRef <- getChatRef user chatName
    case chatRef of
      ChatRef CTLocal folderId _ -> processChatCommand cxt nm $ APICreateChatItems folderId [composedMessage (Just f) (MCFile "")]
      _ -> withSendRef user chatRef $ \sendRef -> processChatCommand cxt nm $ APISendMessages sendRef False Nothing False [composedMessage (Just f) (MCFile "")]
  SendImage chatName f@(CryptoFile fPath _) -> withUser $ \user -> do
    chatRef <- getChatRef user chatName
    withSendRef user chatRef $ \sendRef -> do
      filePath <- lift $ toFSFilePath fPath
      unless (any (`isSuffixOf` map toLower fPath) imageExtensions) $ throwChatError CEFileImageType {filePath}
      fileSize <- getFileSize filePath
      unless (fileSize <= maxImageSize) $ throwChatError CEFileImageSize {filePath}
      preview <- liftIO $ imagePreview (f {filePath} :: CryptoFile)
      processChatCommand cxt nm $ APISendMessages sendRef False Nothing False [composedMessage (Just f) (MCImage "" preview)]
  ForwardFile chatName fileId -> forwardFile chatName fileId SendFile
  ForwardImage chatName fileId -> forwardFile chatName fileId SendImage
  SendFileDescription _chatName _f -> throwCmdError "TODO"
  -- TODO to use priority transactions we need a parameter that differentiates manual and automatic acceptance
  ReceiveFile fileId userApprovedRelays encrypted_ rcvInline_ filePath_ -> withUser $ \_ ->
    withFileLock "receiveFile" fileId $ do
      (user, ft@RcvFileTransfer {fileStatus}) <- withStore (`getRcvFileTransferById` fileId)
      encrypt <- (`fromMaybe` encrypted_) <$> chatReadVar encryptLocalFiles
      ft' <- (if encrypt && fileStatus == RFSNew then setFileToEncrypt else pure) ft
      receiveFile' user ft' userApprovedRelays rcvInline_ filePath_
  SetFileToReceive fileId userApprovedRelays encrypted_ -> withUser $ \_ -> do
    withFileLock "setFileToReceive" fileId $ do
      encrypt <- (`fromMaybe` encrypted_) <$> chatReadVar encryptLocalFiles
      cfArgs <- if encrypt then Just <$> (atomically . CF.randomArgs =<< asks random) else pure Nothing
      withStore' $ \db -> setRcvFileToReceive db fileId userApprovedRelays cfArgs
      ok_
  CancelFile fileId -> withUser $ \user@User {userId} ->
    withFileLock "cancelFile" fileId $
      withFastStore (\db -> getFileTransfer db user fileId) >>= \case
        FTSnd ftm@FileTransferMeta {xftpSndFile, cancelled} fts
          | cancelled -> throwChatError $ CEFileCancel fileId "file already cancelled"
          | not (null fts) && all fileCancelledOrCompleteSMP fts ->
              throwChatError $ CEFileCancel fileId "file transfer is complete"
          | otherwise -> do
              cancelSndFile user ftm fts True
              cref_ <- withFastStore' $ \db -> lookupChatRefByFileId db user fileId
              aci_ <- withFastStore $ \db -> lookupChatItemByFileId db cxt user fileId
              case (cref_, aci_) of
                (Nothing, _) ->
                  pure $ CRSndFileCancelled user Nothing ftm fts
                (Just (ChatRef CTDirect contactId _), Just aci) -> do
                  (contact, sharedMsgId) <- withFastStore $ \db -> (,) <$> getContact db cxt user contactId <*> getSharedMsgIdByFileId db userId fileId
                  void . sendDirectContactMessage user contact $ XFileCancel sharedMsgId
                  pure $ CRSndFileCancelled user (Just aci) ftm fts
                (Just (ChatRef CTGroup groupId scope), Just aci) -> do
                  (g@(GIK gInfo _), sharedMsgId) <- withFastStore $ \db -> (,) <$> getGroupInfoKeys db cxt user groupId <*> getSharedMsgIdByFileId db userId fileId
                  chatScopeInfo <- mapM (getChatScopeInfo cxt user) scope
                  recipients <- getGroupRecipients cxt user gInfo chatScopeInfo groupKnockingVersion
                  void . sendGroupMessage user g scope recipients False $ XFileCancel sharedMsgId
                  pure $ CRSndFileCancelled user (Just aci) ftm fts
                (Just _, _) -> throwChatError $ CEFileInternal "invalid chat ref for file transfer"
          where
            fileCancelledOrCompleteSMP SndFileTransfer {fileStatus = s} =
              s == FSCancelled || (s == FSComplete && isNothing xftpSndFile)
        FTRcv ftr@RcvFileTransfer {cancelled, fileStatus, xftpRcvFile}
          | cancelled -> throwChatError $ CEFileCancel fileId "file already cancelled"
          | rcvFileComplete fileStatus -> throwChatError $ CEFileCancel fileId "file transfer is complete"
          | otherwise -> case xftpRcvFile of
              Nothing -> do
                cancelRcvFileTransfer user ftr
                ci <- withFastStore $ \db -> lookupChatItemByFileId db cxt user fileId
                pure $ CRRcvFileCancelled user ci ftr
              Just XFTPRcvFile {agentRcvFileId} -> do
                forM_ (liveRcvFileTransferPath ftr) $ \filePath -> do
                  fsFilePath <- lift $ toFSFilePath filePath
                  liftIO $ removeFile fsFilePath `catchOwn'` \_ -> pure ()
                lift . forM_ agentRcvFileId $ \(AgentRcvFileId aFileId) ->
                  withAgent' (`xftpDeleteRcvFile` aFileId)
                aci_ <- fmap updatedAChatItem <$> resetRcvCIFileStatus user fileId CIFSRcvInvitation
                pure $ CRRcvFileCancelled user aci_ ftr
  FileStatus fileId -> withUser $ \user -> do
    withFastStore (\db -> lookupChatItemByFileId db cxt user fileId) >>= \case
      Nothing -> do
        fileStatus <- withFastStore $ \db -> getFileTransferProgress db user fileId
        pure $ CRFileTransferStatus user fileStatus
      Just ci@(AChatItem _ _ _ ChatItem {file}) -> case file of
        Just CIFile {fileProtocol = FPLocal} ->
          throwCmdError "not supported for local files"
        Just CIFile {fileProtocol = FPXFTP} ->
          pure $ CRFileTransferStatusXFTP user ci
        _ -> do
          fileStatus <- withFastStore $ \db -> getFileTransferProgress db user fileId
          pure $ CRFileTransferStatus user fileStatus
  ShowProfile -> withUser $ \user@User {profile} -> pure $ CRUserProfile user (fromLocalProfile profile)
  AddBadge cred -> withUser $ \user -> addUserBadge user cred >> ok user
  APIRedeemBadgeCode userId codeText -> withUserId userId $ \user -> redeemBadgeCode nm user codeText
  APIPurchaseBadge userId echoedInvoiceId origin payment -> withUserId userId $ \user -> handOverStoreReceipt user echoedInvoiceId origin payment
  APISetBadgeSubscriptionStatus status payment -> recordStoreSubscriptionStatus status payment >> ok_
  APICreateBadgeInvoice userId -> withUserId userId $ \user -> do
    void requireStoreService
    refuseWhileBadgeHeld user
    refuseWhileStoreReceiptPending user Nothing
    g <- asks random
    now <- badgeNow
    invoiceId <- UUID.toText <$> liftIO V4.nextRandom
    withStore' $ \db -> createBadgeStoreReceipt db g user invoiceId now
    pure $ CRBadgeInvoice user invoiceId
  APIGetBadgeState userId -> withUserId' userId $ \user -> do
    -- the read also signals the worker, whose results follow as CEvtBadgeChanged
    lift $ startBadgeWork user
    badgeStateResponse user
  APIGetBadgeLedger userId badgePurchaseId -> withUserId userId $ \user ->
    CRBadgeLedger user <$> withStore' (\db -> getBadgeLedger db user badgePurchaseId)
  APIAckBadgeAlert userId badgePurchaseId alertKind snooze episode -> withUserId userId $ \user -> do
    now <- badgeNow
    let snoozeUntil = if snooze then Just (addUTCTime nominalDay now) else Nothing
    withStore' $ \db -> setBadgeAlertAcked db user badgePurchaseId alertKind episode snoozeUntil
    -- after the write, so the pass it signals reads the ack rather than raising the alert again
    lift $ startBadgeWork user
    badgeStateResponse user
  APIRequestBadge userId -> withUserId userId requestBadgeNow
  APISetStoreService address -> do
    unlessM (asks $ storeServiceDev . config) $ throwCmdError "/_store service is only available in builds for a dev store service"
    chatWriteVar currentStoreService (Just address)
    ok_
  SetBotCommands commands -> withUserProfileLock "updateProfile" $ withUser $ \user@User {profile} -> do
    let LocalProfile {preferences} = profile
        prefs = Just (fromMaybe emptyChatPrefs preferences :: Preferences) {commands = Just commands}
        p = (fromLocalProfile profile :: Profile) {preferences = prefs, peerType = Just CPTBot}
    updateProfile user p
  UpdateProfile displayName shortDescr -> withUserProfileLock "updateProfile" $ withUser $ \user@User {profile} -> do
    let p = (fromLocalProfile profile :: Profile) {displayName, shortDescr, fullName = ""}
    updateProfile user p
  UpdateProfileImage image -> withUserProfileLock "updateProfile" $ withUser $ \user@User {profile} -> do
    let p = (fromLocalProfile profile :: Profile) {image}
    updateProfile user p
  UpdateProfileImageFromFile path -> withUserProfileLock "updateProfile" $ withUser $ \user@User {profile} -> do
    img <- readProfileImageFile path
    let p = (fromLocalProfile profile :: Profile) {image = Just img}
    updateProfile user p
  ShowProfileImage -> withUser $ \user@User {profile} -> pure $ CRUserProfileImage user $ fromLocalProfile profile
  SetUserFeature (ACF f) allowed -> withUserProfileLock "updateProfile" $ withUser $ \user@User {profile} -> do
    let p = (fromLocalProfile profile :: Profile) {preferences = Just . setPreference f (Just allowed) $ preferences' user}
    updateProfile user p
  SetContactFeature (ACF f) cName allowed_ -> withUser $ \user -> do
    ct@Contact {userPreferences} <- withFastStore $ \db -> getContactByName db cxt user cName
    let prefs' = setPreference f allowed_ $ Just userPreferences
    updateContactPrefs user ct prefs'
  SetGroupFeature (AGFNR f) gName enabled ->
    updateGroupProfileByName_ (Just $ toGroupFeature f) gName $ \p ->
      p {groupPreferences = Just . setGroupPreference f enabled $ groupPreferences p}
  SetGroupFeatureRole (AGFR f) gName enabled role ->
    updateGroupProfileByName_ (Just $ toGroupFeature f) gName $ \p ->
      p {groupPreferences = Just . setGroupPreferenceRole f enabled role $ groupPreferences p}
  SetGroupMemberAdmissionReview gName reviewAdmissionApplication ->
    updateGroupProfileByName gName $ \p@GroupProfile {memberAdmission} ->
      case memberAdmission of
        Nothing -> p {memberAdmission = Just (emptyGroupMemberAdmission :: GroupMemberAdmission) {review = reviewAdmissionApplication}}
        Just ma -> p {memberAdmission = Just (ma :: GroupMemberAdmission) {review = reviewAdmissionApplication}}
  SetGroupChatLayout gName chatLayout ->
    updateGroupProfileByName gName $ \p -> p {chatLayout}
  SetUserTimedMessages onOff -> withUserProfileLock "updateProfile" $ withUser $ \user@User {profile} -> do
    let allowed = if onOff then FAYes else FANo
        pref = TimedMessagesPreference allowed Nothing
        p = (fromLocalProfile profile :: Profile) {preferences = Just . setPreference' SCFTimedMessages (Just pref) $ preferences' user}
    updateProfile user p
  SetContactTimedMessages cName timedMessagesEnabled_ -> withUser $ \user -> do
    ct@Contact {userPreferences = userPreferences@Preferences {timedMessages}} <- withFastStore $ \db -> getContactByName db cxt user cName
    let currentTTL = timedMessages >>= \TimedMessagesPreference {ttl} -> ttl
        pref_ = tmeToPref currentTTL <$> timedMessagesEnabled_
        prefs' = setPreference' SCFTimedMessages pref_ $ Just userPreferences
    updateContactPrefs user ct prefs'
  SetGroupTimedMessages gName ttl_ -> do
    let pref = uncurry TimedMessagesGroupPreference $ maybe (FEOff, Just 86400) (\ttl -> (FEOn, Just ttl)) ttl_
    updateGroupProfileByName gName $ \p ->
      p {groupPreferences = Just . setGroupPreference' SGFTimedMessages pref $ groupPreferences p}
  SetLocalDeviceName name -> chatWriteVar localDeviceName name >> ok_
  ListRemoteHosts -> CRRemoteHostList <$> listRemoteHosts
  SwitchRemoteHost rh_ -> CRCurrentRemoteHost <$> switchRemoteHost rh_
  StartRemoteHost rh_ ca_ bp_ -> do
    (localAddrs, remoteHost_, inv@RCSignedInvitation {invitation = RCInvitation {port}}) <- startRemoteHost rh_ ca_ bp_
    pure CRRemoteHostStarted {remoteHost_, invitation = decodeLatin1 $ strEncode inv, ctrlPort = show port, localAddrs}
  StopRemoteHost rh_ -> closeRemoteHost rh_ >> ok_
  DeleteRemoteHost rh -> deleteRemoteHost rh >> ok_
  StoreRemoteFile rh encrypted_ localPath -> CRRemoteFileStored rh <$> storeRemoteFile rh encrypted_ localPath
  GetRemoteFile rh rf -> getRemoteFile rh rf >> ok_
  ConnectRemoteCtrl inv -> withUser_ $ do
    (remoteCtrl_, ctrlAppInfo) <- connectRemoteCtrlURI inv
    pure CRRemoteCtrlConnecting {remoteCtrl_, ctrlAppInfo, appVersion = currentAppVersion}
  FindKnownRemoteCtrl -> withUser_ $ findKnownRemoteCtrl >> ok_
  ConfirmRemoteCtrl rcId -> withUser_ $ do
    (rc, ctrlAppInfo) <- confirmRemoteCtrl rcId
    pure CRRemoteCtrlConnecting {remoteCtrl_ = Just rc, ctrlAppInfo, appVersion = currentAppVersion}
  VerifyRemoteCtrlSession sessId -> withUser_ $ verifyRemoteCtrlSession (execChatCommand CSRemoteCtrl) sessId
  StopRemoteCtrl -> withUser_ $ stopRemoteCtrl >> ok_
  ListRemoteCtrls -> withUser_ $ CRRemoteCtrlList <$> listRemoteCtrls
  DeleteRemoteCtrl rc -> withUser_ $ deleteRemoteCtrl rc >> ok_
  APIUploadStandaloneFile userId file@CryptoFile {filePath} -> withUserId userId $ \user -> do
    fsFilePath <- lift $ toFSFilePath filePath
    fileSize <- liftIO $ CF.getFileContentsSize file {filePath = fsFilePath}
    when (fileSize > toInteger maxFileSizeHard) $ throwChatError $ CEFileSize filePath
    (_, _, fileTransferMeta) <- xftpSndFileTransfer_ user file fileSize 1 Nothing Nothing
    pure CRSndStandaloneFileCreated {user, fileTransferMeta}
  APIStandaloneFileInfo FileDescriptionURI {clientData} -> pure . CRStandaloneFileInfo $ clientData >>= J.decodeStrict . encodeUtf8
  APIDownloadStandaloneFile userId uri file -> withUserId userId $ \user -> do
    ft <- receiveViaURI user uri file
    pure $ CRRcvStandaloneFileCreated user ft
  QuitChat -> liftIO exitSuccess
  ShowVersion -> do
    -- simplexmqCommitQ makes iOS builds crash m(
    let versionInfo = coreVersionInfo ""
    chatMigrations <- map upMigration <$> withFastStore' (getCurrentMigrations Nothing)
    agentMigrations <- withAgent getAgentMigrations
    pure $ CRVersionInfo {versionInfo, chatMigrations, agentMigrations}
  DebugLocks -> lift $ do
    chatLockName <- atomically . tryReadTMVar =<< asks chatLock
    chatEntityLocks <- getLocks =<< asks entityLocks
    agentLocks <- withAgent' debugAgentLocks
    pure CRDebugLocks {chatLockName, chatEntityLocks, agentLocks}
    where
      getLocks ls = atomically $ M.mapKeys enityLockString . M.mapMaybe id <$> (mapM tryReadTMVar =<< readTVar ls)
      enityLockString cle = case cle of
        CLInvitation bs -> "Invitation " <> safeDecodeUtf8 bs
        CLConnection connId -> "Connection " <> tshow connId
        CLContact ctId -> "Contact " <> tshow ctId
        CLGroup gId -> "Group " <> tshow gId
        CLUserContact ucId -> "UserContact " <> tshow ucId
        CLContactRequest crId -> "ContactRequest " <> tshow crId
        CLFile fId -> "File " <> tshow fId
        CLBadgeUser uId -> "BadgeUser " <> tshow uId
        CLUserProfile -> "UserProfile"
  DebugEvent event -> toView event >> ok_
  GetAgentSubsTotal userId -> withUserId userId $ \user -> do
    users <- withStore' $ \db -> getUsers db
    let userIds = map aUserId $ filter (\u -> isNothing (viewPwdHash u) || aUserId u == aUserId user) users
    (subsTotal, hasSession) <- lift $ withAgent' $ \a -> getAgentSubsTotal a userIds
    pure $ CRAgentSubsTotal user subsTotal hasSession
  GetAgentServersSummary userId -> withUserId userId $ \user -> do
    agentServersSummary <- lift $ withAgent' getAgentServersSummary
    withStore' $ \db -> do
      users <- getUsers db
      smpServers <- getServers db user SPSMP
      xftpServers <- getServers db user SPXFTP
      let presentedServersSummary = toPresentedServersSummary agentServersSummary users user smpServers xftpServers _defaultNtfServers
      pure $ CRAgentServersSummary user presentedServersSummary
    where
      getServers :: ProtocolTypeI p => DB.Connection -> User -> SProtocolType p -> IO [ProtocolServer p]
      getServers db user p = map (\UserServer {server} -> protoServer server) <$> getProtocolServers db p user
  ResetAgentServersStats -> withAgent resetAgentServersStats >> ok_
  GetAgentWorkers -> lift $ CRAgentWorkersSummary <$> withAgent' getAgentWorkersSummary
  GetAgentWorkersDetails -> lift $ CRAgentWorkersDetails <$> withAgent' getAgentWorkersDetails
  GetAgentSubs -> lift $ summary <$> withAgent' getAgentSubscriptions
    where
      summary SubscriptionsInfo {activeSubscriptions, pendingSubscriptions, removedSubscriptions} =
        CRAgentSubs
          { activeSubs = foldl' countSubs M.empty activeSubscriptions,
            pendingSubs = foldl' countSubs M.empty pendingSubscriptions,
            removedSubs = foldl' accSubErrors M.empty removedSubscriptions
          }
        where
          countSubs m SubInfo {server} = M.alter (Just . maybe 1 (+ 1)) server m
          accSubErrors m = \case
            SubInfo {server, subError = Just e} -> M.alter (Just . maybe [e] (e :)) server m
            _ -> m
  GetAgentSubsDetails -> lift $ CRAgentSubsDetails <$> withAgent' getAgentSubscriptions
  GetAgentQueuesInfo -> lift $ CRAgentQueuesInfo <$> withAgent' getAgentQueuesInfo
  -- CustomChatCommand is unsupported, it can be processed in preCmdHook
  -- in a modified CLI app or core - the hook should return Either (Either ChatError ChatResponse) ChatCommand,
  -- where Left means command result, and Right – some other command to be processed by this function.
  CustomChatCommand _cmd -> withUser $ \_ -> throwCmdError "not supported"
  where
    ok_ = pure $ CRCmdOk Nothing
    ok = pure . CRCmdOk . Just
    getChatRef :: User -> ChatName -> CM ChatRef
    getChatRef user (ChatName cType name) = do
      chatId <- case cType of
        CTDirect -> withFastStore $ \db -> getContactIdByName db user name
        CTGroup -> withFastStore $ \db -> getGroupIdByName db user name
        CTLocal
          | name == "" -> withFastStore (`getUserNoteFolderId` user)
          | otherwise -> throwCmdError "not supported"
        _ -> throwCmdError "not supported"
      pure $ ChatRef cType chatId Nothing
    getSendAsGroup :: User -> ChatRef -> CM ShowGroupAsSender
    getSendAsGroup user' (ChatRef CTGroup chatId scope) = (`sendAsGroup'` scope) <$> withFastStore (\db -> getGroupInfo db cxt user' chatId)
    getSendAsGroup _ _ = pure False
    getChatRefAndMentions :: User -> ChatName -> Text -> CM (ChatRef, Map MemberName GroupMemberId)
    getChatRefAndMentions user cName msg = do
      chatRef@(ChatRef cType chatId _) <- getChatRef user cName
      (chatRef,) <$> case cType of
        CTGroup -> withFastStore' $ \db -> getMessageMentions db user chatId msg
        _ -> pure []
    checkChatStopped :: CM ChatResponse -> CM ChatResponse
    checkChatStopped a = asks agentAsync >>= readTVarIO >>= maybe a (const $ throwChatError CEChatNotStopped)
    setStoreChanged :: CM ()
    setStoreChanged = asks chatStoreChanged >>= atomically . (`writeTVar` True)
#if !defined(dbPostgres)
    withStoreChanged :: CM () -> CM ChatResponse
    withStoreChanged a = checkChatStopped $ a >> setStoreChanged >> ok_
#endif
    checkStoreNotChanged :: CM ChatResponse -> CM ChatResponse
    checkStoreNotChanged = ifM (asks chatStoreChanged >>= readTVarIO) (throwChatError CEChatStoreChanged)
    withUserName :: UserName -> (UserId -> ChatCommand) -> CM ChatResponse
    withUserName uName cmd = withFastStore (`getUserIdByName` uName) >>= processChatCommand cxt nm . cmd
    withContactName :: ContactName -> (ContactId -> ChatCommand) -> CM ChatResponse
    withContactName cName cmd = withUser $ \user ->
      withFastStore (\db -> getContactIdByName db user cName) >>= processChatCommand cxt nm . cmd
    withMemberName :: GroupName -> ContactName -> (GroupId -> GroupMemberId -> ChatCommand) -> CM ChatResponse
    withMemberName gName mName cmd = withUser $ \user ->
      getGroupAndMemberId user gName mName >>= processChatCommand cxt nm . uncurry cmd
    getConnectionCode :: ConnId -> CM Text
    getConnectionCode connId = verificationCode . codeAD <$> withAgent (`getConnectionVerifyCodes` connId)
    getChannelMemberCode :: GroupInfo -> GroupMember -> CM Text
    getChannelMemberCode GroupInfo {membership} m =
      case (memberPubKey membership, memberPubKey m) of
        (Just ownKey, Just memKey) -> pure $ channelMemberCode ownKey memKey
        _ -> throwCmdError "no member key to compute security code"
    verifyConnectionCode :: User -> Connection -> Maybe Text -> CM ChatResponse
    verifyConnectionCode user conn@Connection {connId} (Just code) = do
      code' <- getConnectionCode $ aConnId conn
      let verified = sameVerificationCode code code'
      when verified . withFastStore' $ \db -> setConnectionVerified db user connId $ Just code'
      pure $ CRConnectionVerified user verified code'
    verifyConnectionCode user conn@Connection {connId} _ = do
      code' <- getConnectionCode $ aConnId conn
      withFastStore' $ \db -> setConnectionVerified db user connId Nothing
      pure $ CRConnectionVerified user False code'
    verifyChannelMemberCode :: User -> GroupInfo -> GroupMember -> Maybe Text -> CM ChatResponse
    verifyChannelMemberCode user g m (Just code) = do
      code' <- getChannelMemberCode g m
      let verified = sameVerificationCode code code'
      when verified . withFastStore' $ \db -> setGroupMemberVerified db user (groupMemberId' m) $ Just code'
      pure $ CRConnectionVerified user verified code'
    verifyChannelMemberCode user g m _ = do
      code' <- getChannelMemberCode g m
      withFastStore' $ \db -> setGroupMemberVerified db user (groupMemberId' m) Nothing
      pure $ CRConnectionVerified user False code'
    getSentChatItemIdByText :: User -> ChatRef -> Text -> CM Int64
    getSentChatItemIdByText user@User {userId, localDisplayName} (ChatRef cType cId _scope) msg = case cType of
      CTDirect -> withFastStore $ \db -> getDirectChatItemIdByText db userId cId SMDSnd msg
      CTGroup -> withFastStore $ \db -> getGroupChatItemIdByText db user cId (Just localDisplayName) msg
      CTLocal -> withFastStore $ \db -> getLocalChatItemIdByText db user cId SMDSnd msg
      _ -> throwCmdError "not supported"
    getChatItemIdByText :: User -> ChatRef -> Text -> CM Int64
    getChatItemIdByText user (ChatRef cType cId _scope) msg = case cType of
      CTDirect -> withFastStore $ \db -> getDirectChatItemIdByText' db user cId msg
      CTGroup -> withFastStore $ \db -> getGroupChatItemIdByText' db user cId msg
      CTLocal -> withFastStore $ \db -> getLocalChatItemIdByText' db user cId msg
      _ -> throwCmdError "not supported"
    connectViaInvitation :: User -> IncognitoEnabled -> CreatedLinkInvitation -> Maybe ContactId -> CM (Connection, Maybe Profile)
    connectViaInvitation user@User {userId} incognito (CCLink cReq@(CRInvitationUri crData e2e) sLnk_) contactId_ =
      withInvitationLock "connect" (strEncode cReq) $ do
        subMode <- chatReadVar subscriptionMode
        lift (withAgent' (`connRequestAgentVersion` cReq)) >>= \case
          Nothing -> throwChatError CEInvalidConnReq
          -- TODO PQ the error above should be CEIncompatibleConnReqVersion, also the same API should be called in Plan
          Just _ -> do
            let chatV = initialChatVersion
            withFastStore' (\db -> getConnectionEntityByConnReq db cxt user cReqs) >>= \case
              Nothing -> joinNewConn chatV
              Just (RcvDirectMsgConnection conn@Connection {connStatus, contactConnInitiated, customUserProfileId} _ct_)
                | connStatus == ConnNew && contactConnInitiated -> joinNewConn chatV -- own connection link
                | connStatus == ConnPrepared -> do -- retrying join after error
                    localIncognitoProfile <- forM customUserProfileId $ \pId -> withFastStore $ \db -> getProfileById db userId pId
                    joinPreparedConn conn (fromLocalProfile <$> localIncognitoProfile) $ connPresHeader conn
              Just ent -> throwCmdError $ "connection is not RcvDirectMsgConnection: " <> show (connEntityInfo ent)
            where
              -- all supported versions support PQ encryption
              pqSup' = PQSupportOn
              joinNewConn chatV = do
                -- [incognito] generate profile to send
                incognitoProfile <- if incognito then Just <$> liftIO (generateIncognitoProfile user) else pure Nothing
                (connId, binding) <- withAgent $ \a -> prepareConnectionToJoin a (aUserId user) True cReq pqSup'
                let ccLink = CCLink cReq $ serverShortLink <$> sLnk_
                conn <- withFastStore' $ \db -> createDirectConnection' db userId connId ccLink contactId_ ConnPrepared incognitoProfile subMode chatV pqSup'
                joinPreparedConn conn incognitoProfile $ pure $ Just $ directPresHeader binding
              joinPreparedConn conn incognitoProfile getPresHeader = do
                profileToSend <- presentUserBadgeWith user incognitoProfile getPresHeader $ userProfileDirect user incognitoProfile Nothing True
                dm <- encodeConnInfoPQ pqSup' $ XInfo profileToSend Nothing
                sqSecured <- withAgent $ \a -> joinConnection a nm (aUserId user) (aConnId conn) True cReq dm pqSup' subMode
                let newStatus = if sqSecured then ConnSndReady else ConnJoined
                conn' <- withFastStore' $ \db -> updateConnectionStatusFromTo db conn ConnPrepared newStatus
                pure (conn', incognitoProfile)
              cReqs =
                ( CRInvitationUri crData {crScheme = SSSimplex} e2e,
                  CRInvitationUri crData {crScheme = simplexChat} e2e
                )
    connectViaContact :: User -> Maybe PreparedChatEntity -> IncognitoEnabled -> CreatedLinkContact -> Maybe SharedMsgId -> Maybe (SharedMsgId, MsgContent) -> CM ConnectViaContactResult
    connectViaContact user@User {userId} preparedEntity_ incognito (CCLink cReq@(CRContactUri crData@ConnReqUriData {crClientData} e2e) sLnk) welcomeSharedMsgId msg_ = withInvitationLock "connectViaContact" (strEncode cReq) $ do
      let groupLinkId = crClientData >>= decodeJSON >>= \(CRDataGroup gli) -> Just gli
      -- groupLinkId is Nothing for business chats
      when (isJust msg_ && isJust groupLinkId) $ throwChatError CEConnReqMessageProhibited
      case preparedEntity_ of
        Just (PCEContact ct@Contact {activeConn}) -> case activeConn of
          Nothing -> connect' Nothing Nothing Nothing
          Just conn@Connection {connStatus, xContactId} -> case connStatus of
            ConnPrepared -> joinPreparedConn' xContactId conn Nothing
            _ -> pure $ CVRConnectedContact ct
        Just (PCEGroup gInfo GroupMember {activeConn}) -> case activeConn of
          Nothing -> connect' groupLinkId Nothing (Just $ Just gInfo)
          Just conn@Connection {connStatus, xContactId} -> case connStatus of
            ConnPrepared -> joinPreparedConn' xContactId conn (Just $ Just gInfo)
            _ -> connect' groupLinkId xContactId (Just $ Just gInfo) -- why not "already connected" for host member?
        Nothing ->
          withFastStore' (\db -> getConnReqContactXContactId db cxt user cReqHash1 cReqHash2) >>= \case
            Right ct@Contact {activeConn} -> case groupLinkId of
              Nothing -> case activeConn of
                Just conn@Connection {connStatus = ConnPrepared, xContactId} -> joinPreparedConn' xContactId conn Nothing
                _ -> pure $ CVRConnectedContact ct
              Just gLinkId ->
                -- allow repeat contact request
                -- TODO [short links] is this branch needed? it probably remained from the time we created host contact
                connect' (Just gLinkId) Nothing (Just Nothing)
            Left conn_ -> case conn_ of
              Just conn@Connection {connStatus = ConnPrepared, xContactId} -> joinPreparedConn' xContactId conn (groupLinkId $> Nothing)
              -- TODO [short links] this is executed on repeat request after success
              -- it probably should send the second message without creating the second connection?
              Just Connection {xContactId} -> connect' groupLinkId xContactId (groupLinkId $> Nothing)
              Nothing -> connect' groupLinkId Nothing (groupLinkId $> Nothing)
      where
        cReqHash1 = contactCReqHash $ CRContactUri crData {crScheme = SSSimplex} e2e
        cReqHash2 = contactCReqHash $ CRContactUri crData {crScheme = simplexChat} e2e
        -- relay-group joins (only via connectToRelay) carry the target relay member in preparedEntity_;
        -- its memberId binds the join signature so a sibling relay can't replay it
        relayMemberId_ = case preparedEntity_ of
          Just (PCEGroup (GIK gInfo _) m) | useRelays' gInfo -> Just (memberId' m)
          _ -> Nothing
        joinPreparedConn' xContactId_ conn@Connection {connId, customUserProfileId} gInfo_ = do
          checkLinkNotice cReq
          when (incognito /= isJust customUserProfileId) $ throwCmdError "incognito mode is different from prepared connection"
          -- TODO [relays] member: refactor joinContact and up avoiding parallel ifs, xContactId is not used
          xContactId <- mkXContactId xContactId_
          ((cReq', reqHeader_), localIncognitoProfile) <- withFastStore $ \db -> (,) <$> getConnReqContact db connId <*> forM customUserProfileId (getProfileById db userId)
          let incognitoProfile = fromLocalProfile <$> localIncognitoProfile
          conn' <- joinContact user conn cReq' incognitoProfile reqHeader_ xContactId welcomeSharedMsgId msg_ gInfo_ relayMemberId_ PQSupportOn
          pure $ CVRSentInvitation conn' incognitoProfile
        connect' groupLinkId xContactId_ gInfo_ = do
          checkLinkNotice cReq
          let inGroup = isJust groupLinkId
              pqSup = if inGroup then PQSupportOff else PQSupportOn
          (connId, chatV, reqHeader) <- prepareContact user cReq pqSup
          xContactId <- mkXContactId xContactId_
          -- [incognito] generate profile to send, or use membership profile for relay groups
          incognitoProfile_ <- case gInfo_ of
            Just (Just (GIK gInfo _)) | useRelays' gInfo -> pure $ ExistingIncognito <$> incognitoMembershipProfile gInfo
            _ -> if incognito then Just . NewIncognito <$> liftIO (generateIncognitoProfile user) else pure Nothing
          let incognitoProfile = fromIncognitoProfile <$> incognitoProfile_
          subMode <- chatReadVar subscriptionMode
          let sLnk' = serverShortLink <$> sLnk
          conn <- withFastStore' $ \db -> createConnReqConnection db userId connId preparedEntity_ cReq reqHeader cReqHash1 sLnk' xContactId incognitoProfile_ groupLinkId subMode chatV pqSup
          conn' <- joinContact user conn cReq incognitoProfile (Just reqHeader) xContactId welcomeSharedMsgId msg_ gInfo_ relayMemberId_ pqSup
          pure $ CVRSentInvitation conn' incognitoProfile
    connectContactViaAddress :: User -> IncognitoEnabled -> Contact -> CreatedLinkContact -> CM ChatResponse
    connectContactViaAddress user@User {userId} incognito ct@Contact {contactId, activeConn} (CCLink cReq shortLink) = do
      checkLinkNotice cReq
      withInvitationLock "connectContactViaAddress" (strEncode cReq) $
        case activeConn of
          Nothing -> do
            let pqSup = PQSupportOn
            (connId, chatV, reqHeader) <- prepareContact user cReq pqSup
            newXContactId <- XContactId <$> drgRandomBytes 16
            -- [incognito] generate profile to send
            incognitoProfile <- if incognito then Just <$> liftIO (generateIncognitoProfile user) else pure Nothing
            subMode <- chatReadVar subscriptionMode
            let cReqHash = contactCReqHash cReq
            conn <- withFastStore' $ \db -> createConnReqConnection db userId connId (Just $ PCEContact ct) cReq reqHeader cReqHash shortLink newXContactId (NewIncognito <$> incognitoProfile) Nothing subMode chatV pqSup
            void $ joinContact user conn cReq incognitoProfile (Just reqHeader) newXContactId Nothing Nothing Nothing Nothing pqSup
            ct' <- withStore $ \db -> getContact db cxt user contactId
            pure $ CRSentInvitationToContact user ct' incognitoProfile
          Just conn@Connection {connId, connStatus, xContactId = xContactId_, customUserProfileId} -> case connStatus of
            ConnPrepared -> do
              when (incognito /= isJust customUserProfileId) $ throwCmdError "incognito mode is different from prepared connection"
              xContactId <- mkXContactId xContactId_
              ((cReq', reqHeader_), localIncognitoProfile) <- withFastStore $ \db -> (,) <$> getConnReqContact db connId <*> forM customUserProfileId (getProfileById db userId)
              let incognitoProfile = fromLocalProfile <$> localIncognitoProfile
              void $ joinContact user conn cReq' incognitoProfile reqHeader_ xContactId Nothing Nothing Nothing Nothing PQSupportOn
              ct' <- withStore $ \db -> getContact db cxt user contactId
              pure $ CRSentInvitationToContact user ct' incognitoProfile
            _ -> throwCmdError "contact already has connection"
    connectToRelay :: User -> GroupInfoKeys -> ShortLinkContact -> CM (ShortLinkContact, GroupMember, Either ChatError ())
    connectToRelay user g@(GIK gInfo _) relayLink = do
      gVar <- asks random
      -- Save relayLink to re-use relay member record on retry (check by relayLink)
      relayMember <- withFastStore $ \db -> getCreateRelayForMember db cxt gVar user gInfo relayLink
      r <- tryAllErrors $ do
        (FixedLinkData {rootKey = relayKey, linkEntityId}, _, cReq, sLinkData_) <- getShortLinkConnReq nm user relayLink
        relayMemberId <- case (sLinkData_, linkEntityId) of
          (Just (SLDRelayLink RelayShortLinkData {relayProfile = p}), Just entityId) -> do
            withFastStore $ \db -> updateRelayMemberData db cxt user relayMember (MemberId entityId) (MemberKey relayKey) p
            pure $ MemberId entityId
          _ -> throwChatError $ CEException "relay link: no relay link data or entity id"
        let relayLinkToConnect = CCLink cReq (Just relayLink)
        void $ connectViaContact user (Just $ PCEGroup g (relayMember {memberId = relayMemberId})) (incognitoMembership gInfo) relayLinkToConnect Nothing Nothing
      relayMember' <- withFastStore $ \db -> getGroupMember db cxt user (groupId' gInfo) (groupMemberId' relayMember)
      pure (relayLink, relayMember', r)
    syncSubscriberRelays :: User -> GroupInfo -> [ShortLinkContact] -> CM ()
    syncSubscriberRelays user gInfo currentRelayLinks = void . tryAllErrors $ do
      localRelayMembers <- withFastStore' $ \db -> getGroupRelayMembers db cxt user gInfo
      silentlyRemoved <- withFastStore' $ \db -> getGroupSilentlyRemoved db gInfo
      let activeRelayMembers = filter memberCurrent localRelayMembers
          memberRelayLink GroupMember {relayLink = rl} = rl
          localRelayLinks = mapMaybe memberRelayLink activeRelayMembers
          newRelayLinks = filter (`notElem` localRelayLinks) currentRelayLinks
      unless silentlyRemoved $ forM_ newRelayLinks $ \rlnk -> void . tryAllErrors $
        connectToRelayAsync user gInfo rlnk
      forM_ localRelayMembers $ \m ->
        case memberRelayLink m of
          -- Remove relay if its link is no longer in the current link data.
          -- Inactive relays (e.g. left) are only cleaned up when no active relays remain,
          -- as that is the only case where the owner's relay removal can't be forwarded.
          Just rlnk | rlnk `notElem` currentRelayLinks,
                      memberCurrent m || null activeRelayMembers ->
            void . tryAllErrors $ do
              deleteMemberConnection m
              deleteOrUpdateMemberRecord user gInfo m
          _ -> pure ()
    prepareContact :: User -> ConnReqContact -> PQSupport -> CM (ConnId, VersionChat, ProofPresHeader)
    prepareContact user cReq pqSup = do
      lift (withAgent' (`connRequestAgentVersion` cReq)) >>= \case
        Nothing -> throwChatError CEInvalidConnReq
        Just _ -> do
          let chatV = initialChatVersion
          (connId, binding) <- withAgent $ \a -> prepareConnectionToJoin a (aUserId user) True cReq pqSup
          pure (connId, chatV, directPresHeader binding)
    mkXContactId :: Maybe XContactId -> CM XContactId
    mkXContactId = maybe (XContactId <$> drgRandomBytes 16) pure
    joinContact :: User -> Connection -> ConnReqContact -> Maybe Profile -> Maybe ProofPresHeader -> XContactId -> Maybe SharedMsgId -> Maybe (SharedMsgId, MsgContent) -> Maybe (Maybe GroupInfoKeys) -> Maybe MemberId -> PQSupport -> CM Connection
    joinContact user conn cReq incognitoProfile reqHeader_ xContactId welcomeSharedMsgId msg_ gInfo_ relayMemberId_ pqSup = do
      -- gInfo_ is Maybe (Maybe GroupInfo), where Just Nothing means "some unknown group", e.g. when joining via link without profile
      profileToSend <-
        presentUserBadge user incognitoProfile presHeader_ $ case gInfo_ of
          Just gInfo_' -> userProfileInGroup' user ((\(GIK g _) -> g) <$> gInfo_') incognitoProfile
          Nothing -> userProfileDirect user incognitoProfile Nothing True
      dm <- case gInfo_ of
        Just (Just gInfo@(GIK g gks))
          | useRelays' g -> case relayMemberId_ of
              Just relayMemberId -> encodeXMemberConnInfo pqSup gInfo relayMemberId profileToSend
              Nothing -> throwChatError $ CEInternalError "relay group join without target relay memberId"
          | otherwise -> encodeConnInfoPQ pqSup $ XContact profileToSend (Just $ groupMemberKey gks) (Just xContactId) welcomeSharedMsgId msg_
        _ ->
          encodeConnInfoPQ pqSup $ XContact profileToSend Nothing (Just xContactId) welcomeSharedMsgId msg_
      subMode <- chatReadVar subscriptionMode
      void $ withAgent $ \a -> joinConnection a nm (aUserId user) (aConnId conn) True cReq dm pqSup subMode
      withFastStore' $ \db -> updateConnectionStatusFromTo db conn ConnPrepared ConnJoined
      where
        presHeader_ = case gInfo_ of
          Just (Just (GIK g _)) | useRelays' g -> groupPresHeader g
          _ -> reqHeader_
    contactMember :: Contact -> [GroupMember] -> Maybe GroupMember
    contactMember Contact {contactId} =
      find $ \GroupMember {memberContactId = cId, memberStatus = s} ->
        cId == Just contactId && s /= GSMemRejected && s /= GSMemRemoved && s /= GSMemLeft
    checkSndFile :: Maybe LocalBadge -> CryptoFile -> CM Integer
    checkSndFile sndBadge (CryptoFile f cfArgs) = do
      fsFilePath <- lift $ toFSFilePath f
      unlessM (doesFileExist fsFilePath) . throwChatError $ CEFileNotFound f
      fileSize <- liftIO $ CF.getFileContentsSize $ CryptoFile fsFilePath cfArgs
      lims <- asks $ fileSizeLimits . config
      now <- liftIO getCurrentTime
      when (fileSize > maxSndXFTPFileSize lims now sndBadge) $ throwChatError $ CEFileSize f
      pure fileSize
    updateProfile :: User -> Profile -> CM ChatResponse
    updateProfile user@User {profile = LocalProfile {contactDomain}} p = updateProfile_ user p' True $ withFastStore $ \db -> updateUserProfile db user p'
      where
        p' = (p :: Profile) {contactDomain}
    updateProfile_ :: User -> Profile -> Bool -> CM User -> CM ChatResponse
    updateProfile_ user@User {profile = p@LocalProfile {displayName = n}} p'@Profile {displayName = n', image = img'} shouldUpdateAddressData updateUser
      | p' == fromLocalProfile p = pure $ CRUserProfileNoChange user
      | otherwise = do
          when (n /= n') $ do
            checkValidName n'
            users <- withFastStore' getUsers
            forM_ users $ \User {profile = LocalProfile {displayName}, activeUser, viewPwdHash} ->
              when (displayName == n') . throwChatError $
                if activeUser || isNothing viewPwdHash then CEUserExists n' else CEInvalidDisplayName {displayName = n', validName = ""}
          checkProfileImageSize img'
          checkProfileSize p'
          when shouldUpdateAddressData $ do
            ts <- liftIO getCurrentTime
            setMyAddressData' (user :: User) {profile = updatedUserProfile user p' ts}
          -- read contacts before user update to correctly merge preferences
          contacts <- withFastStore' $ \db -> getUserContacts db cxt user
          user'@User {userId = updatedUserId} <- updateUser
          asks currentUser >>= atomically . (`modifyTVar'` \case Just User {userId = activeUserId} | activeUserId == updatedUserId -> Just user'; u -> u)
          withChatLock "updateProfile" $ do
            summary <- sendUpdateToContacts user' contacts
            pure $ CRUserProfileUpdated user' (fromLocalProfile p) p' summary
      where
        setMyAddressData' :: User -> CM ()
        setMyAddressData' user' =
          withFastStore' (\db -> runExceptT $ getUserAddress db user) >>= \case
            Right ucl@UserContactLink {shortLinkDataSet, connLinkContact = CCLink {connFullLink = CRContactUri _ e2e}}
              | shortLinkDataSet ->
                  let pqInitKeys = (\(_, E2ERatchetParamsUri _ _ _ pq) -> if isJust pq then IKUsePQ else IKPQOn) <$> e2e
                   in void $ setMyAddressData False pqInitKeys user' ucl
            _ -> pure ()
        sendUpdateToContacts :: User -> [Contact] -> CM UserProfileUpdateSummary
        sendUpdateToContacts user' contacts = do
          let changedCts_ = L.nonEmpty $ foldr addChangedProfileContact [] contacts
          case changedCts_ of
            Nothing -> pure $ UserProfileUpdateSummary 0 0 []
            Just changedCts -> do
              presHeaders <- if presentsUserBadge user' then connsPresHeaders $ map (\ChangedProfileContact {conn} -> conn) $ L.toList changedCts else pure M.empty
              idsEvts <- mapM (ctSndEvent presHeaders) changedCts
              msgReqs_ <- lift $ L.zipWith ctMsgReq changedCts <$> createSndMessages idsEvts
              (errs, cts) <- partitionEithers . L.toList . L.zipWith (second . const) changedCts <$> deliverMessagesB msgReqs_
              unless (null errs) $ toView $ CEvtChatErrors errs
              let changedCts' = filter (\ChangedProfileContact {ct, ct'} -> directOrUsed ct' && mergedPreferences ct' /= mergedPreferences ct) cts
              lift $ createContactsSndFeatureItems user' changedCts'
              pure
                UserProfileUpdateSummary
                  { updateSuccesses = length cts,
                    updateFailures = length errs,
                    changedContacts = map (\ChangedProfileContact {ct'} -> ct') changedCts'
                  }
          where
            -- [incognito] filter out contacts with whom user has incognito connections
            addChangedProfileContact :: Contact -> [ChangedProfileContact] -> [ChangedProfileContact]
            addChangedProfileContact ct changedCts = case contactSendConn_ ct' of
              Right conn
                | not (connIncognito conn) && mergedProfile' /= mergedProfile ->
                    ChangedProfileContact ct ct' mergedProfile' conn : changedCts
              _ -> changedCts
              where
                mergedProfile = userProfileDirect user Nothing (Just ct) False
                ct' = updateMergedPreferences user' ct
                mergedProfile' = userProfileDirect user' Nothing (Just ct') False
            -- non-incognito (filtered above), so the user's badge is presented; a profile update keeps the badge instead of clearing it
            ctSndEvent :: Map ConnId ProofPresHeader -> ChangedProfileContact -> CM (ConnOrGroupId, Maybe MsgSigning, ChatMsgEvent 'Json)
            ctSndEvent presHeaders ChangedProfileContact {mergedProfile', conn = conn@Connection {connId}} = do
              p'' <- presentUserBadge user' Nothing (M.lookup (aConnId conn) presHeaders) mergedProfile'
              pure (ConnectionId connId, Nothing, XInfo p'' Nothing)
            ctMsgReq :: ChangedProfileContact -> Either ChatError SndMessage -> Either ChatError ChatMsgReq
            ctMsgReq ChangedProfileContact {conn} =
              fmap $ \SndMessage {msgId, msgBody} ->
                (conn, MsgFlags {notification = hasNotification XInfo_}, (vrValue msgBody, [msgId]))
    setMyAddressData :: Bool -> Maybe InitialKeys -> User -> UserContactLink -> CM UserContactLink
    setMyAddressData rotateKeys pqInitKeys user@User {userChatRelay} ucl@UserContactLink {userContactLinkId, connLinkContact = CCLink connFullLink sLnk_, addressSettings} = do
      conn <- withFastStore $ \db -> getUserAddressConnection db cxt user
      let getPresHeader = Just . linkPresHeader <$> maybe (withAgent $ \a -> prepareConnShortLink a (aConnId conn) Nothing) pure sLnk_
      shortLinkProfile <- presentUserBadgeWith user Nothing getPresHeader (userProfileDirect user Nothing Nothing True)
      -- TODO [short links] do not save address to server if data did not change, spinners, error handling
      let userData
            | isTrue userChatRelay = relayShortLinkData shortLinkProfile
            | otherwise = contactShortLinkData shortLinkProfile $ Just addressSettings
          userLinkData = UserContactLinkData UserContactData {direct = True, owners = [], relays = [], userData, ratchetKeys = Nothing}
      -- TODO [address DR] remove parameter and switch to (Just IKUsePQ) after rotateKeys
      sLnk <- shortenShortLink' =<< withAgent (\a -> setConnShortLink a nm (aConnId conn) SCMContact userLinkData Nothing rotateKeys pqInitKeys)
      withFastStore' $ \db -> setUserContactLinkShortLink db userContactLinkId sLnk
      let autoAccept' = (\aa -> aa {acceptIncognito = False}) <$> autoAccept addressSettings
          ucl' = (ucl :: UserContactLink) {connLinkContact = CCLink connFullLink (Just sLnk), shortLinkDataSet = True, shortLinkLargeDataSet = BoolDef True, addressSettings = addressSettings {autoAccept = autoAccept'}}
      pure ucl'
    updateContactPrefs :: User -> Contact -> Preferences -> CM ChatResponse
    updateContactPrefs _ ct@Contact {activeConn = Nothing} _ = throwChatError $ CEContactNotActive ct
    updateContactPrefs user@User {userId} ct@Contact {activeConn = Just conn@Connection {customUserProfileId}, userPreferences = contactUserPrefs} contactUserPrefs'
      | contactUserPrefs == contactUserPrefs' = pure $ CRContactPrefsUpdated user ct ct
      | otherwise = do
          assertDirectAllowed user MDSnd ct XInfo_
          ct' <- withStore' $ \db -> updateContactUserPreferences db user ct contactUserPrefs'
          incognitoProfile <- forM customUserProfileId $ \profileId -> withStore $ \db -> getProfileById db userId profileId
          let mergedProfile = userProfileDirect user (fromLocalProfile <$> incognitoProfile) (Just ct) False
              mergedProfile' = userProfileDirect user (fromLocalProfile <$> incognitoProfile) (Just ct') False
          when (mergedProfile' /= mergedProfile) $
            withContactLock "updateContactPrefs" (contactId' ct) $ do
              p <- presentUserBadgeWith user incognitoProfile (connPresHeader conn) mergedProfile'
              void (sendDirectContactMessage user ct' $ XInfo p Nothing) `catchAllErrors` eToView
              lift . when (directOrUsed ct') $ createSndFeatureItems user ct ct'
          pure $ CRContactPrefsUpdated user ct ct'
    runUpdateGroupProfile :: User -> GroupInfoKeys -> GroupProfile -> Bool -> CM ChatResponse
    runUpdateGroupProfile user (GIK gInfo@GroupInfo {businessChat, groupProfile = p@GroupProfile {displayName = n}} gks) p'@GroupProfile {displayName = n', image = img', memberAdmission = ma'} domainVerified = do
      assertUserGroupRole gInfo GROwner
      when (n /= n') $ checkValidName n'
      checkProfileImageSize img'
      checkGroupProfileSize p'
      when (useRelays' gInfo && isJust (ma' >>= review)) $ throwCmdError "Admission review is not supported in channels"
      -- updateGroupProfile clears domain verification; re-set it when the caller already re-resolved the name
      (gInfo', moved) <- withStore $ \db -> do
        g <- updateGroupProfile db user gInfo p'
        if domainVerified
          then liftIO $ do
            g' <- setGroupDomainVerified db user g True
            (g',) <$> setOtherNameChatsMoved db user (GroupChat g' Nothing)
          else pure (g, ([], []))
      nameMovedToView user moved
      msg <- case businessChat of
        Just BusinessChatInfo {businessId} -> do
          ms <- withStore' $ \db -> getGroupMembers db cxt user gInfo'
          let (newMs, oldMs) = partition (\m -> maxVersion (memberChatVRange m) >= businessChatPrefsVersion) ms
          -- this is a fallback to send the members with the old version correct profile of the business when preferences change
          unless (null oldMs) $ do
            GroupMember {memberProfile = LocalProfile {displayName, fullName, shortDescr, image}} <-
              withStore $ \db -> getGroupMemberByMemberId db cxt user gInfo' businessId
            let p'' = p' {displayName, fullName, shortDescr, image} :: GroupProfile
                recipients = filter memberCurrentOrPending oldMs
            void $ sendGroupMessage user (GIK gInfo' gks) Nothing recipients False (XGrpInfo p'')
          let ps' = fromMaybe defaultBusinessGroupPrefs $ groupPreferences p'
              recipients = filter memberCurrentOrPending newMs
          sendGroupMessage user (GIK gInfo' gks) Nothing recipients False $ XGrpPrefs ps'
        Nothing -> do
          void $ setGroupLinkData' nm user (GIK gInfo' gks)
          recipients <- getRecipients
          sendGroupMessage user (GIK gInfo' gks) Nothing recipients False (XGrpInfo p')
          where
            getRecipients
              | useRelays' gInfo' = withFastStore' $ \db -> getGroupRelayMembers db cxt user gInfo'
              | otherwise = do
                  ms <- withFastStore' $ \db -> getGroupMembers db cxt user gInfo'
                  pure $ filter memberCurrentOrPending ms
      let cd = CDGroupSnd gInfo' Nothing
      unless (sameGroupProfileInfo p p') $ do
        ci <- saveSndChatItem user cd msg (CISndGroupEvent $ SGEGroupUpdated p')
        toView $ CEvtNewChatItems user [AChatItem SCTGroup SMDSnd (GroupChat gInfo' Nothing) ci]
      createGroupFeatureChangedItems user cd CISndGroupFeature gInfo gInfo'
      pure $ CRGroupUpdated user gInfo gInfo' Nothing ((\SndMessage {signedMsg_} -> isJust signedMsg_) msg)
    checkValidName :: GroupName -> CM ()
    checkValidName displayName = do
      when (T.null displayName) $ throwChatError CEInvalidDisplayName {displayName, validName = ""}
      let validName = T.pack $ mkValidName $ T.unpack displayName
      when (displayName /= validName) $ throwChatError CEInvalidDisplayName {displayName, validName}
    assertUserGroupRole :: GroupInfo -> GroupMemberRole -> CM ()
    assertUserGroupRole g@GroupInfo {membership} requiredRole = do
      when (memberRole' membership < requiredRole) $ throwChatError $ CEGroupUserRole g requiredRole
      when (memberStatus membership == GSMemInvited) $ throwChatError (CEGroupNotJoined g)
      when (memberRemoved membership) $ throwChatError CEGroupMemberUserRemoved
      unless (memberActive membership) $ throwChatError CEGroupMemberNotActive
    delGroupChatItemsForMembers :: User -> GroupInfoKeys -> Maybe GroupChatScopeInfo -> [GroupMember] -> [CChatItem 'CTGroup] -> CM [ChatItemDeletion]
    delGroupChatItemsForMembers user g@(GIK gInfo _) chatScopeInfo ms items = do
      assertDeletable gInfo items
      assertUserGroupRole gInfo GRModerator
      let msgMemIds = itemsMsgMemIds gInfo items
          -- moderation deletes always sign (attributable; avoids the catch-up-moderator divergence)
          signedEvents = L.nonEmpty $ map (\(msgId, memId) -> let evt = XMsgDel msgId memId (toMsgScope gInfo <$> chatScopeInfo) False in (groupMsgSigning True g evt, evt)) msgMemIds
      mapM_ (sendGroupSignedMessages_ gInfo ms) signedEvents
      delGroupChatItems user gInfo chatScopeInfo items True
      where
        assertDeletable :: GroupInfo -> [CChatItem 'CTGroup] -> CM ()
        assertDeletable GroupInfo {membership} items' =
          unless (all itemDeletable items') $ throwChatError CEInvalidChatItemDelete
          where
            itemDeletable :: CChatItem 'CTGroup -> Bool
            itemDeletable (CChatItem _ ChatItem {chatDir, meta = CIMeta {itemSharedMsgId}}) =
              case chatDir of
                CIGroupRcv GroupMember {memberRole} -> memberRole' membership >= memberRole && isJust itemSharedMsgId
                CIGroupSnd -> isJust itemSharedMsgId
                CIChannelRcv -> memberRole' membership == GROwner && isJust itemSharedMsgId
        itemsMsgMemIds :: GroupInfo -> [CChatItem 'CTGroup] -> [(SharedMsgId, Maybe MemberId)]
        itemsMsgMemIds GroupInfo {membership = GroupMember {memberId = membershipMemId}} = mapMaybe itemMsgMemIds
          where
            itemMsgMemIds :: CChatItem 'CTGroup -> Maybe (SharedMsgId, Maybe MemberId)
            itemMsgMemIds (CChatItem _ ChatItem {chatDir, meta = CIMeta {itemSharedMsgId}}) =
              join <$> forM itemSharedMsgId $ \msgId -> Just $ case chatDir of
                CIGroupRcv GroupMember {memberId} -> (msgId, Just memberId)
                CIGroupSnd -> (msgId, Just membershipMemId)
                CIChannelRcv -> (msgId, Nothing)

    delGroupChatItems :: User -> GroupInfo -> Maybe GroupChatScopeInfo -> [CChatItem 'CTGroup] -> Bool -> CM [ChatItemDeletion]
    delGroupChatItems user gInfo@GroupInfo {membership} chatScopeInfo items moderation = do
      deletedTs <- liftIO getCurrentTime
      when moderation $ do
        ciIds <- concat <$> withStore' (\db -> forM items $ \(CChatItem _ ci) -> markMessageReportsDeleted db user gInfo ci membership deletedTs)
        unless (null ciIds) $ toView $ CEvtGroupChatItemsDeleted user gInfo ciIds True (Just membership)
      let m = if moderation then Just membership else Nothing
      if groupFeatureUserAllowed SGFFullDelete gInfo
        then deleteGroupCIs user gInfo chatScopeInfo items m deletedTs
        else markGroupCIsDeleted user gInfo chatScopeInfo items m deletedTs
    updateGroupProfileByName :: GroupName -> (GroupProfile -> GroupProfile) -> CM ChatResponse
    updateGroupProfileByName = updateGroupProfileByName_ Nothing
    updateGroupProfileByName_ :: Maybe GroupFeature -> GroupName -> (GroupProfile -> GroupProfile) -> CM ChatResponse
    updateGroupProfileByName_ feature_ gName update = withUser $ \user -> do
      gInfo@(GIK g@GroupInfo {groupProfile = p} _) <- withStore $ \db ->
        getGroupIdByName db user gName >>= getGroupInfoKeys db cxt user
      forM_ feature_ $ \feature -> do
        let channel = useRelays' g
            applicable = if channel then groupFeatureInChannel feature else groupFeatureInRegularGroup feature
        unless applicable $
          throwCmdError $ T.unpack (groupFeatureNameText feature) <> " is not available in " <> (if channel then "channels" else "groups")
      runUpdateGroupProfile user gInfo (update p) False
    withCurrentCall :: ContactId -> (User -> Contact -> Call -> CM (Maybe Call)) -> CM ChatResponse
    withCurrentCall ctId action = do
      (user, ct) <- withStore $ \db -> do
        user <- getUserByContactId db ctId
        (user,) <$> getContact db cxt user ctId
      calls <- asks currentCalls
      withContactLock "currentCall" ctId $
        atomically (TM.lookup ctId calls) >>= \case
          Nothing -> throwChatError CENoCurrentCall
          Just call@Call {contactId}
            | ctId == contactId -> do
                call_ <- action user ct call
                case call_ of
                  Just call' -> do
                    unless (isRcvInvitation call') $ withStore' $ \db -> deleteCalls db user ctId
                    atomically $ TM.insert ctId call' calls
                  _ -> do
                    withStore' $ \db -> deleteCalls db user ctId
                    atomically $ TM.delete ctId calls
                ok user
            | otherwise -> throwChatError $ CECallContact contactId
    withServerProtocol :: ProtocolTypeI p => SProtocolType p -> (UserProtocol p => CM a) -> CM a
    withServerProtocol p action = case userProtocol p of
      Just Dict -> action
      _ -> throwChatError $ CEServerProtocol $ AProtocolType p
    validateAllUsersServers :: UserServersClass u => Int64 -> [u] -> CM ([UserServersError], [UserServersWarning])
    validateAllUsersServers currUserId userServers = withFastStore $ \db -> do
      users' <- filter (\User {userId} -> userId /= currUserId) <$> liftIO (getUsers db)
      others <- mapM (getUserOperatorServers db) users'
      pure $ validateUserServers userServers others
      where
        getUserOperatorServers :: DB.Connection -> User -> ExceptT StoreError IO (User, [UserOperatorServers])
        getUserOperatorServers db user = do
          uss <- liftIO . groupByOperator =<< getUserServers db user
          pure (user, map updatedUserSrvs uss)
        updatedUserSrvs uss = uss {operator = updatedOp <$> operator' uss} :: UserOperatorServers
        updatedOp op = fromMaybe op $ find matchingOp $ mapMaybe operator' userServers
          where
            matchingOp op' = operatorId op' == operatorId op
    forwardFile :: ChatName -> FileTransferId -> (ChatName -> CryptoFile -> ChatCommand) -> CM ChatResponse
    forwardFile chatName fileId sendCommand = withUser $ \user -> do
      withStore (\db -> getFileTransfer db user fileId) >>= \case
        FTRcv RcvFileTransfer {fileStatus = RFSComplete filePath, cryptoArgs} -> forward filePath cryptoArgs
        FTSnd {fileTransferMeta = FileTransferMeta {filePath, xftpSndFile}} -> forward filePath $ xftpSndFile >>= \XFTPSndFile {cryptoArgs} -> cryptoArgs
        _ -> throwChatError CEFileNotReceived {fileId}
      where
        forward path cfArgs = processChatCommand cxt nm $ sendCommand chatName $ CryptoFile path cfArgs
    getGroupAndMemberId :: User -> GroupName -> ContactName -> CM (GroupId, GroupMemberId)
    getGroupAndMemberId user gName groupMemberName =
      withStore $ \db -> do
        groupId <- getGroupIdByName db user gName
        groupMemberId <- getGroupMemberIdByName db user groupId groupMemberName
        pure (groupId, groupMemberId)
    newGroup :: User -> IncognitoEnabled -> GroupProfile -> MemberId -> GroupKeys -> Maybe Int64 -> CM GroupInfo
    newGroup user incognito gProfile@GroupProfile {displayName, image, memberAdmission, publicGroup} memberId groupKeys publicMemberCount_ = do
      checkValidName displayName
      checkProfileImageSize image
      checkGroupProfileSize gProfile
      when (isPublicGroup groupKeys && isJust (memberAdmission >>= review)) $ throwCmdError "Admission review is not supported in channels"
      when (not (isPublicGroup groupKeys) && isJust publicGroup) $ throwCmdError "publicGroup is not allowed in groups"
      -- [incognito] generate incognito profile for group membership
      incognitoProfile <- if incognito then Just <$> liftIO (generateIncognitoProfile user) else pure Nothing
      withFastStore $ \db -> createNewGroup db cxt user gProfile incognitoProfile memberId groupKeys publicMemberCount_
    createNewGroupItems :: User -> GroupInfo -> CM ()
    createNewGroupItems user gInfo = do
      let cd = CDGroupSnd gInfo Nothing
      createInternalChatItem user cd CIChatBanner (Just epochStart)
      createInternalChatItem user cd (CISndGroupE2EEInfo $ e2eInfoGroup gInfo) Nothing
      createGroupFeatureItems user cd CISndGroupFeature gInfo
    sendGrpInvitation :: User -> Contact -> GroupInfoKeys -> GroupMember -> ConnReqInvitation -> CM ()
    sendGrpInvitation user ct@Contact {contactId, localDisplayName} (GIK gInfo@GroupInfo {groupId, groupProfile, membership, businessChat} gks) m@GroupMember {groupMemberId, memberId, memberRole = memRole} cReq = do
      let currentMemCount = fromIntegral $ currentMembers $ groupSummary gInfo
          GroupMember {memberRole = userRole, memberId = userMemberId} = membership
          groupInv =
            GroupInvitation
              { fromMember = MemberIdRole userMemberId userRole,
                fromMemberKey = Just $ groupMemberKey gks,
                invitedMember = MemberIdRole memberId memRole,
                connRequest = cReq,
                groupProfile,
                business = businessChat,
                groupLinkId = Nothing,
                groupSize = Just currentMemCount
              }
      (msg, _) <- sendDirectContactMessage user ct $ XGrpInv groupInv
      let content = CISndGroupInvitation (CIGroupInvitation {groupId, groupMemberId, localDisplayName, groupProfile, status = CIGISPending}) memRole
      timed_ <- contactCITimed ct
      ci <- saveSndChatItem' user (CDDirectSnd ct) msg content Nothing Nothing Nothing timed_ False
      toView $ CEvtNewChatItems user [AChatItem SCTDirect SMDSnd (DirectChat ct) ci]
      forM_ (timed_ >>= timedDeleteAt') $
        startProximateTimedItemThread user (ChatRef CTDirect contactId Nothing, chatItemId' ci)
    sendGrpInvitationViaGroup :: User -> GroupInfo -> GroupMember -> Connection -> GroupInfoKeys -> GroupMember -> ConnReqInvitation -> CM ()
    sendGrpInvitationViaGroup user viaGInfo GroupMember {localDisplayName} mConn (GIK gInfo@GroupInfo {groupId, groupProfile, membership, businessChat} gks) GroupMember {groupMemberId, memberId, memberRole = memRole} cReq = do
      let currentMemCount = fromIntegral $ currentMembers $ groupSummary gInfo
          GroupMember {memberRole = userRole, memberId = userMemberId} = membership
          groupInv =
            GroupInvitation
              { fromMember = MemberIdRole userMemberId userRole,
                fromMemberKey = Just $ groupMemberKey gks,
                invitedMember = MemberIdRole memberId memRole,
                connRequest = cReq,
                groupProfile,
                business = businessChat,
                groupLinkId = Nothing,
                groupSize = Just currentMemCount
              }
      (msg, _, _) <- sendDirectMemberMessage mConn (XGrpInv groupInv) (groupId' viaGInfo)
      let content = CISndGroupInvitation (CIGroupInvitation {groupId, groupMemberId, localDisplayName, groupProfile, status = CIGISPending}) memRole
      ci <- saveSndChatItem user (CDGroupSnd viaGInfo Nothing) msg content
      toView $ CEvtNewChatItems user [AChatItem SCTGroup SMDSnd (GroupChat viaGInfo Nothing) ci]
    addRelays :: User -> GroupInfoKeys -> ShortLinkContact -> [UserChatRelay] -> CM [(UserChatRelay, Either ChatError GroupRelay)]
    addRelays user g@(GIK gInfo@GroupInfo {membership} gks) groupSLink relays =
      mapConcurrently addRelay relays
      where
        addRelay :: UserChatRelay -> CM (UserChatRelay, Either ChatError GroupRelay)
        addRelay relay@UserChatRelay {address} = fmap (relay,) . tryAllErrors $ do
          (_, _, cReq, _) <- getShortLinkConnReq nm user address
          lift (withAgent' (`connRequestAgentVersion` cReq)) >>= \case
            Nothing -> throwChatError CEInvalidConnReq
            Just _ -> do
              let chatV = initialChatVersion
              gVar <- asks random
              subMode <- chatReadVar subscriptionMode
              (connId, _) <- withAgent $ \a -> prepareConnectionToJoin a (aUserId user) True cReq PQSupportOff
              (relayMember, conn, groupRelay) <- withFastStore $ \db -> do
                relayMember <- createRelayForOwner db cxt gVar user gInfo relay
                groupRelay <- createGroupRelayRecord db gInfo relayMember relay
                conn <- createRelayConnection db cxt user (groupMemberId' relayMember) connId ConnPrepared chatV subMode
                pure (relayMember, conn, groupRelay)
              let GroupMember {memberRole = userRole, memberId = userMemberId} = membership
                  GroupMember {memberId = relayMemberId} = relayMember
              membershipProfile <- membershipHandshakeProfile user gInfo
              let relayInv = GroupRelayInvitation {
                    fromMember = MemberIdRole userMemberId userRole,
                    fromMemberProfile = membershipProfile,
                    relayMemberId,
                    groupLink = groupSLink,
                    publicGroupId = (\PublicGroupProfile {publicGroupId = gId} -> gId) <$> publicGroup' gInfo,
                    fromMemberKey = Just $ groupMemberKey gks
                  }
                  msg = XGrpRelayInv relayInv
              dm <- encodeConnInfoSigning PQSupportOff (groupMsgSigning False g msg) msg
              sqSecured <- withAgent $ \a -> joinConnection a nm (aUserId user) (aConnId conn) True cReq dm PQSupportOff subMode
              let newConnStatus = if sqSecured then ConnSndReady else ConnJoined
              withFastStore' $ \db -> do
                void $ updateConnectionStatusFromTo db conn ConnPrepared newConnStatus
                updateRelayStatusFromTo db groupRelay RSNew RSInvited
    privateGetUser :: UserId -> CM User
    privateGetUser userId =
      tryAllErrors (withStore (`getUser` userId)) >>= \case
        Left _ -> throwChatError CEUserUnknown
        Right user -> pure user
    validateUserPassword :: User -> User -> Maybe UserPwd -> CM ()
    validateUserPassword = validateUserPassword_ . Just
    validateUserPassword_ :: Maybe User -> User -> Maybe UserPwd -> CM ()
    validateUserPassword_ user_ User {userId = userId', viewPwdHash} viewPwd_ =
      forM_ viewPwdHash $ \pwdHash ->
        let userId_ = (\User {userId} -> userId) <$> user_
            pwdOk = case viewPwd_ of
              Nothing -> userId_ == Just userId'
              Just (UserPwd viewPwd) -> validPassword viewPwd pwdHash
         in unless pwdOk $ throwChatError CEUserUnknown
    validPassword :: Text -> UserPwdHash -> Bool
    validPassword pwd UserPwdHash {hash = B64UrlByteString hash, salt = B64UrlByteString salt} =
      hash == C.sha512Hash (encodeUtf8 pwd <> salt)
    setUserNotifications :: UserId -> Bool -> CM ChatResponse
    setUserNotifications userId' showNtfs = withUser $ \user -> do
      user' <- privateGetUser userId'
      case viewPwdHash user' of
        Just _ -> throwChatError $ CEHiddenUserAlwaysMuted userId'
        _ -> setUserPrivacy user user' {showNtfs}
    setUserPrivacy :: User -> User -> CM ChatResponse
    setUserPrivacy user@User {userId} user'@User {userId = userId'}
      | userId == userId' = do
          asks currentUser >>= atomically . (`writeTVar` Just user')
          withFastStore' (`updateUserPrivacy` user')
          pure $ CRUserPrivacy {user = user', updatedUser = user'}
      | otherwise = do
          withFastStore' (`updateUserPrivacy` user')
          pure $ CRUserPrivacy {user, updatedUser = user'}
    checkDeleteChatUser :: User -> CM ()
    checkDeleteChatUser user@User {userId} = do
      users <- withFastStore' getUsers
      let otherVisible = filter (\User {userId = userId', viewPwdHash} -> userId /= userId' && isNothing viewPwdHash) users
      when (activeUser user && length otherVisible > 0) $ throwChatError (CECantDeleteActiveUser userId)
    deleteChatUser :: User -> Bool -> CM ChatResponse
    deleteChatUser user delSMPQueues = do
      filesInfo <- withFastStore' (`getUserFileInfo` user)
      deleteCIFiles user filesInfo
      withAgent (\a -> deleteUser a (aUserId user) delSMPQueues)
        `catchAllErrors` \case
          e@(ChatErrorAgent NO_USER _ _) -> eToView e
          e -> throwError e
      withFastStore' (`deleteUserRecord` user)
      when (activeUser user) $ chatWriteVar currentUser Nothing
      ok_
    updateChatSettings :: ChatName -> (ChatSettings -> ChatSettings) -> CM ChatResponse
    updateChatSettings (ChatName cType name) updateSettings = withUser $ \user -> do
      (chatId, chatSettings) <- case cType of
        CTDirect -> withFastStore $ \db -> do
          ctId <- getContactIdByName db user name
          Contact {chatSettings} <- getContact db cxt user ctId
          pure (ctId, chatSettings)
        CTGroup ->
          withFastStore $ \db -> do
            gId <- getGroupIdByName db user name
            GroupInfo {chatSettings} <- getGroupInfo db cxt user gId
            pure (gId, chatSettings)
        _ -> throwCmdError "not supported"
      processChatCommand cxt nm $ APISetChatSettings (ChatRef cType chatId Nothing) $ updateSettings chatSettings
    connectPlan :: User -> AConnectTarget -> PlanResolveMode -> Maybe LinkOwnerSig -> Maybe (Either ChatError NameRecord) -> CM (ACreatedConnLink, Maybe SimplexNameInfo, Maybe SimplexNameInfo, ConnectionPlan)
    connectPlan user (ACTarget SCMInvitation (CTInv cLink)) _ sig_ _ = case cLink of
      CLFull cReq -> invitationReqAndPlan cReq Nothing Nothing Nothing
      CLShort l -> do
        let l' = serverShortLink l
        knownLinkPlans l' >>= \case
          Just (createdLink, p) -> pure (createdLink, Nothing, Nothing, p)
          Nothing -> do
            (FixedLinkData {rootKey}, _, cReq, sLinkData_) <- getShortLinkConnReq nm user l'
            contactSLinkData_ <- mapM (linkDataBadge $ linkPresHeader l') $ shortLinkContactData =<< sLinkData_
            let ov = verifyLinkOwner rootKey [] l sig_
            invitationReqAndPlan cReq (Just l') contactSLinkData_ ov
      where
        knownLinkPlans l' = withFastStore $ \db -> do
          let inv cReq = ACCL SCMInvitation $ CCLink cReq (Just l')
          liftIO (getConnectionEntityViaShortLink db cxt user l') >>= \case
            Just (cReq, ent) -> pure $ Just (inv cReq, invitationEntityPlan Nothing Nothing ent)
            -- deleted contact is returned as known, as invitation link cannot be re-used too connect anyway
            Nothing -> bimap inv (CPInvitationLink . ILPKnown) <$$> getContactViaShortLinkToConnect db cxt user l'
        invitationReqAndPlan cReq sLnk_ cld ov = do
          plan <- invitationRequestPlan user cReq cld ov `catchAllErrors` (pure . CPError)
          pure (ACCL SCMInvitation (CCLink cReq sLnk_), Nothing, Nothing,  plan)
    connectPlan user (ACTarget SCMContact ct) resolveMode sig_ nameRec = case ct of
      CTDomain d
        -- local search only: look up #d then @d in the store, without online name resolution
        | resolveMode == PRMNever -> connectPlanNoName $ ChatError CENotResolvedLocally
        | otherwise ->
            tryAllErrors (resolveConnectableName user nm d) >>= \case
              Right nr
                | isJust (firstNameLink CCTChannel (nrSimplexChannel nr)) ->
                    (addOther nr <$> connectPlanName NTPublicGroup (Right nr)) `catchAllErrors` \e ->
                      (addOther nr <$> connectPlanName NTContact (Right nr) `catchAllErrors` \_ -> throwError e)
                | isJust (firstNameLink CCTContact (nrSimplexContact nr)) ->
                    addOther nr <$> connectPlanName NTContact (Right nr)
                | otherwise -> connectPlanNoName $ ChatError $ CESimplexDomainNotReady d SDENoValidLink
              Left e -> connectPlanNoName e
        where
          connectPlanName nameType nr_ = connectPlan user connTarget resolveMode sig_ (Just nr_)
            where
              connTarget = ACTarget SCMContact $ CTShortContact $ CTName $ SimplexNameInfo nameType d
          connectPlanNoName e =
            connectPlanName NTPublicGroup (Left e) `catchAllErrors` \e' ->
              (connectPlanName NTContact (Left e) `catchAllErrors` \_ -> throwError e')
          -- the same domain can resolve to both an @ name (contact or business) and a # channel;
          -- keyed off the resolved name's type, so a contact name returning a business group still offers the channel
          addOther nr (l, planName, _, p) = (l, planName, otherName, p)
            where
              otherName = case planName of
                Just (SimplexNameInfo NTContact _) | isJust (firstNameLink CCTChannel (nrSimplexChannel nr)) -> Just $ SimplexNameInfo NTPublicGroup d
                Just (SimplexNameInfo NTPublicGroup _) | isJust (firstNameLink CCTContact (nrSimplexContact nr)) -> Just $ SimplexNameInfo NTContact d
                _ -> Nothing
      CTFullContact cReq -> do
        plan <- contactOrGroupRequestPlan user cReq `catchAllErrors` (pure . CPError)
        pure (ACCL SCMContact $ CCLink cReq Nothing, Nothing, Nothing, plan)
      CTShortContact nl ->
        (\(l, p) -> (l, simplexName_, Nothing, p)) <$> case ctType of
          CCTContact ->
            knownLinkPlans >>= \case
              Just r -> knownNamePlan r contactLinkPlan
              Nothing -> do
                when (resolveMode == PRMNever) $ throwChatError CENotResolvedLocally
                l' <- resolveSLink
                ownNamePlan ownLinkPlan l' >>= maybe (contactLinkPlan Nothing l') pure
            where
              ownLinkPlan db t = fmap (\UserContactLink {connLinkContact} -> (ACCL SCMContact connLinkContact, CPContactAddress CAPOwnLink Nothing)) <$> getUserContactLinkViaTarget db user t
              contactLinkPlan knownChat_ l' = do
                (FixedLinkData {rootKey}, cData, cReq, sLinkData_) <- getShortLinkConnReq nm user l'
                let presHeader = linkPresHeader l'
                contactSLinkData_ <- mapM (linkDataBadge presHeader) $ shortLinkContactData =<< sLinkData_
                let linkProfile_ = (\ContactShortLinkData {profile} -> profile) <$> contactSLinkData_
                    linkDomain_ = linkProfile_ >>= \Profile {contactDomain} -> claimDomain <$> contactDomain
                    planDomain = case nl of CTName ni -> Just (nameDomain ni); _ -> Nothing
                    refreshContact ct' = case (planDomain, linkProfile_) of
                      (Just _, Just p) -> updateContactFromLinkData user ct' presHeader p
                      _ -> pure (ct', ([], []))
                    knownMoved moved = NCMoved . movedChat moved <$> knownChat_
                forM_ planDomain $ \nameDomain ->
                  unless (linkDomain_ == Just nameDomain) $ throwChatError $ CESimplexDomainNotReady nameDomain SDEUnknownDomain
                withFastStore' (\db -> getContactWithoutConnViaShortAddress db cxt user l') >>= \case
                  Just ct' | not (contactDeleted ct') -> do
                    (ct'', moved) <- refreshContact ct'
                    pure (con l' cReq, CPContactAddress (CAPContactViaAddress ct'') (knownMoved moved))
                  _ -> do
                    let ContactLinkData _ UserContactData {owners} = cData
                        ov = verifyLinkOwner rootKey owners l' sig_
                    plan <- setNameChange (NCMoved <$> knownChat_) <$> contactRequestPlan user cReq contactSLinkData_ ov
                    case plan of
                      CPContactAddress (CAPKnown ct') _ -> do
                        (ct'', moved) <- refreshContact ct'
                        pure (con l' cReq, CPContactAddress (CAPKnown ct'') (knownMoved moved))
                      CPContactAddress (CAPContactViaAddress ct') _ -> do
                        (ct'', moved) <- refreshContact ct'
                        pure (con l' cReq, CPContactAddress (CAPContactViaAddress ct'') (knownMoved moved))
                      CPGroupLink (GLPKnown g@GroupInfo {businessChat = Just _} u o os) _ | Just d <- planDomain -> do
                        (g', moved) <- withFastStore' $ \db -> do
                          g' <- setPreparedGroupDomain db user g d
                          (g',) <$> setOtherNameChatsMoved db user (GroupChat g' Nothing)
                        nameMovedToView user moved
                        pure (con l' cReq, CPGroupLink (GLPKnown g' u o os) (knownMoved moved))
                      _ -> pure (con l' cReq, plan)
              knownLinkPlans :: CM (Maybe (ACreatedConnLink, ConnectionPlan))
              knownLinkPlans = withFastStore $ \db ->
                liftIO (ownLinkPlan db nl') >>= \case
                  r@Just {} -> pure r
                  Nothing ->
                    getContactToConnect db cxt user nl' >>= \case
                      Just (ccl, ct') -> pure $ if contactDeleted ct' then Nothing else Just (ACCL SCMContact ccl, CPContactAddress (CAPKnown ct') Nothing)
                      Nothing -> (gPlan =<<) <$> getGroupToConnect db cxt user nl'
          CCTGroup -> groupShortLinkPlan
          CCTChannel -> groupShortLinkPlan
          CCTRelay -> throwCmdError "chat relay links are not supported in this version"
        where
          (nl', simplexName_) = case nl of
            CTLink sl -> (CTLink (serverShortLink sl), Nothing)
            CTName ni -> (nl, Just ni)
          ctType = case nl of
            CTLink (CSLContact _ t _ _) -> t
            CTName SimplexNameInfo {nameType = NTContact} -> CCTContact
            CTName SimplexNameInfo {nameType = NTPublicGroup} -> CCTChannel
          resolveSLink = case nl' of
            CTLink l' -> pure l'
            CTName n -> serverShortLink <$> resolveNameLink n
          con l' cReq = ACCL SCMContact $ CCLink cReq (Just l')
          ownNamePlan ownLinkPlan l' = case (nl, nameRec) of
            (CTName _, Nothing) -> withFastStore' $ \db -> ownLinkPlan db (CTLink l')
            _ -> pure Nothing
          gPlan (ccl, g) = if memberRemoved (membership g) then Nothing else Just (ACCL SCMContact ccl, CPGroupLink (GLPKnown g False Nothing (ListDef [])) Nothing)
          groupShortLinkPlan :: CM (ACreatedConnLink, ConnectionPlan)
          groupShortLinkPlan =
            knownLinkPlans >>= \case
              Just (_, CPGroupLink (GLPKnown g _ _ _) _)
                | resolveMode == PRMAllGroups, isNothing simplexName_ -> resolveKnownGroup g
              Just r -> knownNamePlan r groupLinkPlan
              Nothing -> do
                when (resolveMode == PRMNever) $ throwChatError CENotResolvedLocally
                l' <- resolveSLink
                ownNamePlan ownLinkPlan l' >>= maybe (groupLinkPlan Nothing l') pure
            where
              ownLinkPlan db t = fmap (\(ccl, g) -> (ACCL SCMContact ccl, CPGroupLink (GLPOwnLink g) Nothing)) <$> getGroupInfoViaUserTarget db cxt user t
              groupLinkPlan knownChat_ l' = do
                (fd, ContactLinkData _ UserContactData {direct, owners, relays}, cReq, sLinkData_) <- getShortLinkConnReq' nm user l'
                let groupSLinkData_ = shortLinkGroupData =<< sLinkData_
                    planDomain = case nl of CTName ni -> Just (nameDomain ni); _ -> Nothing
                    nc_ = NCMoved <$> knownChat_
                    knownMoved moved = NCMoved . movedChat moved <$> knownChat_
                plan <- if
                  | not direct && unsupportedGroupType groupSLinkData_ -> pure $ CPGroupLink (GLPUpdateRequired groupSLinkData_) nc_
                  | not direct && null relays -> pure $ CPGroupLink (GLPNoRelays groupSLinkData_) nc_
                  | otherwise -> do
                      let FixedLinkData {linkEntityId, rootKey} = fd
                          linkInfo = GroupShortLinkInfo {direct, groupRelays = relays, publicGroupId = B64UrlByteString <$> linkEntityId}
                      let profilePGId = groupSLinkData_ >>= \GroupShortLinkData {groupProfile = GroupProfile {publicGroup}} ->
                            fmap (\PublicGroupProfile {publicGroupId} -> publicGroupId) publicGroup
                      case (B64UrlByteString <$> linkEntityId, profilePGId) of
                        (Just entityId, Just publicGroupId) | entityId == publicGroupId -> pure ()
                        (Nothing, Nothing) -> pure ()
                        _ -> throwChatError CEInvalidConnReq
                      let ov = verifyLinkOwner rootKey owners l' sig_
                          glOwners = map (\OwnerAuth {ownerId, ownerKey} -> GroupLinkOwner {memberId = MemberId ownerId, memberKey = ownerKey}) owners
                      plan0 <- setNameChange nc_ <$> groupJoinRequestPlan user cReq (Just linkInfo) groupSLinkData_ ov glOwners
                      -- a joined channel is found by link but not by name (its domain is not verified locally,
                      -- e.g. an un-upgraded relay dropped the claim); refresh its profile from the fresh link
                      -- data and mark it verified, so the check below passes and future by-name lookups match
                      case (planDomain, plan0, groupSLinkData_) of
                        (Just nameDomain, CPGroupLink (GLPKnown g u o os) _, Just sLinkData) ->
                          (\(g', _, moved) -> CPGroupLink (GLPKnown g' u o os) (knownMoved moved)) <$> updateGroupFromLinkData user g sLinkData (Just nameDomain)
                        _ -> pure plan0
                forM_ planDomain $ \nameDomain ->
                  let domain_ = (\GroupProfile {publicGroup} -> claimDomain <$> (publicGroup >>= publicGroupAccess >>= groupDomainClaim)) =<< case plan of
                        CPGroupLink (GLPOk _ (Just GroupShortLinkData {groupProfile}) _) _ -> Just groupProfile
                        CPGroupLink (GLPKnown GroupInfo {groupProfile} _ _ _) _ -> Just groupProfile
                        CPGroupLink (GLPOwnLink GroupInfo {groupProfile}) _ -> Just groupProfile
                        CPGroupLink (GLPConnectingProhibit (Just GroupInfo {groupProfile})) _ -> Just groupProfile
                        _ -> (\GroupShortLinkData {groupProfile} -> groupProfile) <$> groupSLinkData_
                   in unless (domain_ == Just nameDomain) $ throwChatError $ CESimplexDomainNotReady nameDomain SDEUnknownDomain
                pure (con l' cReq, plan)
              unsupportedGroupType = \case
                Just GroupShortLinkData {groupProfile = GroupProfile {publicGroup = Just PublicGroupProfile {groupType}}} -> groupType /= GTChannel
                _ -> False
              knownLinkPlans :: CM (Maybe (ACreatedConnLink, ConnectionPlan))
              knownLinkPlans = withFastStore $ \db ->
                liftIO (ownLinkPlan db nl') >>= \case
                  r@Just {} -> pure r
                  Nothing -> (gPlan =<<) <$> getGroupToConnect db cxt user nl'
              resolveKnownGroup g = do
                l' <- resolveSLink
                (FixedLinkData {rootKey = rk}, ContactLinkData _ UserContactData {owners}, cReq, sLinkData_) <- getShortLinkConnReq' nm user l'
                let groupSLinkData_ = shortLinkGroupData =<< sLinkData_
                let ov = verifyLinkOwner rk owners l' sig_
                    glOwners = map (\OwnerAuth {ownerId, ownerKey} -> GroupLinkOwner {memberId = MemberId ownerId, memberKey = ownerKey}) owners
                (g', updated, _) <- case groupSLinkData_ of
                  Just sLinkData -> updateGroupFromLinkData user g sLinkData Nothing
                  _ -> pure (g, False, ([], []))
                pure (con l' cReq, CPGroupLink (GLPKnown g' updated ov (ListDef glOwners)) Nothing)
          movedChat :: ([ContactId], [GroupId]) -> AChatInfo -> AChatInfo
          movedChat (ctIds, gIds) (AChatInfo t c) = AChatInfo t $ case c of
            DirectChat ct'@Contact {contactId, profile = p} | contactId `elem` ctIds -> DirectChat ct' {profile = p {contactDomainVerified = Just DVMoved}}
            GroupChat g@GroupInfo {groupId} s | groupId `elem` gIds -> GroupChat g {groupDomainVerified = Just DVMoved} s
            _ -> c
          knownNamePlan :: (ACreatedConnLink, ConnectionPlan) -> (Maybe AChatInfo -> ShortLinkContact -> CM (ACreatedConnLink, ConnectionPlan)) -> CM (ACreatedConnLink, ConnectionPlan)
          knownNamePlan r@(l, plan) linkPlan
            | resolveMode == PRMNever || isNothing simplexName_ = pure r
            | otherwise =
                tryAllErrors resolveSLink >>= \case
                  Right l'
                    | ACCL SCMContact (CCLink _ (Just sl)) <- l, sameShortLinkContact sl l' -> pure r
                    | otherwise -> (knownChatLink <$> linkPlan knownChat_ l') `catchAllErrors` knownPlanOnError
                  Left (ChatError (CESimplexDomainNotReady _ (SDENameWarning w))) | w /= NWNotRegistered -> pure (l, setNameChange (Just $ NCLapsed w) plan)
                  Left e -> knownPlanOnError e
            where
              knownPlanOnError = \case
                e@ChatErrorAgent {agentError} | temporaryOrHostError agentError -> throwError e
                e@ChatErrorStore {} -> throwError e
                e -> r <$ logWarn ("known chat plan used, name lookup error: " <> tshow e)
              knownChat_ = planChat plan
              knownChatLink r'@(_, p) = if isKnownChat p then (l, setNameChange Nothing p) else r'
              isKnownChat p = isJust knownChat_ && refOf (planChat p) == refOf knownChat_
              refOf = (>>= \(AChatInfo _ c) -> chatInfoToRef c)
          setNameChange :: Maybe NameChange -> ConnectionPlan -> ConnectionPlan
          setNameChange nc_ = \case
            CPContactAddress cap _ -> CPContactAddress cap nc_
            CPGroupLink glp _ -> CPGroupLink glp nc_
            p -> p
          planChat :: ConnectionPlan -> Maybe AChatInfo
          planChat = \case
            CPContactAddress cap _ -> AChatInfo SCTDirect . DirectChat <$> case cap of
              CAPKnown ct' -> Just ct'
              CAPContactViaAddress ct' -> Just ct'
              CAPConnectingProhibit ct' -> Just ct'
              _ -> Nothing
            CPGroupLink glp _ -> (\g -> AChatInfo SCTGroup $ GroupChat g Nothing) <$> case glp of
              GLPKnown g _ _ _ -> Just g
              GLPOwnLink g -> Just g
              GLPConnectingProhibit g_ -> g_
              _ -> Nothing
            _ -> Nothing
          -- resolve a name to its first contact/channel short link
          resolveNameLink :: SimplexNameInfo -> CM (ConnShortLink 'CMContact)
          resolveNameLink SimplexNameInfo {nameType, nameDomain} = do
            NameRecord {nrSimplexContact, nrSimplexChannel} <- maybe (resolveConnectableName user nm nameDomain) (ExceptT . pure) nameRec
            let (candidates, ctType') = case nameType of
                  NTContact -> (nrSimplexContact, CCTContact)
                  NTPublicGroup -> (nrSimplexChannel, CCTChannel)
            maybe (throwChatError $ CESimplexDomainNotReady nameDomain SDENoValidLink) pure $ firstNameLink ctType' candidates
    connectWithPlan :: User -> IncognitoEnabled -> ACreatedConnLink -> Maybe SimplexNameInfo -> Maybe SimplexNameInfo -> ConnectionPlan -> CM ChatResponse
    connectWithPlan user@User {userId} incognito ccLink planSimplexName otherSimplexName plan
      | connectionPlanProceed plan = do
          case plan of CPError e -> eToView e; _ -> pure ()
          case plan of
            CPContactAddress (CAPContactViaAddress Contact {contactId}) _ ->
              processChatCommand cxt nm $ APIConnectContactViaAddress userId incognito contactId
            CPContactAddress (CAPOk (Just sld) _) _ | isJust vName -> connectContactViaName sld
            CPGroupLink (GLPOk (Just GroupShortLinkInfo {direct = False}) (Just gld) _) _
              | ACCL SCMContact ccl <- ccLink -> joinChannelViaRelays ccl gld
            _ -> processChatCommand cxt nm $ APIConnect userId incognito $ Just ccLink
      | otherwise = pure $ CRConnectionPlan user ccLink planSimplexName otherSimplexName plan
      where
        vName = StrJSON . nameDomain <$> planSimplexName
        joinChannelViaRelays :: CreatedLinkContact -> GroupShortLinkData -> CM ChatResponse
        joinChannelViaRelays ccl gld = do
          GroupInfo {groupId} <- prepareChannelGroup
          processChatCommand cxt nm APIConnectPreparedGroup {groupId, incognito, ownerContact = Nothing, msgContent_ = Nothing}
            `catchAllErrors` \e -> do
              deletePreparedChannel groupId `catchAllErrors` eToView
              throwError e
          where
            prepareChannelGroup =
              processChatCommand cxt nm (APIPrepareGroup userId ccl False vName gld) >>= \case
                CRNewPreparedChat _ (AChat SCTGroup (Chat (GroupChat gInfo _) _ _)) -> pure gInfo
                _ -> throwChatError $ CEException "joinChannelViaRelays: unexpected response from APIPrepareGroup"
            deletePreparedChannel groupId = do
              gInfo <- withFastStore $ \db -> getGroupInfo db cxt user groupId
              deleteGroupConnections user gInfo False
              withFastStore' $ \db -> deleteGroup db user gInfo
        connectContactViaName :: ContactShortLinkData -> CM ChatResponse
        connectContactViaName sld =
          processChatCommand cxt nm (APIPrepareContact userId ccLink vName sld) >>= \case
            CRNewPreparedChat _ (AChat SCTDirect (Chat (DirectChat Contact {contactId}) _ _)) ->
              processChatCommand cxt nm (APIConnectPreparedContact contactId incognito Nothing)
            _ -> throwChatError $ CEException "connectContactViaName: unexpected response from APIPrepareContact"
    invitationRequestPlan :: User -> ConnReqInvitation -> Maybe ContactShortLinkData -> Maybe OwnerVerification -> CM ConnectionPlan
    invitationRequestPlan user cReq cld ov = do
      maybe (CPInvitationLink (ILPOk cld ov)) (invitationEntityPlan cld ov)
        <$> withFastStore' (\db -> getConnectionEntityByConnReq db cxt user $ invCReqSchemas cReq)
      where
        invCReqSchemas :: ConnReqInvitation -> (ConnReqInvitation, ConnReqInvitation)
        invCReqSchemas (CRInvitationUri crData e2e) =
          ( CRInvitationUri crData {crScheme = SSSimplex} e2e,
            CRInvitationUri crData {crScheme = simplexChat} e2e
          )
    invitationEntityPlan :: Maybe ContactShortLinkData -> Maybe OwnerVerification -> ConnectionEntity -> ConnectionPlan
    invitationEntityPlan cld ov = \case
      RcvDirectMsgConnection Connection {connStatus, contactConnInitiated} ct_ -> case ct_ of
        Just ct
          | contactActive ct -> CPInvitationLink (ILPKnown ct)
          | otherwise -> CPInvitationLink (ILPOk cld ov)
        Nothing
          | connStatus == ConnNew && contactConnInitiated -> CPInvitationLink ILPOwnLink
          | connStatus == ConnPrepared -> CPInvitationLink (ILPOk cld ov)
          | otherwise -> CPInvitationLink (ILPConnecting Nothing)
      _ -> CPError $ ChatError $ CECommandError "found connection entity is not RcvDirectMsgConnection"
    contactOrGroupRequestPlan ::  User -> ConnReqContact -> CM ConnectionPlan
    contactOrGroupRequestPlan user cReq@(CRContactUri ConnReqUriData {crClientData} _) = do
      let groupLinkId = crClientData >>= decodeJSON >>= \(CRDataGroup gli) -> Just gli
      case groupLinkId of
        Nothing -> contactRequestPlan user cReq Nothing Nothing
        Just _ -> groupJoinRequestPlan user cReq Nothing Nothing Nothing []
    contactRequestPlan :: User -> ConnReqContact -> Maybe ContactShortLinkData -> Maybe OwnerVerification -> CM ConnectionPlan
    contactRequestPlan user cReq cld ov = do
      let cReqSchemas = contactCReqSchemas cReq
          cReqHashes = bimap contactCReqHash contactCReqHash cReqSchemas
          plan p = pure $ CPContactAddress p Nothing
      ts <- liftIO getCurrentTime
      withFastStore' (\db -> (,) <$> getUserContactLinkByConnReq db user cReqSchemas <*> getLinkNotice db ts cReqHashes) >>= \case
        (Just _, _) -> plan $ CAPOwnLink
        (Nothing, notice_) -> do
          let okPlan = plan $ maybe (CAPOk cld ov) (`CAPLinkNotice` cld) notice_
          withFastStore' (\db -> getContactConnEntityByConnReqHash db cxt user cReqHashes) >>= \case
            Nothing ->
              withFastStore' (\db -> getContactWithoutConnViaAddress db cxt user cReqSchemas) >>= \case
                Just ct | not (contactDeleted ct) -> plan $ CAPContactViaAddress ct
                _ ->
                  withFastStore' (\db -> getGroupInfoByGroupLinkHash db cxt user cReqHashes)
                    >>= maybe okPlan (\gInfo -> groupPlan gInfo notice_ Nothing Nothing Nothing [])
            Just (RcvDirectMsgConnection Connection {connStatus} Nothing)
              | connStatus == ConnPrepared -> okPlan
              | otherwise -> plan CAPConnectingConfirmReconnect
            Just (RcvDirectMsgConnection _ (Just ct))
              | not (contactReady ct) && contactActive ct -> plan $ CAPConnectingProhibit ct
              | contactDeleted ct -> okPlan
              | otherwise -> plan $ CAPKnown ct
            -- TODO [short links] RcvGroupMsgConnection branch is deprecated? (old group link protocol?)
            Just (RcvGroupMsgConnection _ gInfo _) -> groupPlan gInfo notice_ Nothing Nothing Nothing []
            Just _ -> throwCmdError "found connection entity is not RcvDirectMsgConnection or RcvGroupMsgConnection"
    groupJoinRequestPlan :: User -> ConnReqContact -> Maybe GroupShortLinkInfo -> Maybe GroupShortLinkData -> Maybe OwnerVerification -> [GroupLinkOwner] -> CM ConnectionPlan
    groupJoinRequestPlan user cReq linkInfo gld ov glOwners = do
      let cReqSchemas = contactCReqSchemas cReq
          cReqHashes = bimap contactCReqHash contactCReqHash cReqSchemas
          plan p = pure $ CPGroupLink p Nothing
      ts <- liftIO getCurrentTime
      withFastStore' (\db -> (,) <$> getGroupInfoByUserContactLinkConnReq db cxt user cReqSchemas <*> getLinkNotice db ts cReqHashes) >>= \case
        (Just g, _) -> plan $ GLPOwnLink g
        (Nothing, notice_) -> do
          connEnt_ <- withFastStore' $ \db -> getContactConnEntityByConnReqHash db cxt user cReqHashes
          gInfo_ <- withFastStore' $ \db -> getGroupInfoByGroupLinkHash db cxt user cReqHashes
          case (gInfo_, connEnt_) of
            (Nothing, Nothing) -> plan $ groupOkPlan notice_ linkInfo gld ov
            -- TODO [short links] RcvDirectMsgConnection branches are deprecated? (old group link protocol?)
            (Nothing, Just (RcvDirectMsgConnection _conn Nothing)) -> plan $ GLPConnectingConfirmReconnect
            (Nothing, Just (RcvDirectMsgConnection _ (Just ct)))
              | not (contactReady ct) && contactActive ct -> plan $ GLPConnectingProhibit gInfo_
              | otherwise -> plan $ groupOkPlan notice_ linkInfo gld ov
            (Nothing, Just _) -> throwCmdError "found connection entity is not RcvDirectMsgConnection"
            (Just gInfo, _) -> groupPlan gInfo notice_ linkInfo gld ov glOwners
    groupPlan :: GroupInfo -> Maybe (Maybe UTCTime) -> Maybe GroupShortLinkInfo -> Maybe GroupShortLinkData -> Maybe OwnerVerification -> [GroupLinkOwner] -> CM ConnectionPlan
    groupPlan gInfo@GroupInfo {membership} notice_ linkInfo gld ov glOwners
      | memberStatus membership == GSMemRejected = plan $ GLPKnown gInfo False ov (ListDef glOwners)
      | not (memberActive membership) && not (memberRemoved membership) =
          plan $ GLPConnectingProhibit $ Just gInfo
      | memberActive membership = plan $ GLPKnown gInfo False ov (ListDef glOwners)
      | otherwise = plan $ groupOkPlan notice_ linkInfo gld ov
      where
        plan p = pure $ CPGroupLink p Nothing
    groupOkPlan :: Maybe (Maybe UTCTime) -> Maybe GroupShortLinkInfo -> Maybe GroupShortLinkData -> Maybe OwnerVerification -> GroupLinkPlan
    groupOkPlan notice_ linkInfo gld ov = maybe (GLPOk linkInfo gld ov) GLPLinkNotice notice_
    contactCReqSchemas :: ConnReqContact -> (ConnReqContact, ConnReqContact)
    contactCReqSchemas (CRContactUri crData e2e) =
      ( CRContactUri crData {crScheme = SSSimplex} e2e,
        CRContactUri crData {crScheme = simplexChat} e2e
      )
    contactCReqHashes :: ConnReqContact -> (ConnReqUriHash, ConnReqUriHash)
    contactCReqHashes = bimap contactCReqHash contactCReqHash . contactCReqSchemas
    checkLinkNotice :: ConnReqContact -> CM ()
    checkLinkNotice cReq = do
      ts <- liftIO getCurrentTime
      withFastStore' (\db -> getLinkNotice db ts $ contactCReqHashes cReq)
        >>= mapM_ (throwChatError . CELinkNotice)
    mkLinkOwnerSig :: ConnectionModeI m => C.PrivateKeyEd25519 -> ConnShortLink m -> Maybe MemberId -> (ChatBinding, ByteString) -> LinkOwnerSig
    mkLinkOwnerSig privKey connLink ownerMemberId (cbTag, bindingData) =
      let ownerId = (\MemberId {unMemberId} -> B64UrlByteString unMemberId) <$> ownerMemberId
          cb = encodeChatBinding cbTag bindingData
          ownerSig = C.sign' privKey $ cb <> smpEncode connLink
       in LinkOwnerSig {ownerId, chatBinding = B64UrlByteString cb, ownerSig}
    shareChatBinding :: User -> SendRef -> CM (Maybe (ChatBinding, ByteString))
    shareChatBinding u = \case
      SRDirect contactId -> do
        ct <- withFastStore $ \db -> getContact db cxt u contactId
        forM (contactConn ct) $ \conn ->
          (CBDirect,) . codeAD <$> withAgent (`getConnectionVerifyCodes` aConnId conn)
      SRGroup toGroupId _ asGroup -> do
        GroupInfo {groupProfile = GroupProfile {publicGroup}, membership = m} <- withFastStore $ \db -> getGroupInfo db cxt u toGroupId
        pure $ mkBinding m <$> publicGroup
        where
          mkBinding GroupMember {memberId} PublicGroupProfile {publicGroupId = pgId}
            | asGroup = (CBChannel, smpEncode pgId)
            | otherwise = (CBGroup, smpEncode (pgId, memberId))
    verifyLinkOwner :: ConnectionModeI m => C.PublicKeyEd25519 -> [OwnerAuth] -> ConnShortLink m -> Maybe LinkOwnerSig -> Maybe OwnerVerification
    verifyLinkOwner rootKey owners connLink =
      fmap $ \LinkOwnerSig {ownerId, chatBinding = B64UrlByteString bindingBytes, ownerSig} ->
        let signedData = bindingBytes <> smpEncode connLink
            findOwner (B64UrlByteString oId) = find (\OwnerAuth {ownerId = oId'} -> oId' == oId) owners
         in case maybe (Just rootKey) (fmap ownerKey . findOwner) ownerId of
              Nothing -> OVFailed "unknown owner"
              Just key
                | C.verify' key ownerSig signedData -> OVVerified
                | otherwise -> OVFailed "signature verification failed"
    contactShortLinkData :: Profile -> Maybe AddressSettings -> UserLinkData
    contactShortLinkData p settings =
      let msg = autoReply =<< settings
          business = maybe False businessAddress settings
          layout = settings >>= \AddressSettings {chatLayout} -> chatLayout
          contactData = ContactShortLinkData p msg business layout Nothing
       in encodeShortLinkData contactData
    relayShortLinkData :: Profile -> UserLinkData
    relayShortLinkData Profile {displayName, fullName, shortDescr, image} =
      encodeShortLinkData $ RelayAddressLinkData {relayProfile = RelayProfile {displayName, fullName, shortDescr, image}}
    updatePCCShortLinkData :: PendingContactConnection -> Profile -> CM (Maybe ShortLinkInvitation)
    updatePCCShortLinkData conn@PendingContactConnection {connLinkInv} profile =
      forM (connShortLink' =<< connLinkInv) $ \_ -> do
        let userData = contactShortLinkData profile Nothing
            userLinkData = UserInvLinkData userData
        shortenShortLink' =<< withAgent (\a -> setConnShortLink a nm (aConnId' conn) SCMInvitation userLinkData Nothing False Nothing)
    updateCIGroupInvitationStatus :: User -> GroupInfo -> CIGroupInvitationStatus -> CM ()
    updateCIGroupInvitationStatus user GroupInfo {groupId} newStatus = do
      AChatItem _ _ cInfo ci@ChatItem {content, meta = meta@CIMeta {itemId}} <- withFastStore $ \db -> getChatItemByGroupId db cxt user groupId
      case (cInfo, content) of
        (DirectChat ct@Contact {contactId}, CIRcvGroupInvitation ciGroupInv@CIGroupInvitation {status} memRole)
          | status == CIGISPending -> do
              let aciContent = ACIContent SMDRcv $ CIRcvGroupInvitation (ciGroupInv {status = newStatus} :: CIGroupInvitation) memRole
              timed_ <- contactCITimed ct
              updateDirectChatItemView user ct itemId aciContent False False timed_ Nothing
              forM_ (timed_ >>= timedDeleteAt') $
                startProximateTimedItemThread user (ChatRef CTDirect contactId Nothing, itemId)
        (GroupChat g _, CIRcvGroupInvitation ciGroupInv@CIGroupInvitation {status} memRole)
          | status == CIGISPending -> do
              let content' = CIRcvGroupInvitation (ciGroupInv {status = newStatus} :: CIGroupInvitation) memRole
              timed_ <- sndGroupCITimed False g Nothing
              ci' <- withFastStore' $ \db -> updateGroupChatItem db user (groupId' g) ci {meta = meta {itemTimed = timed_}} content' False False Nothing
              toView $ CEvtChatItemUpdated user (AChatItemUpdate SCTGroup SMDRcv cInfo ci' ci)
              forM_ (timed_ >>= timedDeleteAt') $
                startProximateTimedItemThread user (ChatRef CTGroup (groupId' g) Nothing, itemId)
        _ -> pure () -- prohibited
    assertAllowedContent :: MsgContent -> CM ()
    assertAllowedContent = \case
      MCReport {} -> throwCmdError "sending reports via this API is not supported"
      _ -> pure ()
    assertAllowedContent' :: ComposedMessage -> CM ()
    assertAllowedContent' ComposedMessage {msgContent} = assertAllowedContent msgContent
    assertNoMentions :: ComposedMessage -> CM ()
    assertNoMentions ComposedMessage {mentions}
      | null mentions = pure ()
      | otherwise = throwCmdError "mentions are not supported in this chat"
    sendContactContentMessages :: User -> ContactId -> Bool -> Maybe Int -> NonEmpty ComposedMessageReq -> CM ChatResponse
    sendContactContentMessages user contactId live itemTTL cmrs = do
      assertMultiSendable live cmrs
      ct <- withFastStore $ \db -> getContact db cxt user contactId
      assertDirectAllowed user MDSnd ct XMsgNew_
      assertVoiceAllowed ct
      processComposedMessages ct
      where
        assertVoiceAllowed :: Contact -> CM ()
        assertVoiceAllowed ct =
          when (not (featureAllowed SCFVoice forUser ct) && any (\(ComposedMessage {msgContent}, _, _, _) -> isVoice msgContent) cmrs) $
            throwCmdError $ "feature not allowed " <> T.unpack (chatFeatureNameText CFVoice)
        processComposedMessages :: Contact -> CM ChatResponse
        processComposedMessages ct = do
          (fInvs_, ciFiles_) <- L.unzip <$> setupSndFileTransfers
          timed_ <- sndContactCITimed live ct itemTTL
          (msgContainers, quotedItems_) <- L.unzip <$> prepareMsgs (L.zip cmrs fInvs_) timed_
          msgs_ <- sendDirectContactMessages user ct $ L.map XMsgNew msgContainers
          let itemsData = prepareSndItemsData (L.toList cmrs) (L.toList ciFiles_) (L.toList quotedItems_) msgs_
          when (length itemsData /= length cmrs) $ logError "sendContactContentMessages: cmrs and itemsData length mismatch"
          r@(_, cis) <- partitionEithers <$> saveSndChatItems user (CDDirectSnd ct) False itemsData timed_ live
          processSendErrs r
          forM_ (timed_ >>= timedDeleteAt') $ \deleteAt ->
            forM_ cis $ \ci ->
              startProximateTimedItemThread user (ChatRef CTDirect contactId Nothing, chatItemId' ci) deleteAt
          pure $ CRNewChatItems user (map (AChatItem SCTDirect SMDSnd (DirectChat ct)) cis)
          where
            setupSndFileTransfers :: CM (NonEmpty (Maybe FileInvitation, Maybe (CIFile 'MDSnd)))
            setupSndFileTransfers =
              forM cmrs $ \(ComposedMessage {fileSource = file_}, _, _, _) -> case file_ of
                Just file -> do
                  let User {profile = LocalProfile {localBadge}} = user
                  fileSize <- checkSndFile (if contactConnIncognito ct then Nothing else localBadge) file
                  binding_ <- ifM ((not (contactConnIncognito ct) &&) <$> fileNeedsBadge fileSize) (directChatBinding ct) (pure Nothing)
                  (fInv, ciFile) <- xftpSndFileTransfer user file fileSize 1 (CGContact ct) binding_
                  pure (Just fInv, Just ciFile)
                Nothing -> pure (Nothing, Nothing)
            prepareMsgs :: NonEmpty (ComposedMessageReq, Maybe FileInvitation) -> Maybe CITimed -> CM (NonEmpty (MsgContainer, Maybe (CIQuote 'CTDirect)))
            prepareMsgs cmsFileInvs timed_ = withFastStore $ \db ->
              forM cmsFileInvs $ \((ComposedMessage {quotedItemId, msgContent = mc}, itemForwarded, _, _), fInv_) -> do
                (mc', quotedItem_) <- case (quotedItemId, itemForwarded) of
                  (Nothing, Nothing) -> pure (mcSimple mc, Nothing)
                  (Nothing, Just ciff) -> do
                    fl_ <- liftIO $ ciffForwardLink db ciff
                    pure (mcForward fl_ mc, Nothing)
                  (Just qiId, Nothing) -> do
                    CChatItem _ qci@ChatItem {meta = CIMeta {itemTs, itemSharedMsgId}, file} <-
                      getDirectChatItem db user contactId qiId
                    (origQmc, qd, sent) <- quoteData qci
                    let msgRef = MsgRef {msgId = itemSharedMsgId, sentAt = itemTs, sent, memberId = Nothing}
                        qmc = quoteContent mc origQmc file
                        quotedItem = mkCIQuote qd (Just qiId) itemSharedMsgId itemTs qmc
                    pure (mcQuote QuotedMsg {msgRef, content = qmc} mc, Just quotedItem)
                  (Just _, Just _) -> throwError SEInvalidQuote
                pure (mc' {file = fInv_, ttl = ttl' <$> timed_, live = justTrue live}, quotedItem_)
              where
                quoteData :: ChatItem c d -> ExceptT StoreError IO (MsgContent, CIQDirection 'CTDirect, Bool)
                quoteData ChatItem {meta = CIMeta {itemDeleted = Just _}} = throwError SEInvalidQuote
                quoteData ChatItem {content = CISndMsgContent qmc} = pure (qmc, CIQDirectSnd, True)
                quoteData ChatItem {content = CIRcvMsgContent qmc} = pure (qmc, CIQDirectRcv, False)
                quoteData _ = throwError SEInvalidQuote
    sendGroupContentMessages :: User -> GroupInfoKeys -> Maybe GroupChatScope -> ShowGroupAsSender -> Bool -> Maybe Int -> Bool -> NonEmpty ComposedMessageReq -> CM ChatResponse
    sendGroupContentMessages user gInfo@(GIK g _) scope showGroupAsSender live itemTTL sign cmrs = do
      assertMultiSendable live cmrs
      chatScopeInfo <- mapM (getChatScopeInfo cxt user) scope
      recipients <- getGroupRecipients cxt user g chatScopeInfo modsCompatVersion
      sendGroupContentMessages_ user gInfo scope showGroupAsSender chatScopeInfo recipients live itemTTL sign cmrs
        where
          hasReport = any (\(ComposedMessage {msgContent}, _, _, _) -> isReport msgContent) cmrs
          modsCompatVersion = if hasReport then contentReportsVersion else groupKnockingVersion
    sendGroupContentMessages_ :: User -> GroupInfoKeys -> Maybe GroupChatScope -> ShowGroupAsSender -> Maybe GroupChatScopeInfo -> [GroupMember] -> Bool -> Maybe Int -> Bool -> NonEmpty ComposedMessageReq -> CM ChatResponse
    sendGroupContentMessages_ user g@(GIK gInfo@GroupInfo {groupId, membership} _) scope showGroupAsSender chatScopeInfo recipients live itemTTL sign cmrs = do
      forM_ allowedRole $ assertUserGroupRole gInfo
      assertGroupContentAllowed
      processComposedMessages
      where
        signMsgs = sign || groupFeatureAllowed SGFSignMessages gInfo || any (\(_, _, (_, ParsedMarkdown ft _), _) -> maybe False hasChainAddress ft) cmrs
        allowedRole :: Maybe GroupMemberRole
        allowedRole = case scope of
          Nothing -> Just GRAuthor
          Just (GCSMemberSupport Nothing)
            | memberPending membership -> Nothing
            | otherwise -> Just GRObserver
          Just (GCSMemberSupport (Just _gmId)) -> Just GRModerator
        assertGroupContentAllowed :: CM ()
        assertGroupContentAllowed =
          case findProhibited (L.toList cmrs) of
            Just f -> throwCmdError $ "feature not allowed " <> T.unpack (groupFeatureNameText f)
            Nothing -> pure ()
          where
            findProhibited :: [ComposedMessageReq] -> Maybe GroupFeature
            findProhibited =
              foldr'
                (\(ComposedMessage {fileSource, msgContent = mc}, _, (_, ParsedMarkdown ft _), _) acc -> prohibitedGroupContent gInfo membership chatScopeInfo mc ft fileSource True <|> acc)
                Nothing
        processComposedMessages ::  CM ChatResponse
        processComposedMessages = do
          -- TODO [relays] single description for all recipients
          (fInvs_, ciFiles_) <- L.unzip <$> setupSndFileTransfers (length recipients)
          timed_ <- sndGroupCITimed live gInfo itemTTL
          (chatMsgEvents, quotedItems_) <- L.unzip <$> prepareMsgs (L.zip cmrs fInvs_) timed_
          (msgs_, gsr) <- sendGroupMessages user g Nothing showGroupAsSender recipients signMsgs chatMsgEvents
          let itemsData = prepareSndItemsData (L.toList cmrs) (L.toList ciFiles_) (L.toList quotedItems_) (L.toList msgs_)
          cis_ <- saveSndChatItems user (CDGroupSnd gInfo chatScopeInfo) showGroupAsSender itemsData timed_ live
          when (length cis_ /= length cmrs) $ logError "sendGroupContentMessages: cmrs and cis_ length mismatch"
          createMemberSndStatuses cis_ msgs_ gsr
          let r@(_, cis) = partitionEithers cis_
          processSendErrs r
          forM_ (timed_ >>= timedDeleteAt') $ \deleteAt ->
            forM_ cis $ \ci ->
              startProximateTimedItemThread user (ChatRef CTGroup groupId scope, chatItemId' ci) deleteAt
          pure $ CRNewChatItems user (map (AChatItem SCTGroup SMDSnd (GroupChat gInfo chatScopeInfo)) cis)
          where
            setupSndFileTransfers :: Int -> CM (NonEmpty (Maybe FileInvitation, Maybe (CIFile 'MDSnd)))
            setupSndFileTransfers n =
              forM cmrs $ \(ComposedMessage {fileSource = file_}, _, _, _) -> case file_ of
                Just file -> do
                  let User {profile = LocalProfile {localBadge}} = user
                  fileSize <- checkSndFile (if incognitoMembership gInfo then Nothing else localBadge) file
                  needsBadge <- fileNeedsBadge fileSize
                  let binding_ = if needsBadge && not (incognitoMembership gInfo) then sndGroupChatBinding gInfo showGroupAsSender else Nothing
                  (fInv, ciFile) <- xftpSndFileTransfer user file fileSize n (CGGroup gInfo recipients) binding_
                  fInv' <-
                    if signMsgs && useRelays' gInfo
                      then (\d -> (fInv :: FileInvitation) {fileDigest = Just d}) <$> cryptoFileDigest file
                      else pure fInv
                  pure (Just fInv', Just ciFile)
                Nothing -> pure (Nothing, Nothing)
            prepareMsgs :: NonEmpty (ComposedMessageReq, Maybe FileInvitation) -> Maybe CITimed -> CM (NonEmpty (ChatMsgEvent 'Json, Maybe (CIQuote 'CTGroup)))
            prepareMsgs cmsFileInvs timed_ = withFastStore $ \db ->
              forM cmsFileInvs $ \((ComposedMessage {quotedItemId, msgContent = mc}, itemForwarded, _, ciMentions), fInv_) ->
                let msgScope = toMsgScope gInfo <$> chatScopeInfo
                    mentions = M.map (\CIMention {memberId} -> MsgMention {memberId}) ciMentions
                 in prepareGroupMsg db user gInfo msgScope showGroupAsSender mc mentions quotedItemId itemForwarded fInv_ timed_ live
            createMemberSndStatuses ::
              [Either ChatError (ChatItem 'CTGroup 'MDSnd)] ->
              NonEmpty (Either ChatError SndMessage) ->
              GroupSndResult ->
              CM ()
            createMemberSndStatuses cis_ msgs_ GroupSndResult {sentTo, pending, forwarded} = do
              let msgToItem = mapMsgToItem
              withFastStore' $ \db -> do
                forM_ sentTo (processSentTo db msgToItem)
                forM_ forwarded (processForwarded db)
                forM_ pending (processPending db msgToItem)
              where
                mapMsgToItem :: Map MessageId ChatItemId
                mapMsgToItem = foldr' addItem M.empty (zip (L.toList msgs_) cis_)
                  where
                    addItem (Right SndMessage {msgId}, Right ci) m = M.insert msgId (chatItemId' ci) m
                    addItem _ m = m
                processSentTo :: DB.Connection -> Map MessageId ChatItemId -> (GroupMemberId, Either ChatError [MessageId], Either ChatError ([Int64], PQEncryption)) -> IO ()
                processSentTo db msgToItem (mId, msgIds_, deliveryResult) = forM_ msgIds_ $ \msgIds -> do
                  let ciIds = mapMaybe (`M.lookup` msgToItem) msgIds
                      status = case deliveryResult of
                        Right _ -> GSSNew
                        Left e -> GSSError $ SndErrOther $ tshow e
                  forM_ ciIds $ \ciId -> createGroupSndStatus db ciId mId status
                processForwarded :: DB.Connection -> GroupMember -> IO ()
                processForwarded db GroupMember {groupMemberId} =
                  forM_ cis_ $ \ci_ ->
                    forM_ ci_ $ \ci -> createGroupSndStatus db (chatItemId' ci) groupMemberId GSSForwarded
                processPending :: DB.Connection -> Map MessageId ChatItemId -> (GroupMemberId, Either ChatError MessageId, Either ChatError ()) -> IO ()
                processPending db msgToItem (mId, msgId_, pendingResult) = forM_ msgId_ $ \msgId -> do
                  let ciId_ = M.lookup msgId msgToItem
                      status = case pendingResult of
                        Right _ -> GSSInactive
                        Left e -> GSSError $ SndErrOther $ tshow e
                  forM_ ciId_ $ \ciId -> createGroupSndStatus db ciId mId status
    assertMultiSendable :: Bool -> NonEmpty ComposedMessageReq -> CM ()
    assertMultiSendable live cmrs
      | length cmrs == 1 = pure ()
      | otherwise =
          -- When sending multiple messages only single quote is allowed.
          -- This is to support case of sending multiple attachments while also quoting another message.
          -- UI doesn't allow composing with multiple quotes, so api prohibits it as well, and doesn't bother
          -- batching retrieval of quoted messages (prepareMsgs).
          when (live || length (L.filter (\(ComposedMessage {quotedItemId}, _, _, _) -> isJust quotedItemId) cmrs) > 1) $
            throwCmdError "invalid multi send: live and more than one quote not supported"
    xftpSndFileTransfer :: User -> CryptoFile -> Integer -> Int -> ContactOrGroup -> Maybe ByteString -> CM (FileInvitation, CIFile 'MDSnd)
    xftpSndFileTransfer user file fileSize n contactOrGroup binding_ = do
      (fInv, ciFile, ft) <- xftpSndFileTransfer_ user file fileSize n (Just contactOrGroup) binding_
      case contactOrGroup of
        CGContact Contact {activeConn} -> forM_ activeConn $ \conn ->
          withFastStore' $ \db -> createSndFTDescrXFTP db user Nothing conn ft dummyFileDescr
        CGGroup _ ms -> forM_ ms $ \m -> saveMemberFD m `catchAllErrors` eToView
          where
            -- we are not sending files to pending members, same as with inline files
            saveMemberFD m@GroupMember {activeConn = Just conn@Connection {connStatus}} =
              when ((connStatus == ConnReady || connStatus == ConnSndReady) && not (connDisabled conn)) $
                withFastStore' $
                  \db -> createSndFTDescrXFTP db user (Just m) conn ft dummyFileDescr
            saveMemberFD _ = pure ()
      pure (fInv, ciFile)
    prepareSndItemsData ::
      [ComposedMessageReq] ->
      [Maybe (CIFile 'MDSnd)] ->
      [Maybe (CIQuote c)] ->
      [Either ChatError SndMessage] ->
      [Either ChatError (NewSndChatItemData c)]
    prepareSndItemsData =
      zipWith4 $ \(ComposedMessage {msgContent}, itemForwarded, ts, mm) f q -> \case
        Right msg -> Right $ NewSndChatItemData msg (CISndMsgContent msgContent) ts mm f q itemForwarded
        Left e -> Left e -- step over original error
    processSendErrs :: ([ChatError], [ChatItem c d]) -> CM ()
    processSendErrs = \case
      -- no errors
      ([], _) -> pure ()
      -- at least one item is successfully created
      (errs, _ci : _) -> toView $ CEvtChatErrors errs
      -- single error
      ([err], []) -> throwError err
      -- multiple errors
      (errs@(err : _), []) -> do
        toView $ CEvtChatErrors errs
        throwError err
    getCommandDirectChatItems :: User -> Int64 -> NonEmpty ChatItemId -> CM (Contact, [CChatItem 'CTDirect])
    getCommandDirectChatItems user ctId itemIds = do
      ct <- withFastStore $ \db -> getContact db cxt user ctId
      (errs, items) <- lift $ partitionEithers <$> withStoreBatch (\db -> map (getDirectCI db) (L.toList itemIds))
      unless (null errs) $ toView $ CEvtChatErrors errs
      pure (ct, items)
      where
        getDirectCI :: DB.Connection -> ChatItemId -> IO (Either ChatError (CChatItem 'CTDirect))
        getDirectCI db itemId = runExceptT . withExceptT ChatErrorStore $ getDirectChatItem db user ctId itemId
    getCommandGroupChatItems :: User -> Int64 -> NonEmpty ChatItemId -> CM (GroupInfoKeys, [CChatItem 'CTGroup])
    getCommandGroupChatItems user gId itemIds = do
      g@(GIK gInfo _) <- withFastStore $ \db -> getGroupInfoKeys db cxt user gId
      (errs, items) <- lift $ partitionEithers <$> withStoreBatch (\db -> map (getGroupCI db gInfo) (L.toList itemIds))
      unless (null errs) $ toView $ CEvtChatErrors errs
      pure (g, items)
      where
        getGroupCI :: DB.Connection -> GroupInfo -> ChatItemId -> IO (Either ChatError (CChatItem 'CTGroup))
        getGroupCI db gInfo itemId = runExceptT . withExceptT ChatErrorStore $ getGroupCIWithReactions db user gInfo itemId
    getCommandLocalChatItems :: User -> Int64 -> NonEmpty ChatItemId -> CM (NoteFolder, [CChatItem 'CTLocal])
    getCommandLocalChatItems user nfId itemIds = do
      nf <- withStore $ \db -> getNoteFolder db user nfId
      (errs, items) <- lift $ partitionEithers <$> withStoreBatch (\db -> map (getLocalCI db) (L.toList itemIds))
      unless (null errs) $ toView $ CEvtChatErrors errs
      pure (nf, items)
      where
        getLocalCI :: DB.Connection -> ChatItemId -> IO (Either ChatError (CChatItem 'CTLocal))
        getLocalCI db itemId = runExceptT . withExceptT ChatErrorStore $ getLocalChatItem db user nfId itemId
    forwardMsgContent :: ChatItem c d -> CM (Maybe MsgContent)
    forwardMsgContent ChatItem {meta = CIMeta {itemDeleted = Just _}} = pure Nothing -- this can be deleted after selection
    forwardMsgContent ChatItem {content = CISndMsgContent fmc} = pure $ Just fmc
    forwardMsgContent ChatItem {content = CIRcvMsgContent fmc} = pure $ Just fmc
    forwardMsgContent _ = throwChatError CEInvalidForward
    createNoteFolderContentItems :: User -> NoteFolderId -> NonEmpty ComposedMessageReq -> CM ChatResponse
    createNoteFolderContentItems user folderId cmrs = do
      assertNoQuotes
      nf <- withFastStore $ \db -> getNoteFolder db user folderId
      createdAt <- liftIO getCurrentTime
      ciFiles_ <- createLocalFiles nf createdAt
      let itemsData = prepareLocalItemsData cmrs ciFiles_
      cis <- createLocalChatItems user (CDLocalSnd nf) itemsData createdAt
      pure $ CRNewChatItems user (map (AChatItem SCTLocal SMDSnd (LocalChat nf)) cis)
      where
        assertNoQuotes :: CM ()
        assertNoQuotes =
          when (any (\(ComposedMessage {quotedItemId}, _, _, _) -> isJust quotedItemId) cmrs) $
            throwCmdError "createNoteFolderContentItems: quotes not supported"
        createLocalFiles :: NoteFolder -> UTCTime -> CM (NonEmpty (Maybe (CIFile 'MDSnd)))
        createLocalFiles nf createdAt =
          forM cmrs $ \(ComposedMessage {fileSource = file_}, _, _, _) ->
            forM file_ $ \cf@CryptoFile {filePath, cryptoArgs} -> do
              fsFilePath <- lift $ toFSFilePath filePath
              fileSize <- liftIO $ CF.getFileContentsSize $ CryptoFile fsFilePath cryptoArgs
              chunkSize <- asks $ fileChunkSize . config
              withFastStore' $ \db -> do
                fileId <- createLocalFile CIFSSndStored db user nf createdAt cf fileSize chunkSize
                pure CIFile {fileId, fileName = takeFileName filePath, fileSize, fileSource = Just cf, fileStatus = CIFSSndStored, fileProtocol = FPLocal, fileExpires = Nothing, fileProhibited = Nothing}
        prepareLocalItemsData ::
          NonEmpty ComposedMessageReq ->
          NonEmpty (Maybe (CIFile 'MDSnd)) ->
          NonEmpty (CIContent 'MDSnd, Maybe (CIFile 'MDSnd), Maybe CIForwardedFrom, (Text, ParsedMarkdown))
        prepareLocalItemsData =
          L.zipWith $ \(ComposedMessage {msgContent = mc}, itemForwarded, ts, _) f ->
            (CISndMsgContent mc, f, itemForwarded, ts)
    getConnQueueInfo user Connection {connId, agentConnId = AgentConnId acId} = do
      msgInfo <- withFastStore' (`getLastRcvMsgInfo` connId)
      CRQueueInfo user msgInfo <$> withAgent (\a -> getConnectionQueueInfo a nm acId)
    withSendRef :: User -> ChatRef -> (SendRef -> CM ChatResponse) -> CM ChatResponse
    withSendRef user chatRef a = case chatRef of
      ChatRef CTDirect cId _ -> a $ SRDirect cId
      ChatRef CTGroup gId scope -> do
        gInfo <- withFastStore $ \db -> getGroupInfo db cxt user gId
        a $ SRGroup gId scope (sendAsGroup' gInfo scope)
      _ -> throwCmdError "not supported"
    preparedGroupFromLink :: User -> CreatedLinkContact -> DirectLink -> GroupShortLinkData -> Maybe SharedMsgId -> Maybe SimplexDomain -> CM (GroupInfo, Maybe GroupMember)
    preparedGroupFromLink user ccLink direct groupSLinkData welcomeSharedMsgId verifiedDomain = do
      let GroupShortLinkData {groupProfile = gp, publicGroupData = publicGroupData_} = groupSLinkData
          publicMemberCount_ = (\PublicGroupData {publicMemberCount} -> publicMemberCount) <$> publicGroupData_
          useRelays = not direct
      subRole <- if useRelays then asks $ channelSubscriberRole . config else pure GRMember
      gVar <- asks random
      (gInfo, hostMember_, moved) <- withStore $ \db -> do
        (g, hm_) <- createPreparedGroup db gVar cxt user gp False ccLink welcomeSharedMsgId useRelays subRole publicMemberCount_ verifiedDomain
        (g, hm_,) <$> if isJust verifiedDomain then liftIO (setOtherNameChatsMoved db user (GroupChat g Nothing)) else pure ([], [])
      nameMovedToView user moved
      pure (gInfo, hostMember_)

    getSharedMsgId :: CM SharedMsgId
    getSharedMsgId = do
      gVar <- asks random
      liftIO $ SharedMsgId <$> encodedRandomBytes gVar 12

-- This function is needed, as UI uses simplex:/ schema in message view, so that the links can be handled without browser,
-- and short links are stored with server hostname schema, so they wouldn't match without it.
serverShortLink :: ConnShortLink m -> ConnShortLink m
serverShortLink = \case
  CSLInvitation _ srv lnkId linkKey -> CSLInvitation SLSServer srv lnkId linkKey
  CSLContact _ ct srv linkKey -> CSLContact SLSServer ct srv linkKey

firstNameLink :: ContactConnType -> [Text] -> Maybe (ConnShortLink 'CMContact)
firstNameLink ctType = foldr (\t r -> nameLink t <|> r) Nothing
  where
    nameLink t = case strDecode @(ConnShortLink 'CMContact) (encodeUtf8 t) of
      Right sl@(CSLContact _ ct _ _) | ct == ctType -> Just sl
      _ -> Nothing

nameResolvesTo :: ConnShortLink 'CMContact -> [Text] -> Bool
nameResolvesTo sLnk = any (either (const False) (sameShortLinkContact sLnk) . strDecode . encodeUtf8)

-- the resolver now also reports names that are not registered, which stay the agent's NAME NOT_FOUND
resolveNameRecord :: User -> NetworkRequestMode -> SimplexDomain -> CM NameRecord
resolveNameRecord user nm domain = do
  NameResponse {registration} <- withAgent $ \a -> resolveSimplexName a nm (aUserId user) domain
  case registration of
    NRRegistered {nameRecord} -> pure nameRecord
    _ -> throwError $ chatErrorAgent $ SMP "" (NAME SMP.NOT_FOUND)

resolveConnectableName :: User -> NetworkRequestMode -> SimplexDomain -> CM NameRecord
resolveConnectableName user nm domain = do
  NameResponse {registration} <- withAgent $ \a -> resolveSimplexName a nm (aUserId user) domain
  now <- liftIO getSystemSeconds
  either (throwChatError . CESimplexDomainNotReady domain . SDENameWarning) pure $ nameRecordOrWarning now domain registration

nameRecordOrWarning :: SystemSeconds -> SimplexDomain -> NameRegistration -> Either NameWarning NameRecord
nameRecordOrWarning now SimplexDomain {domain} = \case
  NRRegistered {expires = Just expires, graceUntil}
    | expires < now -> Left $ NWExpired (roundedToUTCTime expires) (roundedToUTCTime <$> mfilter (now <=) graceUntil)
  NRRegistered {nameRecord} -> Right nameRecord
  NRAvailable {pricing = pricing@NamePricing {minLabelLength}}
    | labelLength >= minLabelLength -> Left $ NWAvailable $ labelPrice minNameYears pricing labelLength
  NRReserved {reservedReason = NRRCommunity} -> Left NWReservedForCommunity
  _ -> Left NWNotRegistered
  where
    labelLength = T.length domain

labelPrice :: Int -> NamePricing -> Int -> NamePrice
labelPrice years NamePricing {registrationPrices, basePrice} labelLength =
  let USDCents perYear = M.findWithDefault basePrice labelLength registrationPrices
   in NamePrice {amount = USDCents (perYear * fromIntegral years), years}

verifyEntityDomain :: User -> NetworkRequestMode -> SimplexNameType -> SimplexDomainClaim -> Maybe AConnShortLink -> CM (Maybe Bool, Maybe Text)
verifyEntityDomain user nm nameType SimplexDomainClaim {domain = StrJSON domain, proof = proof_} connLink_ = case (proof_, connLink_) of
  (Nothing, _) -> pure (Nothing, Just "no name proof to verify")
  (_, Nothing) -> pure (Nothing, Just "no connection link to check the name against")
  (Just proof, Just (ACSL SCMContact profileSLnk)) -> do
    NameRecord {nrSimplexContact, nrSimplexChannel} <- resolveNameRecord user nm domain
    let resolvedLinks = case nameType of
          NTContact -> nrSimplexContact
          NTPublicGroup -> nrSimplexChannel
    if not (nameResolvesTo profileSLnk resolvedLinks)
      then pure (Just False, Just "the name does not resolve to this address")
      else do
        ok <- verifyDomainProof proof profileSLnk
        pure (Just ok, if ok then Nothing else Just "the name proof was not signed by this address's owner")
  (Just _, Just _) -> pure (Nothing, Just "unexpected connection link type for name verification")
  where
    verifyDomainProof :: SimplexDomainProof -> ShortLinkContact -> CM Bool
    verifyDomainProof SimplexDomainProof {linkOwnerId, presHeader, signature} sLnk@(CSLContact _ ct srv key) = do
      (FixedLinkData {rootKey}, ContactLinkData _ UserContactData {owners}, _, _) <- getShortLinkConnReq nm user sLnk
      let ownerKey_ = case linkOwnerId of
            Nothing -> Just rootKey
            Just (StrJSON oid) -> ownerKey <$> find (\OwnerAuth {ownerId} -> ownerId == oid) owners
      pure $ maybe False (\k -> C.verify' k signature proofPayload) ownerKey_
      where
        proofPayload = strEncode (Str "simplex_domain_v1", presHeader, domain, ct, srv, key)

data ConnectViaContactResult
  = CVRConnectedContact Contact
  | CVRSentInvitation Connection (Maybe Profile)

onlyProtocolServers :: UserProtocol p => SProtocolType p -> ([Maybe ServerOperator], [UserServer 'PSMP], [UserServer 'PXFTP], [UserChatRelay]) -> ([Maybe ServerOperator], [UserServer 'PSMP], [UserServer 'PXFTP], [UserChatRelay])
onlyProtocolServers p (operators, smpServers, xftpServers, _chatRelays) = case p of
  SPSMP -> (operators, smpServers, [], [])
  SPXFTP -> (operators, [], xftpServers, [])

-- disable preset and replace custom servers (groupByOperator always adds custom)
updatedServers :: forall p. UserProtocol p => SProtocolType p -> [AUserServer p] -> UserOperatorServers -> UpdatedUserOperatorServers
updatedServers p' srvs UserOperatorServers {operator, smpServers, xftpServers, chatRelays} = case p' of
  SPSMP -> u (updateSrvs smpServers, map (AUS SDBStored) xftpServers, map (AUCR SDBStored) chatRelays)
  SPXFTP -> u (map (AUS SDBStored) smpServers, updateSrvs xftpServers, map (AUCR SDBStored) chatRelays)
  where
    u = uncurry3 $ UpdatedUserOperatorServers operator
    uncurry3 :: (a -> b -> c -> d) -> ((a, b, c) -> d)
    uncurry3 f ~(a,b,c) = f a b c
    updateSrvs :: [UserServer p] -> [AUserServer p]
    updateSrvs pSrvs = map disableSrv pSrvs <> maybe srvs (const []) operator
    disableSrv srv@UserServer {preset} =
      AUS SDBStored $ if preset then srv {enabled = False} else srv {deleted = True}

onlyRelays :: ([Maybe ServerOperator], [UserServer 'PSMP], [UserServer 'PXFTP], [UserChatRelay]) -> ([Maybe ServerOperator], [UserServer 'PSMP], [UserServer 'PXFTP], [UserChatRelay])
onlyRelays (operators, _smpServers, _xftpServers, chatRelays) = (operators, [], [], chatRelays)

-- disable preset and replace custom chat relays (groupByOperator always adds custom)
updatedRelays :: [AUserChatRelay] -> UserOperatorServers -> UpdatedUserOperatorServers
updatedRelays relays UserOperatorServers {operator, smpServers, xftpServers, chatRelays} =
  UpdatedUserOperatorServers operator (map (AUS SDBStored) smpServers) (map (AUS SDBStored) xftpServers) (updateRelays chatRelays)
  where
    updateRelays :: [UserChatRelay] -> [AUserChatRelay]
    updateRelays pRelays = map disableRelay pRelays <> maybe relays (const []) operator
    disableRelay relay@UserChatRelay {preset} =
      AUCR SDBStored $ if preset then relay {enabled = False} else relay {deleted = True}

type ComposedMessageReq = (ComposedMessage, Maybe CIForwardedFrom, (Text, ParsedMarkdown), Map MemberName CIMention)

composedMessage :: Maybe CryptoFile -> MsgContent -> ComposedMessage
composedMessage f mc = ComposedMessage {fileSource = f, quotedItemId = Nothing, msgContent = mc, mentions = M.empty}

composedMessageReq :: ComposedMessage -> ComposedMessageReq
composedMessageReq cm@ComposedMessage {msgContent = mc} = (cm, Nothing, msgContentTexts mc, M.empty)

composedMessageReqMentions :: DB.Connection -> User -> GroupInfo -> ComposedMessage -> ExceptT StoreError IO ComposedMessageReq
composedMessageReqMentions db user g cm@ComposedMessage {msgContent = mc, mentions} = do
  let ts@(_, ParsedMarkdown ft_ _) = msgContentTexts mc
  (cm,Nothing,ts,) <$> getCIMentions db user g ft_ mentions

data ChangedProfileContact = ChangedProfileContact
  { ct :: Contact,
    ct' :: Contact,
    mergedProfile' :: Profile,
    conn :: Connection
  }

createContactsSndFeatureItems :: User -> [ChangedProfileContact] -> CM' ()
createContactsSndFeatureItems user cts =
  createContactsFeatureItems user cts' CDDirectSnd CISndChatFeature CISndChatPreference getPref
  where
    cts' = map (\ChangedProfileContact {ct, ct'} -> (ct, ct')) cts
    getPref ContactUserPreference {userPreference} = case userPreference of
      CUPContact {preference} -> preference
      CUPUser {preference} -> preference

-- | Verify an own credential against the configured issuer keys.
-- Nothing means its key index is not among them, so this version cannot verify it at all.
verifyOwnBadge :: BadgeCredential -> CM (Maybe Bool)
verifyOwnBadge cred@(BadgeCredential keyIdx _ _ _) = do
  keys <- asks $ badgePublicKeys . config
  forM (M.lookup keyIdx keys) $ \key -> liftIO $ verifyCredential key cred

-- attach an issued badge credential to the user's own profile and present it to all current contacts.
-- the credential is stored once; every profile send generates a fresh single-use proof (see presentUserBadge).
addUserBadge :: User -> BadgeCredential -> CM ()
addUserBadge user cred@(BadgeCredential _ _ _ info) =
  verifyOwnBadge cred >>= \case
    Nothing -> throwCmdError "unknown badge key index"
    Just False -> throwCmdError "badge credential does not verify against configured key"
    Just True -> do
      now <- liftIO getCurrentTime
      user' <- withFastStore $ \db -> setUserBadge db user (Just (OwnBadge cred (mkBadgeStatus now (Just True) info)))
      presentUserBadgeToContacts user'

presentUserBadgeToContacts :: User -> CM ()
presentUserBadgeToContacts user'@User {userId, profile = LocalProfile {localBadge}} = do
  -- a badge worker runs for every profile, not only the active one, so this refreshes the active
  -- record where it is the same profile and must never switch to another
  chatModifyVar currentUser $ \case
    Just User {userId = activeId} | activeId == userId -> Just user'
    active_ -> active_
  lift $ withAgent' $ \a -> setUserEntitlement a (aUserId user') (badgeServerCredential localBadge)
  cxt <- chatStoreCxt
  contacts <- withFastStore' $ \db -> getUserContacts db cxt user'
  let sendConns = [(ct, conn) | ct <- contacts, Right conn <- [contactSendConn_ ct], not (connIncognito conn)]
  presHeaders <- if presentsUserBadge user' then connsPresHeaders $ map snd sendConns else pure M.empty
  withChatLock "presentUserBadge" $ forM_ sendConns $ \(ct, conn) -> do
    let ct' = updateMergedPreferences user' ct
    p <- presentUserBadge user' Nothing (M.lookup (aConnId conn) presHeaders) $ userProfileDirect user' Nothing (Just ct') False
    void (sendDirectContactMessage user' ct' (XInfo p Nothing)) `catchAllErrors` eToView

-- | The check character is verified before anything leaves the device, and the signing keys are
-- stashed before the request is sent, so a retry reaches the service as the same signer.
-- A terminal answer drops the stash; a timeout keeps it.
redeemBadgeCode :: NetworkRequestMode -> User -> Text -> CM ChatResponse
redeemBadgeCode nm user@User {userId} codeText = do
  code <- maybe (throwRedeemError BREInvalidCode) pure $ parseBadgeCode codeText
  sendTarget <- requireStoreService
  g <- asks random
  now <- liftIO getCurrentTime
  let codeSent = badgeCodeText code
  -- the guard, the request and the write are one section: without it two codes redeemed at once
  -- both pass the guard and are both spent, for one badge
  (present_, redeemed) <- withEntityLock "badgeRedeem" (CLBadgeUser userId) $ do
    stash_ <- withStore' $ \db -> getBadgeCodeRedemption db user codeSent
    stash@BadgeStash {masterKey} <- stashBadgeKeys user stash_ $ \db -> createBadgeCodeRedemption db g user codeSent now
    requestBadgeStash nm user sendTarget stash STCRedeemBadgeCode {masterKey, code = codeSent} >>= \case
      Left (errCode, _) -> do
        when (terminalCodeError errCode) $ withStore' $ \db -> deleteBadgeCodeRedemption db user codeSent
        throwRedeemError $ BREServiceError errCode
      Right redeemed -> pure redeemed
  -- outside the badge lock: the chat lock must not be taken under it
  mapM_ presentUserBadgeToContacts present_
  pure redeemed
  where
    -- the code will never work, so the keys stashed for it are dead; a timeout keeps them
    terminalCodeError = \case
      STECodeInvalid -> True
      STECodeUsed -> True
      STECodeExpired -> True
      _ -> False

-- | The app hands a receipt over until it is answered credited or refused, under whichever profile is
-- active; the answer is the owner's, read from the record. Nothing is sent: the owner's receipt worker is.
handOverStoreReceipt :: User -> Maybe Text -> StoreReceiptOrigin -> ServicePayment -> CM ChatResponse
handOverStoreReceipt presentingUser echoedInvoiceId origin payment = do
  txRef <- maybe (throwRedeemError BREInvalidReceipt) pure $ storeTransactionRef payment
  void requireStoreService
  g <- asks random
  now <- badgeNow
  limited <- case origin of
    -- a move would retire the shown badge's own payment elsewhere, or wait behind it or behind another receipt held here,
    -- so one Restore claims one transaction
    SRORestored -> do
      refuseWhileBadgeHeld presentingUser
      refuseWhileStoreReceiptPending presentingUser (Just txRef)
      withStore' (\db -> holdStoreTransfer db g presentingUser txRef payment now)
    _ -> pure False
  withStore' (\db -> holdStoreReceipt db g presentingUser origin echoedInvoiceId txRef payment now) >>= \case
    Nothing -> case origin of
      SROListed -> pure $ CRStoreReceiptNotRecorded presentingUser
      _ -> throwChatError $ CEInternalError "store receipt was not recorded"
    Just BadgeReceiptRecord {receiptId, ownerId, status} -> do
      owner <- withStore $ \db -> getUser db ownerId
      when limited $ lift (resumeStoreReceiptWork ownerId) >> throwRedeemError (BREServiceError STETransferLimited)
      case status of
        RSHeld {} -> lift (resumeStoreReceiptWork ownerId) >> badgeStateResponse owner
        RSCredited {badgePurchaseId, refusalRecorded} -> do
          let rehold kind = withStore' $ \db -> reholdStoreReceipt db owner receiptId badgePurchaseId kind payment now
              -- a resubscription no resume reaches moves to fresh keys of its owner, as Restore moves it, once the owner shows
              -- no badge; until then it is answered held, so the app keeps it unfinished
              holdAppleResume =
                withStore' (\db -> purchaseUnreached db owner badgePurchaseId) >>= \case
                  False -> rehold SHKPurchase
                  True -> do
                    unlessM (withStore' (`userHasBadge` owner)) $
                      whenM (withStore' $ \db -> holdStoreTransfer db g owner txRef payment now) $
                        lift (resumeStoreReceiptWork ownerId) >> throwRedeemError (BREServiceError STETransferLimited)
                    pure True
          movedOut <- withStore' (`purchaseMovedOut` badgePurchaseId)
          answeredHeld <- case resumeHold now payment of
            _ | movedOut -> pure False
            -- a charge refused after its hold is answered from the record, or the app's sweep would hold it again at every launch
            Just (RHPurchasedAt purchasedAt) | not (refusalRecorded && resumeHoldEnded now purchasedAt) -> holdAppleResume
            -- a refused Play resume is held again: the service's hourly check bounds what the sweep can ask of Play
            Just RHAttempts -> rehold SHKPurchase
            _ -> pure False
          lastChargeAt_ <- withStore' (`getLastChargeCreditAt` badgePurchaseId)
          -- a refused tier change is answered from the record once, on which the app finishes it, or every sweep would hold it
          -- and send it again; the record keeps no transaction id, so the refusal is then cleared and a later charge is held
          tierChangeHeld <- case tierChangeCharge now lastChargeAt_ payment of
            Just tier
              | not answeredHeld ->
                  withStore' (`getBadgePurchase` badgePurchaseId) >>= \case
                    Just UserBadgePurchase {badgeType, shown}
                      | raisesTier badgeType tier ->
                          if refusalRecorded
                            then False <$ when shown (withStore' (`clearStoreReceiptRefusal` receiptId))
                            else rehold SHKTierChange
                    _ -> pure False
            _ -> pure False
          if answeredHeld || tierChangeHeld
            then lift (resumeStoreReceiptWork ownerId) >> badgeStateResponse owner
            else do
              cred_ <- withStore' (`getLatestIssuedCredential` badgePurchaseId)
              cred@(BadgeCredential _ _ _ info) <- maybe (throwChatError $ CEInternalError "credited store purchase has no credential") pure cred_
              CRBadgeRedeemed owner (OwnBadge cred (mkBadgeStatus now (Just True) info)) False <$> getUserBadgeState owner
        RSRefused {refusal = Just BIFServiceError {code}} -> throwRedeemError $ BREServiceError code
        RSRefused {} -> throwChatError $ CEInternalError "store purchase refused for no recorded reason"

-- | Renewing does not replace billing retry: Play lists a subscription in its grace period as renewing,
-- and the service's answer clears billing retry once the store charges. It replaces ended only while the badge is shown:
-- the service's ended answer retires the badge in the same pass, so an ended still shown is a device's report, which a
-- resubscription corrects, while a retired purchase resumes only by its charge.
recordStoreSubscriptionStatus :: SubscriptionState -> ServicePayment -> CM ()
recordStoreSubscriptionStatus reported payment = do
  txRef <- maybe (throwRedeemError BREInvalidReceipt) pure $ storeTransactionRef payment
  changedOwner_ <- withStore' $ \db ->
    getReceiptRecord db txRef >>= \case
      Just BadgeReceiptRecord {ownerId, status = RSCredited {badgePurchaseId}} ->
        getBadgePurchase db badgePurchaseId >>= \case
          Just UserBadgePurchase {shown, purchaseKind = PKSubscription BadgeSubscription {status}}
            | replaces shown status -> Just ownerId <$ setBadgeSubscriptionStatus db badgePurchaseId reported
          _ -> pure Nothing
      _ -> pure Nothing
  forM_ changedOwner_ $ \ownerId -> do
    owner <- withStore (`getUser` ownerId)
    toView . CEvtBadgeChanged owner =<< getUserBadgeState owner
    lift $ startBadgeWork owner
  where
    replaces shown = \case
      Just stored | stored == reported -> False
      Just SSBillingRetry -> reported /= SSRenewing
      Just SSEnded -> shown || reported /= SSRenewing
      _ -> True

-- | The receipt will never be credited to its key; any other refusal may pass on a retry.
storeReceiptRefused :: StoreServiceErrorCode -> Bool
storeReceiptRefused = \case
  STEReceiptInvalid -> True
  STEReceiptUsed -> True
  -- a badge moves only on the user's Restore, never by a retry once the limit has passed
  STETransferLimited -> True
  STETestPurchase -> True
  _ -> False

-- | How far ahead of this device's clock a charge's purchase date may be: a payload dated further ahead is never held.
resumeClockSkew :: NominalDiffTime
resumeClockSkew = nominalDay

-- | How long after a charge's purchase date a resume the service answers without crediting keeps holding the profile.
resumeHoldLimit :: NominalDiffTime
resumeHoldLimit = nominalDay

-- | The purchase date of an Apple subscription charge that may resume a retired purchase: not revoked, and bought
-- for a paid period that has not ended. Read from the unverified payload, which decides only whether to ask the service.
resumableCharge :: UTCTime -> ServicePayment -> Maybe UTCTime
resumableCharge now = \case
  SPApple {jws}
    | Just AppleTransactionFacts {purchaseDate = Just purchased, expiresDate = Just expires, revoked = False, autoRenewable = True} <- appleTransactionFacts jws,
      let purchasedAt = millisTime purchased,
      purchasedAt < resumeClockSkew `addUTCTime` now,
      now < millisTime expires ->
        Just purchasedAt
  _ -> Nothing
  where
    millisTime ms = posixSecondsToUTCTime $ fromIntegral ms / 1000

resumeHoldEnded :: UTCTime -> UTCTime -> Bool
resumeHoldEnded now purchasedAt = resumeHoldLimit `addUTCTime` purchasedAt <= now

-- | How long a resume the service answers without crediting keeps holding the profile: an Apple charge until
-- resumeHoldLimit after its purchase date, a Play token, which carries no date, for heldChargeAttempts attempts per hand-over.
data ResumeHold = RHPurchasedAt UTCTime | RHAttempts

-- | Any Play token may resume, as reholdStoreReceipt and the worker's resume take only a subscription purchase.
resumeHold :: UTCTime -> ServicePayment -> Maybe ResumeHold
resumeHold now = \case
  SPGoogle {} -> Just RHAttempts
  payment -> RHPurchasedAt <$> resumableCharge now payment

-- | The attempts, thrown and failed ones included, that one hand-over of a Play resume or an App Store tier change is held
-- for; then the record is set aside, and the next hand-over holds it again. The service still asks its store at most hourly.
heldChargeAttempts :: Int64
heldChargeAttempts = 24

-- | The tier of an Apple subscription charge that may change the tier of a shown purchase: not revoked, not expired, and
-- bought after the purchase's last charge credit, which the service dates no earlier than its charge, so a credited change
-- is never newer. Read from the unverified payload, which decides only what to ask the service and wait for.
tierChangeCharge :: UTCTime -> Maybe UTCTime -> ServicePayment -> Maybe BadgeType
tierChangeCharge now lastChargeAt_ = \case
  SPApple {jws}
    | Just AppleTransactionFacts {productId = Just planId, purchaseDate = Just purchased, expiresDate, revoked = False, autoRenewable = True} <- appleTransactionFacts jws,
      Just (tier, _) <- storePlan PPApple planId,
      Just lastChargeAt <- lastChargeAt_,
      lastChargeAt < millisTime purchased,
      maybe True ((now <) . millisTime) expiresDate ->
        Just tier
  _ -> Nothing
  where
    millisTime ms = posixSecondsToUTCTime $ fromIntegral ms / 1000

-- | Whether a charge of the second tier raises a purchase of the first: any other change waits for the renewal check.
raisesTier :: BadgeType -> BadgeType -> Bool
raisesTier BTSupporter BTLegend = True
raisesTier _ _ = False

-- | The same reference the service claims a transaction by, read without verifying anything.
storeTransactionRef :: ServicePayment -> Maybe StoreTransactionRef
storeTransactionRef = \case
  SPApple {jws} -> StoreTransactionRef PPApple <$> appleTransactionRef jws
  SPGoogle {token} -> Just $ StoreTransactionRef PPGoogle $ googlePurchaseRef token
  SPInvoice {} -> Nothing
  SPReceipt {} -> Nothing

-- | A stash that already bought a badge here passes, as re-sending it adds nothing; any other is
-- refused while a badge is held, before its keys are stashed or sent, so the funding stays unspent.
stashBadgeKeys :: User -> Maybe BadgeStash -> (DB.Connection -> IO BadgeStash) -> CM BadgeStash
stashBadgeKeys user stash_ createStash = do
  replaying <- maybe (pure False) (\s -> withStore' $ \db -> isJust <$> getStashBadgePurchase db s) stash_
  unless replaying $ refuseWhileBadgeHeld user >> refuseWhileStoreReceiptPending user Nothing
  maybe (withStore' createStash) pure stash_

requireStoreService :: CM (ConnectTarget 'CMContact)
requireStoreService = chatReadVar currentStoreService >>= maybe (throwRedeemError BREServiceNotConfigured) pure

refuseWhileBadgeHeld :: User -> CM ()
refuseWhileBadgeHeld user = whenM (withStore' (`userHasBadge` user)) $ throwRedeemError BREBadgeActive

-- | A new badge would leave a held receipt waiting behind it. An Apple subscription blocks until its charge lapses, as Apple
-- keeps charging it; any other only while its last failure, if any, can clear, since one that failed for good waits anyway.
-- The record of the transaction presented, if any, is not another receipt.
refuseWhileStoreReceiptPending :: User -> Maybe StoreTransactionRef -> CM ()
refuseWhileStoreReceiptPending user presented_ = do
  now <- badgeNow
  pending <- withStore' $ \db -> getPendingStoreReceipts db user now
  when (any blocks $ filter (not . presented . fst) pending) $ throwRedeemError BREStorePurchaseOpen
  where
    presented payment = isJust presented_ && (storeTransactionRef =<< decodeJSON payment) == presented_
    blocks (payment, failure_) = appleSubscription payment || maybe True badgeFailureTransient failure_
    appleSubscription payment = case decodeJSON payment of
      Just SPApple {jws} | Just AppleTransactionFacts {autoRenewable} <- appleTransactionFacts jws -> autoRenewable
      _ -> False

-- | One attempt to turn a stash into a badge. A refusal is answered rather than thrown, with the
-- service's retryAfter.
requestBadgeStash :: NetworkRequestMode -> User -> ConnectTarget 'CMContact -> BadgeStash -> StoreServiceCommand -> CM (Either (StoreServiceErrorCode, Maybe Word32) (Maybe User, ChatResponse))
requestBadgeStash nm user sendTarget stash@BadgeStash {purchaseKey, purchasePrivKey} request = do
  let req = StoreServiceRequest {version = currentStoreServiceVersion, purchaseKey = Just purchaseKey, request}
  respBytes <- sendServiceRequestBytes nm user sendTarget Nothing (Just purchasePrivKey) req
  respData <- either (const $ throwRedeemError $ BREInvalidResponse "not JSON") pure $ J.eitherDecodeStrict' respBytes
  case J.fromJSON (J.Object respData) of
    J.Error _ -> throwRedeemError $ BREInvalidResponse "not a store service response"
    J.Success STPError {code, retryAfter} -> pure $ Left (code, retryAfter)
    J.Success STPBadgeCredential {credential = Just cred, statement, subscription} -> Right <$> storeRedeemedBadge user stash cred statement (boundedSubscriptionState <$> subscription)
    J.Success _ -> throwRedeemError $ BREInvalidResponse "unexpected response type"

throwRedeemError :: BadgeRedeemError -> CM a
throwRedeemError = throwChatError . CEBadgeRedeemError

storeServiceErrorText :: StoreServiceErrorCode -> Text
storeServiceErrorText = textEncode . boundedServiceErrorCode

-- | An unknown code is reported and recorded, since the service is deployed ahead of clients, but
-- its text is the service's - so it is bounded and stripped before it reaches a terminal that acts
-- on controls, or a sentence the app shows the user as its own.
boundedServiceErrorCode :: StoreServiceErrorCode -> StoreServiceErrorCode
boundedServiceErrorCode = \case
  STEUnknown t -> boundedServiceText STEUnknown errorCodeChar t
  code -> code
  where
    errorCodeChar c = isAsciiLower c || isDigit c || c == '_'

-- | A state this version does not know is stored and shown as the service named it, so it is bounded likewise.
boundedSubscriptionState :: SubscriptionState -> SubscriptionState
boundedSubscriptionState = \case
  SSUnknown t -> boundedServiceText SSUnknown stateChar t
  state -> state
  where
    stateChar c = isAsciiLower c || isAsciiUpper c || isDigit c

-- | Kept only if it reads back as unknown: a text that filters down to a known name would be stored, and read, as that value.
boundedServiceText :: (Eq a, TextEncoding a) => (Text -> a) -> (Char -> Bool) -> Text -> a
boundedServiceText unknown allowed t = case T.filter allowed (T.take 32 t) of
  t' | not (T.null t') && textDecode t' == Just (unknown t') -> unknown t'
  _ -> unknown "unknown"

checkNameCode :: NetworkRequestMode -> User -> Text -> CM NameCodeCheck
checkNameCode nm user codeText = do
  code <- nameCodeText codeText
  nameServiceRequest nm user Nothing STCCheckNameCode {code} >>= \case
    STPNameCode {minLength, years, state} -> pure NameCodeCheck {codeShown = shownNameCode code, minLength, years, state}
    r -> nameServiceRefused r

nameCodeText :: Text -> CM Text
nameCodeText = maybe (throwNameOrderError NOEInvalidCode) (pure . formatNameCode) . parseNameCode

paymentCode :: NamePayment -> CM Text
paymentCode = \case
  NPCode {code} -> pure code
  NPPaid {} -> throwNameOrderError NOEInvalidCode
  NPMoved -> throwNameOrderError NOEInvalidCode

searchName :: NetworkRequestMode -> User -> SimplexDomain -> CM NameSearch
searchName nm user sDomain@SimplexDomain {domain = label} = do
  NameResponse {registration} <- withAgent $ \a -> resolveSimplexName a nm (aUserId user) sDomain
  availability <- case registration of
    NRRegistered {expires} -> pure NARegistered {expiresAt = roundedToUTCTime <$> expires}
    NRReserved {} -> pure NAReserved
    NRAvailable {pricing = pricing@NamePricing {minLabelLength}, nameTerms}
      | T.length label < minLabelLength -> pure NATooShort {minLength = minLabelLength}
      | otherwise -> do
          ServiceNamesConfig {deployment = NamesDeployment {chainId}, years} <- namesConfig nm user
          let NamePrice {amount} = labelPrice years pricing (T.length label)
          terms <- mapM validTerms $ lookupNameTerms chainId =<< nameTerms
          pure NAAvailable {price = amount, years, terms}
  pure NameSearch {simplexDomain = StrJSON sDomain, availability}

readNameTerms :: NetworkRequestMode -> User -> Word64 -> SimplexDomain -> CM NameTermsText
readNameTerms nm user chainId sDomain@SimplexDomain {domain = label} = do
  lookup_ <- tryAllErrors $ withAgent $ \a -> resolveSimplexName a nm (aUserId user) sDomain
  case lookup_ of
    Right NameResponse {registration = NRAvailable {nameTerms = Just terms}} | Just termsText <- lookupNameTerms chainId terms -> validTerms termsText
    _ ->
      nameServiceRequest nm user Nothing STCGetNameTerms {labelHash = Hex32 lh} >>= \case
        STPNameTerms {community, terms, text} -> validTerms $ nameTermsText chainId community terms text
        r -> nameServiceRefused r
  where
    LabelHash lh = SN.labelHash label

lookupNameTerms :: Word64 -> NameTerms -> Maybe (Either String NameTermsText)
lookupNameTerms chainId = \case
  NTGeneral {termsDoc} -> termsOf False termsDoc
  NTCommunity {termsDoc} -> termsOf True termsDoc
  where
    termsOf community TermsDoc {termsLink, termsZstd} =
      ( \(ZstdTerms z) -> do
          text <- first show . decodeUtf8' =<< limitDecompress' maxTermsBytes z
          nameTermsText chainId community TermsLink {link = termsLink, hash = Hex32 $ C.keccak256 $ encodeUtf8 termsLink} text
      )
        <$> termsZstd

validTerms :: Either String NameTermsText -> CM NameTermsText
validTerms = either (throwNameOrderError . NOEInvalidResponse . T.pack) pure

orderableNameTerms :: NetworkRequestMode -> User -> SimplexDomain -> CM NameTermsText
orderableNameTerms nm user sDomain@SimplexDomain {subDomain} = do
  unless (null subDomain) $ throwNameOrderError NOENameNotOrderable
  snd <$> orderableName nm user sDomain

orderableName :: NetworkRequestMode -> User -> SimplexDomain -> CM (ServiceNamesConfig, NameTermsText)
orderableName nm user sDomain@SimplexDomain {nameTLD} = do
  config@ServiceNamesConfig {deployment = NamesDeployment {chainId, tld}} <- namesConfig nm user
  unless (tld == nameTLD) $ throwNameOrderError NOENameNotOrderable
  (config,) <$> readNameTerms nm user chainId sDomain

openedLinks :: User -> NameOpens -> CM RevealLinks
openedLinks user = \case
  NOAddress -> (\l -> RevealLinks {contact = Just l, channel = Nothing}) <$> addressLinkText user
  NOChannel {groupId} -> (\l -> RevealLinks {contact = Nothing, channel = Just l}) <$> channelLinkText user groupId
  NOChannelDeleted -> throwNameOrderError NOENotPublicChannel
  NONothing -> pure RevealLinks {contact = Nothing, channel = Nothing}

channelLinkText :: User -> Int64 -> CM Text
channelLinkText user groupId = do
  cxt <- chatStoreCxt
  GroupInfo {groupProfile = GroupProfile {publicGroup}, membership} <- withStore $ \db -> getGroupInfo db cxt user groupId
  case publicGroup of
    Just PublicGroupProfile {groupLink} | memberRole' membership == GROwner, memberActive membership -> pure $ safeDecodeUtf8 $ strEncode groupLink
    _ -> throwNameOrderError NOENotPublicChannel

storedLinks :: StoredNameOrder -> RevealLinks
storedLinks StoredNameOrder {contactLink, channelLink} = RevealLinks {contact = contactLink, channel = channelLink}

draftNameOrder :: NetworkRequestMode -> User -> SimplexDomain -> NameOpens -> Maybe Text -> CM NameOrder
draftNameOrder nm user@User {viewPwdHash} sDomain@SimplexDomain {domain = label, subDomain} opens codeText_ = do
  when (isJust viewPwdHash) $ throwNameOrderError NOEHiddenProfile
  unless (null subDomain) $ throwNameOrderError NOENameNotOrderable
  (payment, paidYears) <- case codeText_ of
    Just codeText -> do
      code <- nameCodeText codeText
      NameCodeCheck {minLength, years = codeYears, state} <- checkNameCode nm user code
      unless (state == CSUnused) $ throwNameOrderError NOECodeNotUsable {state}
      when (T.length label < minLength) $ throwNameOrderError NOECodeNotCovering {minLength}
      pure (NPCode {code}, codeYears)
    Nothing ->
      searchName nm user sDomain >>= \case
        NameSearch {availability = NAAvailable {price, years}} -> pure (NPPaid {price}, years)
        _ -> throwNameOrderError NOENameNotOrderable
  (config@ServiceNamesConfig {termStart}, terms) <- orderableName nm user sDomain
  RevealLinks {contact = contactLink, channel = channelLink} <- openedLinks user opens
  serviceNow <- namesNow
  now <- liftIO getCurrentTime
  g <- asks random
  let years = orderYears config terms paidYears
      termEnds = orderTermEnds years termStart serviceNow
      new = NewNameOrder {simplexDomain = sDomain, opens, contactLink, channelLink, payment, years, termEnds, terms}
  nameOrderId <- withStore $ \db ->
    liftIO (getUnsentDraftNameOrder db user) >>= \case
      Just (draftId, draftDomain) | draftDomain == sDomain -> draftId <$ liftIO (updateDraftNameOrder db draftId new now)
      draft_ -> do
        forM_ draft_ $ liftIO . deleteDraftNameOrder db . fst
        ensureWallet g db
        (entropy, n, walletAccountId) <- createAccount db user
        WalletAddress {address} <- liftIO (deriveAccount g entropy n) >>= either (throwError . SEInternalError) pure
        createNameOrder db user walletAccountId address new now
  storedNameOrder <$> withStore (\db -> getNameOrder db user serviceNow nameOrderId)

ensureWallet :: TVar ChaChaDRG -> DB.Connection -> ExceptT StoreError IO ()
ensureWallet g db =
  liftIO (runExceptT $ getWalletEntropy db) >>= \case
    Left SEWalletNotFound -> void . createWallet db =<< liftIO (newEntropy g)
    _ -> pure ()

registerNameWithCode :: NetworkRequestMode -> User -> Int64 -> Hex32 -> CM NameOrder
registerNameWithCode nm user@User {viewPwdHash} nameOrderId shownHash = do
  when (isJust viewPwdHash) $ throwNameOrderError NOEHiddenProfile
  now <- liftIO getCurrentTime
  stored@StoredNameOrder {nameOrder = NameOrder {simplexDomain = StrJSON SimplexDomain {domain = label}, account = WalletAddress {accountIndex, address}, kind, stage, terms = terms@NameTermsText {termsHash}}, payment} <-
    withStore $ \db -> getNameOrder db user now nameOrderId
  code <- paymentCode payment
  let years = orderKindYears kind
  unless (stage == NOSDraft) $ throwNameOrderError NOEOrderNotDraft
  unless (shownHash == termsHash) $ throwNameOrderError NOETermsNotCurrent
  ServiceNamesConfig {deployment, termStart, disputeDays = NameDisputeDays {code = codeDays}} <- namesConfig nm user
  account <- orderAccount accountIndex
  serviceNow <- namesNow
  (sent, signedReveal) <- signNameOrder nm user deployment account address label (storedLinks stored) (orderDuration years termStart serviceNow) terms
  reveal <- signedReveal codeDays
  sending <- withStore' $ \db -> setNameOrderSending db nameOrderId sent (orderTermEnds years termStart serviceNow) now
  unless sending $ throwNameOrderError NOEOrderNotDraft
  sendNameOrder nm user nameOrderId account NCCodeOrder {order = sent, code, reveal} >>= mapM_ (refuseSentNameOrder nameOrderId)
  lift $ startNameOrderWork user
  serviceNow' <- namesNow
  storedNameOrder <$> withStore (\db -> getNameOrder db user serviceNow' nameOrderId)

selectOrderName :: NetworkRequestMode -> User -> Int64 -> SimplexDomain -> NameOpens -> Hex32 -> CM NameOrder
selectOrderName nm user@User {viewPwdHash} nameOrderId sDomain@SimplexDomain {domain = label, subDomain} opens shownHash = do
  when (isJust viewPwdHash) $ throwNameOrderError NOEHiddenProfile
  unless (null subDomain) $ throwNameOrderError NOENameNotOrderable
  serviceNow <- namesNow
  StoredNameOrder {nameOrder = NameOrder {account = WalletAddress {accountIndex, address}, kind, stage}, payment, lastView} <- withStore $ \db -> getNameOrder db user serviceNow nameOrderId
  registrationId <- case stage of
    NOSPlaced {registrationId, registration = RGTaken} -> pure registrationId
    _ -> throwNameOrderError NOEOrderNotTaken
  (config@ServiceNamesConfig {deployment, termStart, disputeDays = NameDisputeDays {code = codeDays}}, terms@NameTermsText {termsHash}) <- orderableName nm user sDomain
  unless (shownHash == termsHash) $ throwNameOrderError NOETermsNotCurrent
  (paidYears, days) <- case payment of
    NPCode {code} -> do
      NameCodeCheck {minLength, years = codeYears} <- checkNameCode nm user code
      when (T.length label < minLength) $ throwNameOrderError NOECodeNotCovering {minLength}
      pure (codeYears, codeDays)
    NPPaid {price = paid} -> do
      searchName nm user sDomain >>= \case
        NameSearch {availability = NAAvailable {price}} | price <= paid -> pure ()
        _ -> throwNameOrderError NOENameNotOrderable
      RegistrationView {vwDisputeDays} <- maybe (throwNameOrderError NOEOrderNotTaken) pure lastView
      pure (orderKindYears kind, vwDisputeDays)
    NPMoved -> throwNameOrderError NOEOrderNotTaken
  links@RevealLinks {contact = contactLink, channel = channelLink} <- openedLinks user opens
  account <- orderAccount accountIndex
  serviceNow' <- namesNow
  let years = orderYears config terms paidYears
      termEnds = orderTermEnds years termStart serviceNow'
  (sent, signedReveal) <- signNameOrder nm user deployment account address label links (orderDuration years termStart serviceNow') terms
  reveal <- signedReveal days
  now <- liftIO getCurrentTime
  selecting <- withStore' $ \db -> setNameOrderSelecting db nameOrderId registrationId NewNameOrder {simplexDomain = sDomain, opens, contactLink, channelLink, payment, years, termEnds, terms} sent now
  unless selecting $ throwNameOrderError NOEOrderNotTaken
  sendNameOrder nm user nameOrderId account NCSelectName {registrationId, order = sent, reveal} >>= mapM_ (refuseSentNameOrder nameOrderId)
  lift $ startNameOrderWork user
  serviceNow'' <- namesNow
  storedNameOrder <$> withStore (\db -> getNameOrder db user serviceNow'' nameOrderId)

payNameInBrowser :: NetworkRequestMode -> User -> Int64 -> Hex32 -> CM (NameOrder, Text)
payNameInBrowser nm user@User {viewPwdHash} nameOrderId shownHash = do
  when (isJust viewPwdHash) $ throwNameOrderError NOEHiddenProfile
  serviceNow <- namesNow
  stored@StoredNameOrder {nameOrder = NameOrder {simplexDomain = StrJSON SimplexDomain {domain = label}, account = WalletAddress {accountIndex, address}, kind, stage, termEnds = storedTermEnds, terms = terms@NameTermsText {termsHash}}, payment, sentOrder} <-
    withStore $ \db -> getNameOrder db user serviceNow nameOrderId
  USDCents cents <- case payment of
    NPPaid {price} -> pure price
    NPCode {} -> throwNameOrderError NOEOrderNotPaidInBrowser
    NPMoved -> throwNameOrderError NOEOrderNotPaidInBrowser
  case stage of
    NOSDraft -> pure ()
    NOSBrowser {} -> pure ()
    _ -> throwNameOrderError NOEOrderNotDraft
  unless (shownHash == termsHash) $ throwNameOrderError NOETermsNotCurrent
  ServiceNamesConfig {deployment, termStart, disputeDays = NameDisputeDays {card = cardDays, crypto = cryptoDays}} <- namesConfig nm user
  account <- orderAccount accountIndex
  serviceNow' <- namesNow
  let years = orderKindYears kind
      linkExpiresAt = addUTCTime nominalDay serviceNow'
  reused <- case (stage, sentOrder) of
    (NOSBrowser {}, Just sent) ->
      foundBrowserOrder nm user nameOrderId accountIndex sent >>= \case
        Just (_, FoundOrder {phase = PClosed}) -> pure Nothing
        _ -> pure $ Just sent
    _ -> pure Nothing
  (sent, signedReveal, termEnds) <- case reused of
    Just sent@SentFields {sfLabelHash, sfDuration} ->
      (sent,,storedTermEnds) <$> revealSigner nm user deployment account address terms (nameRegistration deployment account label (storedLinks stored) sfDuration) sfLabelHash
    Nothing -> do
      (sent, signer) <- signNameOrder nm user deployment account address label (storedLinks stored) (orderDuration years termStart serviceNow') terms
      pure (sent, signer, orderTermEnds years termStart serviceNow')
  card <- signedReveal cardDays
  crypto <- signedReveal cryptoDays
  g <- asks random
  requestKey <- liftIO (bindRequestKey g account [NCTOrder, NCTRead, NCTCancel] $ systemSeconds linkExpiresAt) >>= either (throwChatError . CEInternalError) pure
  now <- liftIO getCurrentTime
  inBrowser <- withStore' $ \db -> setNameOrderBrowser db nameOrderId sent termEnds linkExpiresAt now
  unless inBrowser $ throwNameOrderError NOEOrderNotDraft
  lift $ startNameOrderWork user
  order <- storedNameOrder <$> withStore (\db -> getNameOrder db user serviceNow' nameOrderId)
  pure (order, browserOrderLink BrowserOrder {order = sent, price = fromIntegral cents, card, crypto, requestKey})

deleteBrowserNameOrder :: NetworkRequestMode -> User -> Int64 -> CM ()
deleteBrowserNameOrder nm user nameOrderId = do
  serviceNow <- namesNow
  StoredNameOrder {nameOrder = NameOrder {account = WalletAddress {accountIndex}, stage}, sentOrder} <- withStore $ \db -> getNameOrder db user serviceNow nameOrderId
  case (stage, sentOrder) of
    (NOSDraft, _) -> pure ()
    (NOSBrowser {}, Just sent) ->
      foundBrowserOrder nm user nameOrderId accountIndex sent >>= mapM_ (\(key, found) -> case found of
        FoundOrder {phase = PUnpaid, invoiceId = Just invoiceId} ->
          nameServiceRequest nm user (Just key) (nameRequestCommand key NCCancel {invoiceId}) >>= \case
            STPNameRegistration {} -> pure ()
            r -> nameServiceRefused r
        FoundOrder {phase = PClosed} -> pure ()
        _ -> throwNameOrderError NOEOrderPaid)
    _ -> throwNameOrderError NOEOrderNotDraft
  deleted <- withStore' (`deleteNameOrder` nameOrderId)
  unless deleted $ throwNameOrderError NOEOrderNotDraft

foundBrowserOrder :: NetworkRequestMode -> User -> Int64 -> AccountIndex -> SentFields -> CM (Maybe (NameRequestKey, FoundOrder))
foundBrowserOrder nm user nameOrderId accountIndex SentFields {sfSealed} = do
  key <- orderRequestKey nameOrderId (orderAccount accountIndex)
  nameServiceRequest nm user (Just key) (nameRequestCommand key NCFind) >>= \case
    STPNameOrders {orders} ->
      let sentOrders = filter (\FoundOrder {sealed} -> sealed == sfSealed) orders
       in pure $ (key,) <$> (find (\FoundOrder {phase} -> phase /= PClosed) sentOrders <|> listToMaybe sentOrders)
    r -> nameServiceRefused r

placeBrowserOrder :: User -> StoredNameOrder -> CM ()
placeBrowserOrder user StoredNameOrder {nameOrder = NameOrder {nameOrderId, account = WalletAddress {accountIndex}}, sentOrder} =
  forM_ sentOrder $ \sent ->
    foundBrowserOrder NRMBackground user nameOrderId accountIndex sent >>= \case
      Just (_, FoundOrder {registrationId, phase})
        | phase /= PUnpaid && phase /= PClosed -> do
            now <- liftIO getCurrentTime
            withStore' $ \db -> setNameOrderPlaced db nameOrderId registrationId now
      _ -> pure ()

signNameOrder :: NetworkRequestMode -> User -> NamesDeployment -> NameAccount -> Address -> Text -> RevealLinks -> Word64 -> NameTermsText -> CM (SentFields, DisputeDays -> CM RevealRequest)
signNameOrder nm user deployment account address label links duration terms@NameTermsText {community, termsHash} = do
  g <- asks random
  let r = nameRegistration deployment account label links duration
  sent <- liftIO (orderFields g account r AgreedTerms {communityName = community, termsHash}) >>= either (throwChatError . CEInternalError) pure
  (sent,) <$> revealSigner nm user deployment account address terms r (sfLabelHash sent)

revealSigner :: NetworkRequestMode -> User -> NamesDeployment -> NameAccount -> Address -> NameTermsText -> Registration -> Hex32 -> CM (DisputeDays -> CM RevealRequest)
revealSigner nm user deployment account address terms r labelHash = do
  toSign@(_, asked) <- nameToSign nm user labelHash address
  mapM_ throwNameOrderError $ acceptanceError terms deployment asked
  pure $ \days -> signOrderReveal days deployment account r toSign

sendNameOrder :: NetworkRequestMode -> User -> Int64 -> NameAccount -> NameCommand -> CM (Maybe NameRefusal)
sendNameOrder nm user nameOrderId account command = do
  resp <- tryAllErrors $ do
    key <- orderRequestKey nameOrderId (pure account)
    nameServiceRequest nm user (Just key) (nameRequestCommand key command)
  case resp of
    Right STPNameOrdered {registrationId} -> placed registrationId Nothing
    Right STPNameRegistration {registration = view@RegistrationView {vwId}} -> placed (RegistrationId vwId) (Just view)
    Right STPNameRefused {refusal}
      | nameRefusalFinal refusal -> pure $ Just refusal
      | otherwise -> Nothing <$ logNote ("name order not placed yet: " <> nameRefusalTag refusal)
    Right _ -> Nothing <$ logNote "name order not placed yet: unexpected response"
    Left e -> Nothing <$ logNote ("name order not sent yet: " <> tshow e)
  where
    placed rid view_ = do
      now <- liftIO getCurrentTime
      Nothing <$ withStore' (\db -> setNameOrderPlaced db nameOrderId rid now >> mapM_ (\view -> setNameOrderView db nameOrderId view False now) view_)

acceptanceError :: NameTermsText -> NamesDeployment -> AcceptanceAsked -> Maybe NameOrderError
acceptanceError NameTermsText {community, termsHash} NamesDeployment {namePolicy} AcceptanceAsked {community = askedCommunity, policy, termsHash = askedHash}
  | askedCommunity /= community || askedHash /= termsHash = Just NOETermsNotCurrent
  | policy /= namePolicy = Just NOEDeploymentNotPinned
  | otherwise = Nothing

signOrderReveal :: DisputeDays -> NamesDeployment -> NameAccount -> Registration -> (Word64, AcceptanceAsked) -> CM RevealRequest
signOrderReveal days deployment account r (intentNonce, asked) = do
  serviceNow <- namesNow
  g <- asks random
  liftIO (signReveal g deployment account r days intentNonce asked $ systemSeconds $ addUTCTime revealSeconds serviceNow) >>= either (throwChatError . CEInternalError) pure

storedNameOrder :: StoredNameOrder -> NameOrder
storedNameOrder StoredNameOrder {nameOrder} = nameOrder

nameToSign :: NetworkRequestMode -> User -> Hex32 -> Address -> CM (Word64, AcceptanceAsked)
nameToSign nm user lh ownerAddress =
  nameServiceRequest nm user Nothing STCGetNameToSign {labelHash = lh, owner = ownerAddress} >>= \case
    STPNameToSign {toSign = TSRead {intentNonce, acceptance}} -> pure (intentNonce, acceptance)
    STPNameToSign {} -> throwNameOrderError NOEServiceRefused {refusal = nameRefusalTag NRNameCheckUnavailable, retryAfter = Nothing}
    r -> nameServiceRefused r

data ServiceNamesConfig = ServiceNamesConfig
  { deployment :: NamesDeployment,
    termStart :: UTCTime,
    years :: Int,
    communityYears :: Int,
    disputeDays :: NameDisputeDays
  }

namesConfig :: NetworkRequestMode -> User -> CM ServiceNamesConfig
namesConfig nm user =
  nameServiceRequest nm user Nothing STCGetNamesConfig >>= \case
    STPNamesConfig {now, deployment, termStart, years, communityYears, disputeDays} -> do
      deviceNow <- liftIO getCurrentTime
      offset <- asks namesClockOffset
      atomically $ writeTVar offset $ Just $ diffUTCTime now deviceNow
      pinned <- asks $ namesDeployments . config
      unless (deployment `elem` pinned) $ throwNameOrderError NOEDeploymentNotPinned
      pure ServiceNamesConfig {deployment, termStart, years, communityYears, disputeDays}
    r -> nameServiceRefused r

orderYears :: ServiceNamesConfig -> NameTermsText -> Int -> Int
orderYears ServiceNamesConfig {communityYears} NameTermsText {community} years = if community then communityYears else years

namesNow :: CM UTCTime
namesNow = do
  offset <- fromMaybe 0 <$> (readTVarIO =<< asks namesClockOffset)
  addUTCTime offset <$> liftIO getCurrentTime

orderDuration :: Int -> UTCTime -> UTCTime -> Word64
orderDuration years termStart now = floor $ diffUTCTime (orderTermEnds years termStart now) now

orderTermEnds :: Int -> UTCTime -> UTCTime -> UTCTime
orderTermEnds years termStart now = addUTCTime (fromIntegral years * 365 * nominalDay) (max termStart now)

revealSeconds :: NominalDiffTime
revealSeconds = 7 * nominalDay

systemSeconds :: UTCTime -> SystemSeconds
systemSeconds = RoundedSystemTime . floor . utcTimeToPOSIXSeconds

addressLinkText :: User -> CM Text
addressLinkText user =
  withStore' (\db -> runExceptT $ getUserAddress db user) >>= \case
    Right UserContactLink {shortLinkDataSet = True, connLinkContact = CCLink _ (Just sl)} -> pure $ safeDecodeUtf8 $ strEncode sl
    _ -> throwNameOrderError NOENoAddressLink

orderAccount :: AccountIndex -> CM NameAccount
orderAccount n = do
  entropy <- withStore getWalletEntropy
  g <- asks random
  liftIO (nameAccount g entropy n) >>= either (throwChatError . CEInternalError) pure

orderRequestKey :: Int64 -> CM NameAccount -> CM NameRequestKey
orderRequestKey nameOrderId getAccount = do
  keys <- asks nameRequestKeys
  now <- namesNow
  liftIO (TM.lookupIO nameOrderId keys) >>= \case
    Just key@NameRequestKey {binding = RequestKeyBinding {expires}}
      | bindingLasts now expires -> pure key
    _ -> do
      account <- getAccount
      g <- asks random
      key <- liftIO (bindRequestKey g account [] $ systemSeconds $ addUTCTime bindingSeconds now) >>= either (throwChatError . CEInternalError) pure
      atomically $ TM.insert nameOrderId key keys
      pure key
  where
    bindingSeconds = 3600
    bindingLasts now expires =
      let left = diffUTCTime (roundedToUTCTime expires) now
       in left > 300 && left <= nominalDay

nameRequestCommand :: NameRequestKey -> NameCommand -> StoreServiceCommand
nameRequestCommand NameRequestKey {binding} command = STCNameRequest {nameRequest = NameRequest {binding, command}}

nameServiceRequest :: NetworkRequestMode -> User -> Maybe NameRequestKey -> StoreServiceCommand -> CM StoreServiceResponse
nameServiceRequest nm user key_ request = do
  sendTarget <- chatReadVar currentStoreService >>= maybe (throwNameOrderError NOEServiceNotConfigured) pure
  let purchaseKey = (\NameRequestKey {binding = RequestKeyBinding {key}} -> key) <$> key_
  respBytes <- sendServiceRequestBytes nm user sendTarget Nothing ((\NameRequestKey {privateKey} -> privateKey) <$> key_) StoreServiceRequest {version = currentStoreServiceVersion, purchaseKey, request}
  either (throwNameOrderError . NOEInvalidResponse . T.take 200 . T.filter (not . isControl) . T.pack) pure $ J.eitherDecodeStrict' respBytes

nameServiceRefused :: StoreServiceResponse -> CM a
nameServiceRefused = \case
  STPNameRefused {refusal} -> throwNameOrderError NOEServiceRefused {refusal = nameRefusalTag refusal, retryAfter = refusalRetryAfter refusal}
  STPError {code, retryAfter} -> throwNameOrderError NOEServiceRefused {refusal = storeServiceErrorText code, retryAfter = fromIntegral <$> retryAfter}
  _ -> throwNameOrderError $ NOEInvalidResponse "unexpected response type"
  where
    refusalRetryAfter = \case
      NRRateLimited {retryAfter} -> Just retryAfter
      NRTermsUnavailable {wait = seconds} -> seconds
      _ -> Nothing

nameRefusalTag :: NameRefusal -> Text
nameRefusalTag = \case
  NRUnknown tag _ -> tag
  refusal -> case J.toJSON refusal of
    J.Object o | Just (J.String tag) <- KM.lookup "type" o -> tag
    _ -> "unknown"

nameRefusalFinal :: NameRefusal -> Bool
nameRefusalFinal = \case
  NRInternal -> False
  NRSessionExpired -> False
  NRNameCheckUnavailable -> False
  NRStaleNonce -> False
  NRRateLimited {} -> False
  NRProviderUnavailable -> False
  NRTermsUnavailable {} -> False
  NREditPending -> False
  NRUnknown {} -> False
  _ -> True

throwNameOrderError :: NameOrderError -> CM a
throwNameOrderError = throwChatError . CENameOrderError

startNameOrderWork :: User -> CM' ()
startNameOrderWork User {userId} = do
  ws <- asks nameOrderWorkers
  a <- asks smpAgent
  void $ getAgentWorker "name_order" True a userId ws $ runNameOrderWorker userId

resumeNameOrderWork :: User -> CM ()
resumeNameOrderWork user = do
  now <- liftIO getCurrentTime
  orders <- withStore $ \db -> getNameOrders db user now
  when (any (nameOrderActive . storedNameOrder) orders) $ lift $ startNameOrderWork user

runNameOrderWorker :: UserId -> Worker -> CM ()
runNameOrderWorker userId Worker {doWork} = do
  dues <- newTVarIO M.empty
  scheduled <- newTVarIO Nothing
  forever $ do
    lift $ waitForWork doWork
    void $ atomically $ tryTakeTMVar doWork
    lift waitChatStartedAndActivated
    a <- asks smpAgent
    liftIO $ waitWhileSuspended a
    liftIO $ waitForUserNetwork a
    next <- readNameOrders userId dues `catchAllErrors` \e -> do
      logError $ "name orders: " <> tshow e
      ChatConfig {nameOrderIdleInterval} <- asks config
      Just . addUTCTime nameOrderIdleInterval <$> liftIO getCurrentTime
    forM_ next $ \due -> do
      earlier <- atomically $ stateTVar' scheduled $ \s -> if maybe True (due <) s then (True, Just due) else (False, s)
      when earlier . void . liftIO . forkIO $ do
        now <- getCurrentTime
        threadDelay' $ diffToMicroseconds $ max 1 $ diffUTCTime due now
        atomically $ modifyTVar' scheduled $ \s -> if s == Just due then Nothing else s
        void $ atomically $ tryPutTMVar doWork ()

readNameOrders :: UserId -> TVar (Map Int64 (UTCTime, NominalDiffTime)) -> CM (Maybe UTCTime)
readNameOrders userId dues =
  withStore' (\db -> runExceptT $ getUser db userId) >>= \case
    Left _ -> pure Nothing
    Right user -> readUserNameOrders user dues

readUserNameOrders :: User -> TVar (Map Int64 (UTCTime, NominalDiffTime)) -> CM (Maybe UTCTime)
readUserNameOrders user dues = do
  now <- liftIO getCurrentTime
  serviceNow <- namesNow
  orders <- filter (nameOrderActive . storedNameOrder) <$> withStore (\db -> getNameOrders db user serviceNow)
  ds <- readTVarIO dues
  let dueOf StoredNameOrder {nameOrder = NameOrder {nameOrderId}} = M.lookup nameOrderId ds
      isDue = maybe True ((<= now) . fst) . dueOf
  offset <- readTVarIO =<< asks namesClockOffset
  when (isNothing offset && any isDue orders) $ void $ namesConfig NRMBackground user
  ChatConfig {nameOrderIdleInterval} <- asks config
  next <- forM orders $ \o@StoredNameOrder {nameOrder = NameOrder {nameOrderId}} ->
    (nameOrderId,) <$> case dueOf o of
      Just d@(due, _) | due > now -> pure $ Just d
      d -> readNameOrder user o (snd <$> d) `catchAllErrors` \e -> Just (addUTCTime nameOrderIdleInterval now, nameOrderIdleInterval) <$ logError ("name order: " <> tshow e)
  let next' = [(i, d) | (i, Just d) <- next]
  atomically $ writeTVar dues $ M.fromList next'
  pure $ if null next' then Nothing else Just $ minimum $ map (fst . snd) next'

readNameOrder :: User -> StoredNameOrder -> Maybe NominalDiffTime -> CM (Maybe (UTCTime, NominalDiffTime))
readNameOrder user@User {userId} stored@StoredNameOrder {nameOrder = NameOrder {nameOrderId, stage}, lastView} delay_ = do
  waitsActivation <- case stage of
    NOSSending -> False <$ resendNameOrder user stored
    NOSBrowser {} -> False <$ placeBrowserOrder user stored
    NOSMoving {progress} -> followMove user stored progress
    NOSPlaced {registrationId} -> readPlacedOrder user stored registrationId
    _ -> pure False
  now <- liftIO getCurrentTime
  serviceNow <- namesNow
  (user', StoredNameOrder {nameOrder = order'@NameOrder {stage = stage'}, lastView = lastView'}) <- withStore $ \db -> do
    user' <- getUser db userId
    (user',) <$> getNameOrder db user' serviceNow nameOrderId
  when (stage' /= stage) $ toView $ CEvtNameOrderChanged user' order'
  ChatConfig {nameOrderReadInterval, nameOrderIdleInterval} <- asks config
  let changed = stage' /= stage || (vwVersion <$> lastView') /= (vwVersion <$> lastView)
      delay
        | changed = nameOrderReadInterval
        | otherwise = maybe nameOrderReadInterval (min nameOrderIdleInterval . (2 *)) delay_
  pure $
    if waitsActivation || not (nameOrderActive order')
      then Nothing
      else Just $ case stage' of
        NOSPlaced {registration = RGWaiting {registerAfter}} -> (addUTCTime (max 1 $ diffUTCTime registerAfter serviceNow) now, nameOrderReadInterval)
        _ -> (addUTCTime delay now, delay)

resendNameOrder :: User -> StoredNameOrder -> CM ()
resendNameOrder user stored@StoredNameOrder {nameOrder = NameOrder {nameOrderId, simplexDomain = StrJSON SimplexDomain {domain = label}, account = WalletAddress {accountIndex, address}, kind, terms = NameTermsText {community, termsHash}}, payment, sentOrder, selection, lastView} = case (payment, selection, lastView) of
  (NPCode {code}, _, _) -> resend (\NameDisputeDays {code = codeDays} -> codeDays) $ \order reveal -> maybe NCCodeOrder {order, code, reveal} (\registrationId -> NCSelectName {registrationId, order, reveal}) selection
  (NPPaid {}, Just registrationId, Just RegistrationView {vwDisputeDays}) -> resend (const vwDisputeDays) $ \order reveal -> NCSelectName {registrationId, order, reveal}
  (NPPaid {}, _, _) -> logError $ "name order " <> tshow nameOrderId <> ": a paid order is sent by the page"
  (NPMoved, _, _) -> logError $ "name order " <> tshow nameOrderId <> ": a moved name is sent as its move"
  where
    resend orderDays command = forM_ sentOrder $ \sent@SentFields {sfDuration, sfLabelHash} -> do
      ServiceNamesConfig {deployment = deployment@NamesDeployment {namePolicy}, termStart, disputeDays} <- namesConfig NRMBackground user
      account <- orderAccount accountIndex
      let years = orderKindYears kind
          signed duration = do
            (intentNonce, AcceptanceAsked {policy, nonce}) <- nameToSign NRMBackground user sfLabelHash address
            unless (policy == namePolicy) $ throwNameOrderError NOEDeploymentNotPinned
            let r = nameRegistration deployment account label (storedLinks stored) duration
            (r,) <$> signOrderReveal (orderDays disputeDays) deployment account r (intentNonce, AcceptanceAsked community policy termsHash nonce)
          refuse = mapM_ (refuseSentNameOrder nameOrderId)
      (_, reveal) <- signed sfDuration
      serviceNow <- namesNow
      let duration = orderDuration years termStart serviceNow
      sendNameOrder NRMBackground user nameOrderId account (command sent reveal) >>= \case
        Just NRBadRequest | duration /= sfDuration -> do
          (r, reveal') <- signed duration
          g <- asks random
          sent' <- liftIO (orderFields g account r AgreedTerms {communityName = community, termsHash}) >>= either (throwChatError . CEInternalError) pure
          now <- liftIO getCurrentTime
          whenM (withStore' $ \db -> setNameOrderResent db nameOrderId sent' (orderTermEnds years termStart serviceNow) now) $
            refuse =<< sendNameOrder NRMBackground user nameOrderId account (command sent' reveal')
        refusal_ -> refuse refusal_

data NameOwnership = OwnedByAccount | NotResolved | ResolverNotPinned | OwnedByOther (Maybe SystemSeconds)

nameOwnership :: User -> NameOrder -> CM NameOwnership
nameOwnership user NameOrder {simplexDomain = StrJSON sDomain@SimplexDomain {nameTLD}, account = WalletAddress {address}} = do
  NameResponse {registration} <- withAgent $ \a -> resolveSimplexName a NRMBackground (aUserId user) sDomain
  pinned <- asks $ namesDeployments . config
  pure $ case registration of
    NRRegistered {expires, nameRecord = NameRecord {nrOwner, nrResolver}}
      | not (sameAddress nrOwner address) -> OwnedByOther expires
      | any (\NamesDeployment {tld, resolver} -> tld == nameTLD && sameAddress nrResolver resolver) pinned -> OwnedByAccount
      | otherwise -> ResolverNotPinned
    _ -> NotResolved

readPlacedOrder :: User -> StoredNameOrder -> RegistrationId -> CM Bool
readPlacedOrder user stored@StoredNameOrder {nameOrder = order@NameOrder {nameOrderId, simplexDomain = StrJSON sDomain@SimplexDomain {domain = label}, account = WalletAddress {accountIndex, address}, terms}, payment, sentOrder, lastView, shown} registrationId = do
  view_ <- case lastView of
    Just view@RegistrationView {vwPhase = PVRegistered {}} -> pure $ Just view
    _ -> readView
  case view_ of
    Nothing -> pure False
    Just RegistrationView {vwPhase = PVClosed {closedBy}}
      | closedBy /= ICReversed,
        NPPaid {} <- payment -> do
          now <- liftIO getCurrentTime
          False <$ withStore' (\db -> setNameOrderBrowserAgain db nameOrderId now)
    Just view -> do
      claim <- case vwPhase view of
        PVRegistered {expiresAt} | not shown -> ownedNameClaim expiresAt
        _ -> pure $ if shown then ClaimSet else ClaimNotSet
      now <- liftIO getCurrentTime
      withStore' $ \db -> setNameOrderView db nameOrderId view (claim == ClaimSet) now
      pure $ claim == ClaimWaitsActivation
  where
    ownedNameClaim expiresAt =
      claimWaitsActivation user order >>= \case
        True -> pure ClaimWaitsActivation
        False ->
          nameOwnership user order >>= \case
            OwnedByAccount -> claimName user order
            NotResolved -> pure ClaimNotSet
            ResolverNotPinned -> ClaimNotSet <$ logError ("name order " <> tshow nameOrderId <> ": the lookup's resolver is not pinned")
            OwnedByOther expires
              | expires == Just expiresAt -> do
                  now <- liftIO getCurrentTime
                  ClaimNotSet <$ withStore' (\db -> setPlacedNameOrderRefused db nameOrderId "owned_by_other" now)
              | otherwise -> ClaimNotSet <$ logNote ("name order " <> tshow nameOrderId <> ": the lookup names another owner, with another expiry")
    readView = do
      key <- orderRequestKey nameOrderId (orderAccount accountIndex)
      view <- nameRegistrationCommand NRMBackground user nameOrderId key NCReadRegistration {registrationId, seenVersion = Nothing}
      case vwPhase view of
        PVCommitted {signature = SLapsed} -> Just <$> nameRegistrationCommand NRMBackground user nameOrderId key NCRetry {registrationId}
        PVCommitted {signature = SAwaiting {toSign = TSRead {intentNonce, acceptance}}} -> revealAgain key view (intentNonce, acceptance)
        PVFailed {reason = FRUnread} -> maybe (pure $ Just view) (\SentFields {sfLabelHash} -> revealAgain key view =<< nameToSign NRMBackground user sfLabelHash address) sentOrder
        _ -> pure $ Just view
    revealAgain key view@RegistrationView {vwDisputeDays} toSign@(_, asked) = do
      ServiceNamesConfig {deployment = deployment@NamesDeployment {chainId}} <- namesConfig NRMBackground user
      case (acceptanceError terms deployment asked, sentOrder) of
        (Nothing, Just sent) -> Just <$> revealNameOrder NRMBackground user nameOrderId key accountIndex label (storedLinks stored) deployment registrationId sent vwDisputeDays toSign
        (Just NOETermsNotCurrent, _) -> do
          askedTerms@NameTermsText {community, termsHash} <- readNameTerms NRMBackground user chainId sDomain
          let AcceptanceAsked {community = askedCommunity, termsHash = askedHash} = asked
          if community == askedCommunity && termsHash == askedHash
            then do
              now <- liftIO getCurrentTime
              withStore' $ \db -> setNameOrderTermsAsked db nameOrderId askedTerms now
            else logNote $ "name order " <> tshow nameOrderId <> ": the terms read are not the terms asked yet"
          pure $ Just view
        (Just e, _) -> throwNameOrderError e
        (Nothing, Nothing) -> pure $ Just view

nameRegistrationCommand :: NetworkRequestMode -> User -> Int64 -> NameRequestKey -> NameCommand -> CM RegistrationView
nameRegistrationCommand nm user nameOrderId key command =
  nameServiceRequest nm user (Just key) (nameRequestCommand key command) >>= \case
    STPNameRegistration {registration} -> pure registration
    r@STPNameRefused {refusal = NRBadRequest} -> do
      asks namesClockOffset >>= atomically . (`writeTVar` Nothing)
      asks nameRequestKeys >>= atomically . TM.delete nameOrderId
      nameServiceRefused r
    r -> nameServiceRefused r

revealNameOrder :: NetworkRequestMode -> User -> Int64 -> NameRequestKey -> AccountIndex -> Text -> RevealLinks -> NamesDeployment -> RegistrationId -> SentFields -> DisputeDays -> (Word64, AcceptanceAsked) -> CM RegistrationView
revealNameOrder nm user nameOrderId key accountIndex label links deployment registrationId SentFields {sfDuration} days toSign = do
  account <- orderAccount accountIndex
  let r = nameRegistration deployment account label links sfDuration
  reveal <- signOrderReveal days deployment account r toSign
  nameRegistrationCommand nm user nameOrderId key NCReveal {registrationId, reveal}

signNameOrderAgain :: NetworkRequestMode -> User -> Int64 -> Hex32 -> CM NameOrder
signNameOrderAgain nm user@User {viewPwdHash} nameOrderId shownHash = do
  when (isJust viewPwdHash) $ throwNameOrderError NOEHiddenProfile
  serviceNow <- namesNow
  stored@StoredNameOrder {nameOrder = NameOrder {simplexDomain = StrJSON SimplexDomain {domain = label}, account = WalletAddress {accountIndex, address}, stage}, sentOrder, lastView} <-
    withStore $ \db -> getNameOrder db user serviceNow nameOrderId
  (registrationId, askedTerms@NameTermsText {termsHash}, sent@SentFields {sfLabelHash}, RegistrationView {vwDisputeDays}) <- case (stage, sentOrder, lastView) of
    (NOSPlaced {registrationId, registration = RGSignAgain {terms}}, Just sent, Just view) -> pure (registrationId, terms, sent, view)
    _ -> throwNameOrderError NOESignatureNotAsked
  unless (shownHash == termsHash) $ throwNameOrderError NOETermsNotCurrent
  ServiceNamesConfig {deployment} <- namesConfig nm user
  toSign@(_, asked) <- nameToSign nm user sfLabelHash address
  mapM_ throwNameOrderError $ acceptanceError askedTerms deployment asked
  now <- liftIO getCurrentTime
  accepted <- withStore' $ \db -> setNameOrderTermsAccepted db nameOrderId askedTerms now
  unless accepted $ throwNameOrderError NOESignatureNotAsked
  key <- orderRequestKey nameOrderId (orderAccount accountIndex)
  view <- revealNameOrder nm user nameOrderId key accountIndex label (storedLinks stored) deployment registrationId sent vwDisputeDays toSign
  now' <- liftIO getCurrentTime
  withStore' $ \db -> setNameOrderView db nameOrderId view False now'
  lift $ startNameOrderWork user
  serviceNow' <- namesNow
  storedNameOrder <$> withStore (\db -> getNameOrder db user serviceNow' nameOrderId)

data CodeName = CodeName
  { cnWallet :: NameCodeWallet,
    cnOrder :: FoundOrder,
    cnDomain :: SimplexDomain,
    cnExpires :: UTCTime,
    cnOpens :: NameCodeOpens
  }

codeName :: NetworkRequestMode -> User -> NameOwnerCode -> CM CodeName
codeName nm user code = do
  g <- asks random
  wallet@NameCodeWallet {codeKey, codeAddress, codeSeed} <- liftIO (nameCodeWallet g code) >>= either (throwChatError . CEInternalError) pure
  serviceNow <- namesNow
  key <- liftIO (bindKeyRequestKey g codeKey codeAddress [NCTFind] $ systemSeconds $ addUTCTime 3600 serviceNow) >>= either (throwChatError . CEInternalError) pure
  found <-
    nameServiceRequest nm user (Just key) (nameRequestCommand key NCFind) >>= \case
      STPNameOrders {orders} -> pure orders
      r -> nameServiceRefused r
  ServiceNamesConfig {deployment = NamesDeployment {tld}} <- namesConfig nm user
  opened <- fmap catMaybes . forM [o | o@FoundOrder {phase = PRegistered} <- found] $ \o@FoundOrder {labelHash = Hex32 lh, sealed} ->
    liftIO (unsealOrder codeSeed sealed) <&> \case
      Just SealedOrder {label} | SN.labelHash label == LabelHash lh -> Just (o, label)
      _ -> Nothing
  (order, label) <- maybe (throwNameOrderError NOENameCodeHoldsNoName) pure $ listToMaybe $ sortOn (\(FoundOrder {createdAt}, _) -> Down createdAt) opened
  let sDomain = SimplexDomain {nameTLD = tld, domain = label, subDomain = []}
  NameResponse {registration} <- withAgent $ \a -> resolveSimplexName a nm (aUserId user) sDomain
  case registration of
    NRRegistered {expires = Just expires, nameRecord = NameRecord {nrOwner, nrSimplexContact, nrSimplexChannel}}
      | sameAddress nrOwner codeAddress -> do
          opens <- codeNameOpens nrSimplexContact nrSimplexChannel
          pure CodeName {cnWallet = wallet, cnOrder = order, cnDomain = sDomain, cnExpires = roundedToUTCTime expires, cnOpens = opens}
    _ -> throwNameOrderError NOENameCodeHoldsNoName
  where
    codeNameOpens contactLinks channelLinks = do
      cxt <- chatStoreCxt
      withStore' $ \db -> do
        address_ <- runExceptT $ getUserAddress db user
        channel_ <- maybe (pure Nothing) (getGroupInfoViaUserTarget db cxt user . CTLink . serverShortLink) $ firstNameLink CCTChannel channelLinks
        pure $ case (address_, channel_) of
          (Right UserContactLink {shortLinkDataSet = True, connLinkContact = CCLink _ (Just sl)}, _) | nameResolvesTo sl contactLinks -> NCOAddress
          (_, Just (_, GroupInfo {groupId})) -> NCOChannel {groupId}
          _
            | not (null contactLinks) -> NCOAnotherAddress
            | not (null channelLinks) -> NCOAnotherChannel
            | otherwise -> NCONothing

sameAddress :: Text -> Address -> Bool
sameAddress t a = T.toLower t == T.toLower (safeDecodeUtf8 $ strEncode a)

checkMovedName :: NetworkRequestMode -> User -> NameOwnerCode -> CM NameMoveCheck
checkMovedName nm user code = do
  CodeName {cnOrder = FoundOrder {registrationId}, cnDomain, cnExpires, cnOpens} <- codeName nm user code
  ServiceNamesConfig {deployment = NamesDeployment {chainId}} <- namesConfig nm user
  terms <- readNameTerms nm user chainId cnDomain
  pure NameMoveCheck {codeShown = shownNameCode $ formatNameOwnerCode code, simplexDomain = StrJSON cnDomain, termEnds = cnExpires, opens = cnOpens, registrationId, terms}

moveSeconds :: NominalDiffTime
moveSeconds = nominalDay

moveName :: NetworkRequestMode -> User -> NameOwnerCode -> Hex32 -> CM NameOrder
moveName nm user@User {viewPwdHash} code shownHash = do
  when (isJust viewPwdHash) $ throwNameOrderError NOEHiddenProfile
  CodeName {cnWallet = NameCodeWallet {codeKey, codeAddress}, cnOrder = FoundOrder {registrationId, labelHash = Hex32 lh}, cnDomain, cnExpires, cnOpens} <- codeName nm user code
  opens <- case cnOpens of
    NCOAddress -> pure NOAddress
    NCOChannel {groupId} -> pure NOChannel {groupId}
    _ -> throwNameOrderError NOENameOpensNoOwnChat
  ServiceNamesConfig {deployment = deployment@NamesDeployment {chainId}} <- namesConfig nm user
  terms@NameTermsText {termsHash} <- readNameTerms nm user chainId cnDomain
  unless (shownHash == termsHash) $ throwNameOrderError NOETermsNotCurrent
  RevealLinks {contact = contactLink, channel = channelLink} <- openedLinks user opens
  g <- asks random
  accountIndex <- withStore $ \db -> do
    ensureWallet g db
    WalletInfo {nextAccountIndex} <- getWalletInfo db user
    either (throwError . SEInternalError) pure $ mkAccountIndex nextAccountIndex
  account@NameAccount {account = WalletAddress {address}} <- orderAccount accountIndex
  toSign@MoveToSign {acceptance = asked} <-
    nameServiceRequest nm user Nothing STCGetNameMove {labelHash = Hex32 lh, from = codeAddress, to = address} >>= \case
      STPNameMoveToSign {moveToSign} -> pure moveToSign
      r -> nameServiceRefused r
  mapM_ throwNameOrderError $ acceptanceError terms deployment asked
  serviceNow <- namesNow
  move <- liftIO (signMove g deployment codeKey codeAddress account (LabelHash lh) toSign $ systemSeconds $ addUTCTime moveSeconds serviceNow) >>= either (throwChatError . CEInternalError) pure
  now <- liftIO getCurrentTime
  let moved = MovedName {simplexDomain = cnDomain, opens, contactLink, channelLink, termEnds = cnExpires, terms, registrationId, move, codeShown = shownNameCode $ formatNameOwnerCode code}
  nameOrderId <- withStore $ \db -> do
    walletAccountId <- createAccountAt db user accountIndex
    createMovedName db user walletAccountId address moved now
  void $ relayNameMove nm user nameOrderId move
  lift $ startNameOrderWork user
  serviceNow' <- namesNow
  storedNameOrder <$> withStore (\db -> getNameOrder db user serviceNow' nameOrderId)

relayNameMove :: NetworkRequestMode -> User -> Int64 -> NameMove -> CM (Maybe NameMoveProgress)
relayNameMove nm user nameOrderId move =
  tryAllErrors (nameServiceRequest nm user Nothing STCMoveName {move}) >>= \case
    Right STPNameMoved {move = NameMoveView {stage}} -> case stage of
      NMSReleased -> progressed NMPReleased
      NMSMoving -> progressed NMPMoving
      NMSMoved -> progressed NMPMoved
      NMSRefused {reason} -> Nothing <$ refused reason
    Right STPNameRefused {refusal}
      | nameRefusalFinal refusal -> Nothing <$ refused (nameRefusalTag refusal)
      | otherwise -> Nothing <$ logNote ("name move not relayed yet: " <> nameRefusalTag refusal)
    Right _ -> Nothing <$ logNote "name move not relayed yet: unexpected response"
    Left e -> Nothing <$ logNote ("name move not sent yet: " <> tshow e)
  where
    progressed progress = do
      now <- liftIO getCurrentTime
      Just progress <$ withStore' (\db -> setNameMoveProgress db nameOrderId progress now)
    refused reason = do
      now <- liftIO getCurrentTime
      withStore' $ \db -> setMovingNameRefused db nameOrderId reason now

followMove :: User -> StoredNameOrder -> NameMoveProgress -> CM Bool
followMove user StoredNameOrder {nameOrder = order@NameOrder {nameOrderId}, move} progress = do
  progress' <- case (progress, move) of
    (NMPMoved, _) -> pure $ Just NMPMoved
    (_, Just mv) -> relayNameMove NRMBackground user nameOrderId mv
    (_, Nothing) -> pure Nothing
  case progress' of
    Just NMPMoved ->
      nameOwnership user order >>= \case
        OwnedByAccount ->
          claimName user order >>= \case
            ClaimSet -> do
              now <- liftIO getCurrentTime
              False <$ withStore' (\db -> setMovedNamePlaced db nameOrderId now)
            ClaimNotSet -> pure False
            ClaimWaitsActivation -> pure True
        NotResolved -> pure False
        ResolverNotPinned -> False <$ logError ("name order " <> tshow nameOrderId <> ": the lookup's resolver is not pinned")
        OwnedByOther _ -> False <$ logNote ("name order " <> tshow nameOrderId <> ": the lookup names the previous owner of the moved name yet")
    _ -> pure False

refuseSentNameOrder :: Int64 -> NameRefusal -> CM ()
refuseSentNameOrder nameOrderId refusal = do
  now <- liftIO getCurrentTime
  withStore' $ \db -> setSentNameOrderRefused db nameOrderId (nameRefusalTag refusal) now

data NameClaim = ClaimSet | ClaimNotSet | ClaimWaitsActivation
  deriving (Eq)

claimWaitsActivation :: User -> NameOrder -> CM Bool
claimWaitsActivation User {userId} NameOrder {opens} = case opens of
  NONothing -> pure False
  NOChannelDeleted -> pure False
  _ -> maybe True (\User {userId = activeUserId} -> activeUserId /= userId) <$> (readTVarIO =<< asks currentUser)

claimName :: User -> NameOrder -> CM NameClaim
claimName user@User {userId} order@NameOrder {simplexDomain = StrJSON domain, opens} = case opens of
  NONothing -> pure ClaimSet
  NOChannelDeleted -> pure ClaimSet
  NOAddress -> claimed $ pure $ APISetUserDomain userId $ Just $ StrJSON domain
  NOChannel {groupId} -> claimed $ channelClaim user groupId $ Just domain
  where
    claimed command =
      claimWaitsActivation user order >>= \case
        True -> pure ClaimWaitsActivation
        False -> do
          cxt <- chatStoreCxt
          (ClaimSet <$ (processChatCommand cxt NRMBackground =<< command))
            `catchAllErrors` \e -> ClaimNotSet <$ logNote ("name claim not set yet: " <> tshow e)

channelClaim :: User -> Int64 -> Maybe SimplexDomain -> CM ChatCommand
channelClaim user groupId domain_ = do
  cxt <- chatStoreCxt
  GroupInfo {groupProfile = GroupProfile {publicGroup}} <- withStore $ \db -> getGroupInfo db cxt user groupId
  let access = fromMaybe PublicGroupAccess {groupWebPage = Nothing, groupDomainClaim = Nothing, domainWebPage = False, allowEmbedding = False} (publicGroup >>= publicGroupAccess)
  pure $ APISetPublicGroupAccess groupId access {groupDomainClaim = mkDomainClaim <$> domain_}

-- | The only clock badge code reads, so a test can move the client and the service together.
badgeNow :: CM UTCTime
badgeNow = asks (badgeCurrentTime . config) >>= liftIO

-- | A signal carries nothing: each pass derives its work from stored state, so a signal lost or
-- duplicated changes no outcome.
startBadgeWork :: User -> CM' ()
startBadgeWork user = whenM (isJust <$> chatReadVar' currentStoreService) $ void $ getBadgeWorker user

-- | Sent off the shared request moment, so only a build for a dev store service may send it.
requestBadgeNow :: User -> CM ChatResponse
requestBadgeNow user@User {userId} = do
  unlessM (asks $ badgeDevRequests . config) $ throwCmdError "/_badge request is only available in builds for a dev store service"
  withStore' (`getUserBadgePurchase` user) >>= \case
    Just p@UserBadgePurchase {shown = True} -> do
      badgeNow >>= requestBadgeIssue userId p >>= \case
        Right (_, Just SSEnded) -> void $ retireBadge user p
        _ -> pure ()
      lift $ startBadgeWork user
      badgeStateResponse user
    _ -> throwCmdError "no badge is shown"

-- | Exactly one caller starts the thread and the rest wait for it: the lookup and the create cannot
-- be one transaction, because starting a thread is not STM.
getBadgeWorker :: User -> CM' BadgeWorker
getBadgeWorker User {userId} = do
  ws <- asks badgeWorkers
  seq' <- asks badgeSeq
  now <- liftIO getCurrentTime
  withGetSessVar' seq' userId ws now startWorker signalWorker
  where
    startWorker v = do
      badgeWork <- newEmptyTMVarIO
      badgeWorkerAsync <- async $ void $ runExceptT $ runBadgeWorker userId badgeWork
      let w = BadgeWorker {badgeWorkerAsync, badgeWork}
      w <$ atomically (putTMVar (sessionVar v) w)
    signalWorker v = do
      w <- atomically $ readTMVar $ sessionVar v
      w <$ atomically (void $ tryPutTMVar (badgeWork w) ())

-- | The alert last raised, so it is not repeated on every pass. The snooze is in the key because
-- kind and episode do not change when it lapses: the alert would match and stay silent until a restart.
type BadgeOccurrence = (BadgeAlertKind, Text, Maybe UTCTime)

-- | Nothing ends a pass, so a persistent fault is one attempt per stall interval rather than a hot
-- loop: every error returns a wake, and the wait is outside the retries.
runBadgeWorker :: UserId -> TMVar () -> CM ()
runBadgeWorker userId badgeWork = do
  emitted <- newTVarIO Nothing
  ri <- asks $ badgeRetryInterval . config
  forever $ do
    at_ <- withRetryInterval ri $ \delay loop -> do
      lift waitChatStartedAndActivated
      now <- badgeNow
      updateUserBadge userId emitted now `catchAllErrors` retryBadgeError userId delay loop
    now <- badgeNow
    liftIO $ waitBadgeWake badgeWork now at_

-- | Records the wake before waiting it out, so the state the apps hold carries the next attempt
-- however the pass ended.
retryBadgeError :: UserId -> Int64 -> CM (Maybe UTCTime) -> ChatError -> CM (Maybe UTCTime)
retryBadgeError userId delay loop e = do
  eToView e
  now <- badgeNow
  let retrying = badgeErrorRetry e
      at = (if retrying then fromIntegral delay / 1000000 else badgeStalledInterval) `addUTCTime` now
  badgeNextWakeChanged userId at
  if retrying then loop else pure (Just at)

-- | Runs in the worker's error handler, so its own errors are reported and dropped: a throw here
-- would end the worker.
badgeNextWakeChanged :: UserId -> UTCTime -> CM ()
badgeNextWakeChanged userId at = (`catchAllErrors` eToView) $ do
  user <- withStore $ \db -> getUser db userId
  written <- withStore' $ \db -> do
    p_ <- getUserBadgePurchase db user
    forM p_ $ \UserBadgePurchase {badgePurchaseId} -> setBadgeNextWake db badgePurchaseId (Just at)
  when (isJust written) $ toView . CEvtBadgeChanged user =<< getUserBadgeState user

-- | The signal is taken only by the wait that reports it - the take and the timer read are one
-- transaction. now is the badge clock, so the remaining time counts down rather than re-reading it.
waitBadgeWake :: TMVar () -> UTCTime -> Maybe UTCTime -> IO ()
waitBadgeWake badgeWork now = \case
  Nothing -> atomically $ takeTMVar badgeWork
  Just at -> waitFor $ diffToMicroseconds $ min badgeMaxWake $ diffUTCTime at now
  where
    waitFor time
      | time <= 0 = pure ()
      | otherwise = do
          let maxWait = min time $ fromIntegral (maxBound :: Int)
          timer <- registerDelay $ fromIntegral maxWait
          signalled <- atomically $ do
            w <- tryTakeTMVar badgeWork
            fired <- readTVar timer
            unless (isJust w || fired) retry
            pure $ isJust w
          unless signalled $ waitFor $ time - maxWait

-- | Bounds the wait: a paidThrough far enough out would overflow the microsecond conversion,
-- wrap negative and spin the worker. Longer than any entitlement, so no real wake is early.
badgeMaxWake :: NominalDiffTime
badgeMaxWake = 100 * 365 * nominalDay

startStoreReceiptWork :: User -> CM ()
startStoreReceiptWork User {userId} = do
  now <- badgeNow
  held <- withStore' $ \db -> getNextHeldStoreReceipt db userId now
  when (either (const False) isJust held) $ lift $ resumeStoreReceiptWork userId

resumeStoreReceiptWork :: UserId -> CM' ()
resumeStoreReceiptWork userId = do
  ws <- asks storeReceiptWorkers
  a <- asks smpAgent
  void $ getAgentWorker "store_receipt" True a userId ws $ runStoreReceiptWorker a userId

runStoreReceiptWorker :: AgentClient -> UserId -> Worker -> CM ()
runStoreReceiptWorker a userId Worker {doWork} = do
  scheduled <- newTVarIO S.empty
  forever $ do
    lift $ waitForWork doWork
    withWork_ a doWork (getDueReceipt scheduled) $ \case
      BadgeReceiptRecord {receiptId, status = RSHeld {stash, invoiceId, payment, retryDelay, holdKind}} -> creditStoreReceipt a userId receiptId stash invoiceId payment retryDelay holdKind
      BadgeReceiptRecord {receiptId} -> notHeld receiptId
  where
    getDueReceipt scheduled = do
      now <- badgeNow
      withStore' (\db -> getNextHeldStoreReceipt db userId now) >>= \case
        Right (Just r@BadgeReceiptRecord {receiptId, status = RSHeld {nextAttemptAt}}) ->
          if nextAttemptAt <= now
            then pure $ Right (Just r)
            else Right Nothing <$ scheduleReceipt scheduled receiptId (diffUTCTime nextAttemptAt now)
        Right (Just BadgeReceiptRecord {receiptId}) -> Right Nothing <$ notHeld receiptId
        r -> pure r
    -- getNextHeldStoreReceipt reads held rows only, so this says its query and its result type disagree
    notHeld receiptId = eToView $ ChatError $ CEInternalError $ "store receipt " <> show receiptId <> " is not held"
    scheduleReceipt scheduled receiptId delay = do
      new <- atomically $ stateTVar' scheduled $ \ids -> (S.notMember receiptId ids, S.insert receiptId ids)
      when new . void . liftIO . forkIO $ do
        threadDelay' $ diffToMicroseconds delay
        atomically $ modifyTVar' scheduled $ S.delete receiptId
        void $ atomically $ tryPutTMVar doWork ()

data StoreReceiptOutcome = SROCredited (Maybe User) | SRORefused BadgeIssueFailure | SRORetry | SRODeferred

-- | Under the owner's badge lock, which keeps a profile's requests to the service serial.
creditStoreReceipt :: AgentClient -> UserId -> Int64 -> BadgeStash -> Maybe Text -> Text -> Maybe Int64 -> StoreHoldKind -> CM ()
creditStoreReceipt a userId receiptId stash@BadgeStash {masterKey} invoiceId_ payment retryDelay holdKind = do
  ChatConfig {badgeRetryInterval = ri, badgeConsecutiveRetries} <- asks config
  withRetryIntervalCount (maybe ri (\d -> ri {initialInterval = d, increaseAfter = 0}) retryDelay) $ \n delay loop -> do
    liftIO $ waitWhileSuspended a
    liftIO $ waitForUserNetwork a
    -- decided under the lock and acted on outside it: the retry sleeps, and announcing takes the chat lock
    outcome <- withEntityLock "badgePurchase" (CLBadgeUser userId) $
      -- a Restore takes a held record without this lock, so one it took since it was read is left to its new owner's worker
      ifM (not <$> withStore' (\db -> storeReceiptHeldFor db receiptId userId holdKind)) (pure SRODeferred) $
        if holdKind == SHKTransfer
          -- before the stash lookup: the record still links the purchase its payment moves from
          then credit ri delay transferCmd
          else
            withStore' (`getStashBadgePurchase` stash) >>= \case
              -- before the resume, which settles any record whose purchase is shown
              Just purchaseId | holdKind == SHKTierChange -> changeTier ri delay purchaseId
              Just purchaseId -> resume ri delay purchaseId
              Nothing -> credit ri delay purchaseCmd
    -- the invoice id is the app's only key to the store transaction, so without one nothing is emitted and its sweep finishes it
    case outcome of
      SROCredited present_ -> do
        user <- withStore $ \db -> getUser db userId
        toView . CEvtBadgeChanged user =<< getUserBadgeState user
        forM_ invoiceId_ $ toView . CEvtStorePurchaseCredited user
        -- last, so a failed broadcast cannot lose the settlement
        mapM_ presentUserBadgeToContacts present_
      SRORefused failure -> forM_ invoiceId_ $ \invoiceId -> do
        user <- withStore (`getUser` userId)
        toView $ CEvtStorePurchaseRefused user invoiceId failure
      SRORetry | n + 1 < badgeConsecutiveRetries -> loop
      _ -> pure ()
  where
    credit ri delay cmd =
      tryAllErrors (attempt cmd) >>= \answer -> serviceAnswered ri delay refuse (failed ri delay) answer $ \(present_, _) -> pure $ SROCredited present_
    -- retried takes only a service error that is not a refusal: a thrown error is recorded as a failure as it is
    serviceAnswered :: RetryInterval -> Int64 -> (BadgeIssueFailure -> CM StoreReceiptOutcome) -> (BadgeIssueFailure -> Maybe Word32 -> CM StoreReceiptOutcome) -> Either ChatError (Either (StoreServiceErrorCode, Maybe Word32) r) -> (r -> CM StoreReceiptOutcome) -> CM StoreReceiptOutcome
    serviceAnswered ri delay refused retried answer answered = case answer of
      Left e -> failed ri delay (badgeIssueFailure e) Nothing
      Right (Left (code, retryAfter))
        | storeReceiptRefused code -> refused $ serviceFailure code retryAfter
        | otherwise -> retried (serviceFailure code retryAfter) retryAfter
      Right (Right r) -> answered r
    purchaseCmd payment' = STCPurchaseBadge {masterKey, payment = payment', upgrade = Nothing}
    transferCmd payment' = STCTransferBadge {masterKey, payment = payment'}
    attempt cmd = do
      user <- withStore $ \db -> getUser db userId
      refuseWhileBadgeHeld user
      sendTarget <- requireStoreService
      payment' <- maybe (throwChatError $ CEInternalError "held store payment does not decode") pure $ decodeJSON payment
      requestBadgeStash NRMBackground user sendTarget stash (cmd payment')
    -- a held record whose keys already fund a purchase is a resume of that retired subscription, checked before every send
    resume ri delay purchaseId = do
      user <- withStore $ \db -> getUser db userId
      p_ <- withStore' (`getBadgePurchase` purchaseId)
      newest_ <- withStore' (`getUserBadgePurchase` user)
      movedOut <- withStore' (`purchaseMovedOut` purchaseId)
      now <- badgeNow
      let isNewest = maybe False (\UserBadgePurchase {badgePurchaseId} -> badgePurchaseId == purchaseId) newest_
      case p_ of
        Just UserBadgePurchase {shown = True} -> SROCredited Nothing <$ withStore' (`settleStoreReceipt` receiptId)
        -- the service answers a payment moved to another key ended, so a resume of it never succeeds
        _ | movedOut -> setAside
        Just p@UserBadgePurchase {purchaseKind = PKSubscription _}
          | isNewest, Just hold <- resumeHold now =<< decodeJSON payment -> resumeIssue ri delay user p hold now
        _ -> refuse receiptInvalid
    resumeIssue ri delay user p@UserBadgePurchase {badgePurchaseId} hold now = do
      answer <- tryAllErrors $ requireStoreService >>= \sendTarget -> sendBadgeIssue sendTarget userId p STCIssueBadge (recordBadgeIssueFailure p) now
      answeredAt <- badgeNow
      -- a charge the service does not grant, as a revoked one, stops holding the profile once its hold ends
      let notCredited failure retryAfter = case hold of
            RHPurchasedAt purchasedAt | resumeHoldEnded answeredAt purchasedAt -> refuse receiptInvalid
            RHAttempts -> failedHeld ri delay failure retryAfter
            _ -> failed ri delay failure retryAfter
      serviceAnswered ri delay refuse notCredited answer $ \(balance, stored) ->
        withStore' (`getLatestIssuedCredential` badgePurchaseId) >>= \case
          -- the answer told this device of a move elsewhere, which no later attempt undoes
          _ | paymentMovedOut balance -> setAside
          Just cred@(BadgeCredential _ _ _ info)
            | L.paidThrough balance > answeredAt && credentialExpiry cred > answeredAt && stored /= Just SSEnded -> do
                user' <- withStore $ \db -> do
                  liftIO $ showChargedPurchase db user receiptId badgePurchaseId stored
                  setUserBadge db user (Just $ OwnBadge cred (mkBadgeStatus answeredAt (Just True) info))
                lift $ startBadgeWork user'
                pure $ SROCredited (Just user')
          -- the service's own check interval
          _ -> notCredited BIFServiceError {code = STEPaymentPending, retryable = True} (Just 3600)
    -- Settles with nothing to announce: a charge expired or no newer than the last one credited, or to a tier that is not
    -- higher, the renewal check grants the change, and a badge no longer shown is resumed by the charge's next hand-over.
    changeTier ri delay purchaseId = do
      user <- withStore $ \db -> getUser db userId
      p_ <- withStore' (`getBadgePurchase` purchaseId)
      lastChargeAt_ <- withStore' (`getLastChargeCreditAt` purchaseId)
      now <- badgeNow
      case (p_, decodeJSON payment) of
        (Just p@UserBadgePurchase {badgeType, shown = True}, Just payment')
          | Just tier <- tierChangeCharge now lastChargeAt_ payment', raisesTier badgeType tier -> upgradeIssue ri delay user p payment' tier now
        _ -> setAside
    -- the receipt's failures are recorded on the record, not as the purchase's failed renewal, as the badge shown still covers
    upgradeIssue ri delay user p@UserBadgePurchase {badgePurchaseId} payment' tier now = do
      failure_ <- newTVarIO Nothing
      let upgradeCmd balance = STCUpgradeBadgeSubscription {payment = payment', balance}
      answer <- tryAllErrors $ requireStoreService >>= \sendTarget -> sendBadgeIssue sendTarget userId p upgradeCmd (atomically . writeTVar failure_ . Just) now
      answeredAt <- badgeNow
      recorded_ <- readTVarIO failure_
      let refusedInSilence failure = SRODeferred <$ withStore' (\db -> refuseStoreReceipt db receiptId payment failure)
      serviceAnswered ri delay refusedInSilence (failedHeld ri delay) answer $ \case
        _ | Just failure <- recorded_ -> failedHeld ri delay failure Nothing
        (_, stored) ->
          withStore' (`getLatestIssuedCredential` badgePurchaseId) >>= \case
            Just cred@(BadgeCredential _ _ _ info@BadgeInfo {badgeType = issuedType})
              | issuedType == tier && credentialExpiry cred > answeredAt && stored /= Just SSEnded -> do
                  user' <- withStore $ \db -> do
                    liftIO $ showChargedPurchase db user receiptId badgePurchaseId stored
                    setUserBadge db user (Just $ OwnBadge cred (mkBadgeStatus answeredAt (Just True) info))
                  lift $ startBadgeWork user'
                  pure $ SROCredited (Just user')
            _ -> failedHeld ri delay BIFServiceError {code = STEPaymentPending, retryable = True} (Just 3600)
    -- out of attempts, the record is set aside without a refusal, so the next hand-over holds it again;
    -- this attempt's failure is not recorded yet, so it is counted here
    failedHeld ri delay failure retryAfter = do
      attempts <- withStore' (`getStoreReceiptFailures` receiptId)
      if attempts + 1 >= heldChargeAttempts
        then setAside
        else failed ri delay failure retryAfter
    setAside = SRODeferred <$ withStore' (`settleStoreReceipt` receiptId)
    receiptInvalid = BIFServiceError {code = STEReceiptInvalid, retryable = False}
    -- a payment adopted while this one was with the service stays held and is sent next, so nothing is announced
    refuse failure = do
      refused <- withStore' $ \db -> refuseStoreReceipt db receiptId payment failure
      pure $ if refused then SRORefused failure else SRODeferred
    serviceFailure code retryAfter = BIFServiceError {code = boundedServiceErrorCode code, retryable = isJust retryAfter}
    failed ri delay failure retryAfter = do
      now <- badgeNow
      let (retryIn, outcome)
            | isJust retryAfter = (badgeRetryAfter ri retryAfter, SRODeferred)
            -- a buyer is waiting, so unlike a renewal a failure that can clear on its own never waits the day
            | badgeFailureTransient failure = (fromIntegral delay / 1000000, SRORetry)
            | otherwise = (badgeStalledInterval, SRODeferred)
      withStore' $ \db -> recordStoreReceiptFailure db receiptId payment (nextRetryDelay 0 delay ri) (retryIn `addUTCTime` now) failure
      pure outcome

-- | Retire what has ended, renew what is due, then report the next wake. Waking early, late or not
-- at all changes only timing: each run reads stored state and works out what to do.
updateUserBadge :: UserId -> TVar (Maybe BadgeOccurrence) -> UTCTime -> CM (Maybe UTCTime)
updateUserBadge userId emitted now = do
  user <- withStore $ \db -> getUser db userId
  withStore' (`getUserBadgePurchase` user) >>= \case
    Nothing -> pure Nothing
    Just p@UserBadgePurchase {badgePurchaseId, purchaseKind, nextWakeAt, unrenewedRun} ->
      withStore' (`getBadgeLedgerLastEntry` badgePurchaseId) >>= \case
        Nothing -> pure Nothing
        Just balance -> do
          -- No months come after a prepaid purchase's paidThrough, so it is retired before asking, as
          -- retirement needs no service and an unbounded retry would not return before it. A subscription's come
          -- from the store, so it is asked about first, and retired once its store says it ended: at once by the service's answer,
          -- by the stored state (the device's report) only past paidThrough, as StoreKit can report expired during a billing retry
          -- that still recovers; or once the window has passed since the first answer after which nothing was covered.
          retiredBefore <- case purchaseKind of
            PKPrepaid | L.paidThrough balance <= now -> retireBadge user p
            _ -> pure False
          latest <- withStore' (`getLatestIssuedCredential` badgePurchaseId)
          devRequestInterval <- asks $ badgeDevRequestInterval . config
          let due = not retiredBefore && (isJust devRequestInterval && isJust (shownBadgeCredential user p) || badgeRequestDue now purchaseKind (shownBadgeCredential user p) latest balance)
              -- a due month waits for the wake the last pass set, so a request that issued nothing is not repeated at every activation;
              -- a wake further than this was not set by such a request, but by a device clock set back since.
              -- A dev interval reuses the same guard, as it needs the same thing: no second request within it.
              askNoSoonerThan = fromMaybe badgeStalledInterval devRequestInterval
              heldUntil = if due then find (\w -> w > now && w <= addUTCTime askNoSoonerThan now) nextWakeAt else Nothing
              requestDue = due && isNothing heldUntil
          (balance', subscription_) <-
            if requestDue
              then fromRight (balance, Nothing) <$> requestBadgeIssue userId p now
              else pure (balance, Nothing)
          let -- the answers after which nothing was covered, each within a window of the one before: an absence or an outage that
              -- long may hide a renewal, so the next such answer starts a new run
              unrenewedRun'
                | L.paidThrough balance' > now = Nothing
                | requestDue = Just $ case unrenewedRun of
                    Just run@UnrenewedRun {lastUnrenewedAt} | not (windowPassedSince lastUnrenewedAt) -> run {lastUnrenewedAt = now}
                    _ -> UnrenewedRun {unrenewedSince = now, lastUnrenewedAt = now}
                | otherwise = unrenewedRun
              windowPassedSince t = subscriptionRecoveryWindow `addUTCTime` t <= now
              ended = case purchaseKind of
                PKSubscription BadgeSubscription {status} -> case subscription_ of
                  Just answered -> answered == SSEnded
                  Nothing -> status == Just SSEnded && L.paidThrough balance' <= now
                PKPrepaid -> False
          when (unrenewedRun' /= unrenewedRun) $ withStore' $ \db -> setBadgeUnrenewedRun db badgePurchaseId unrenewedRun'
          retired <-
            -- the window only after an answer: a renewal since the run started is known only from an answer
            if ended || requestDue && maybe False (windowPassedSince . unrenewedSince) unrenewedRun'
              then retireBadge user p
              else pure retiredBefore
          -- presenting broadcasts the record it is handed, and the request above can block for the
          -- whole service timeout, so this read belongs after it and not at the top of the pass
          user' <- withStore $ \db -> getUser db userId
          -- and the purchase, or an alert acked while the request was in flight is raised again
          p' <- fromMaybe p <$> withStore' (`getBadgePurchase` badgePurchaseId)
          let issued = balanceStartTs balance' /= balanceStartTs balance
          -- outside the badge lock: the chat lock must not be taken under it
          unless retired $ presentIssuedBadge user' p' now
          -- retiring and presenting both replace the badge on the record read above, so it is read again
          user'' <- withStore $ \db -> getUser db userId
          emitBadgeAlert user'' emitted p' (shownBadgeCredential user'' p') now balance'
          let UserBadgePurchase {issueError = failureBefore} = p
              UserBadgePurchase {alertSnoozeUntil, issueError = failureAfter, purchaseKind = kindAfter} = p'
              -- a snooze is a wake only while no request waits: support having ended leaves no ledger moment ahead,
              -- and a waiting request's own wake brings the alert back
              snoozeAt = if isJust (stalledAt <|> heldUntil) then Nothing else find (> now) alertSnoozeUntil
              stalledAt = if requestDue && not issued then badgeStallUntil now <$> shownBadgeCredential user'' p' else Nothing
              reminderAt = case kindAfter of
                PKSubscription s -> find (> now) $ renewalReminderAt s balance'
                PKPrepaid -> Nothing
              devWakeAt = (`addUTCTime` now) <$> devRequestInterval
              wakeAt = earliestTime [devWakeAt, snoozeAt, stalledAt, heldUntil, reminderAt, badgeBoundary now (shownBadgeCredential user'' p') balance']
              failed = failureAfter /= failureBefore
              subscriptionChanged = kindAfter /= purchaseKind
              balanceMoved = entryId balance' /= entryId balance
          -- written before the event, so the state it reports carries the attempt it leads to
          withStore' $ \db -> setBadgeNextWake db badgePurchaseId wakeAt
          when (retired || balanceMoved || failed || subscriptionChanged) $ toView . CEvtBadgeChanged user'' =<< getUserBadgeState user''
          pure wakeAt

-- | Warning before a prepaid badge ends is not actionable while topping up cannot credit months without issuing.
-- TODO [badges] BAPrepaidEnding belongs here, three days before paidThrough, once that exists.
derivedBadgeAlert :: UTCTime -> UserBadgePurchase -> Maybe BadgeCredential -> StatementEntry -> Maybe BadgeAlert
-- Restore moved its payment to another key, so nothing of this purchase ended, lapsed or failed
derivedBadgeAlert _ _ _ b | paymentMovedOut b = Nothing
derivedBadgeAlert now p@UserBadgePurchase {purchaseKind, shown} shownCred b = case purchaseKind of
  PKPrepaid
    | endsAt <= now -> Just $ alertOf BASupportEnded endsAt
    | otherwise -> issueFailed
  PKSubscription s@BadgeSubscription {status}
    -- a subscription still shown past paidThrough is waiting for its store to charge, not ended
    | endsAt <= now && not shown -> Just $ alertOf BASubscriptionEnded endsAt
    | status == Just SSBillingRetry -> Just $ alertOf BAPaymentIssue endsAt
    | isJust issueFailed -> issueFailed
    | now < endsAt && status == Just SSCancelled -> Just $ alertOf BASubscriptionCancelled endsAt
    | now < endsAt && maybe False (<= now) (renewalReminderAt s b) -> Just $ alertOf BARenewalApproaching endsAt
    | otherwise -> Nothing
  where
    endsAt = L.paidThrough b
    issueFailed = (\BadgeIssueError {failedSince} -> alertOf BAIssueFailed failedSince) <$> shownIssueError now p shownCred
    alertOf kind date = BadgeAlert {kind, episode = safeDecodeUtf8 $ strEncode date, date, price = Nothing}

-- | Only an annual plan is reminded of: with no way to turn reminders off, a monthly one would come every month.
renewalReminderAt :: BadgeSubscription -> StatementEntry -> Maybe UTCTime
renewalReminderAt BadgeSubscription {planMonths, status} b
  | planMonths == 12 && status == Just SSRenewing = Just $ negate renewalReminderLead `addUTCTime` L.paidThrough b
  | otherwise = Nothing

renewalReminderLead :: NominalDiffTime
renewalReminderLead = 3 * nominalDay

-- | A failure that can clear on its own is only shown once the credential lapses and contacts see it.
shownIssueError :: UTCTime -> UserBadgePurchase -> Maybe BadgeCredential -> Maybe BadgeIssueError
shownIssueError now UserBadgePurchase {issueError} shownCred = case issueError of
  Just e@BadgeIssueError {reason}
    | not (badgeFailureTransient reason) || maybe False ((<= now) . credentialExpiry) shownCred -> Just e
  _ -> Nothing

-- | Derived from state rather than kept pending: raised unless this occurrence is the one already
-- answered, and raised again once a snooze that answered it lapses.
unansweredBadgeAlert :: UTCTime -> UserBadgePurchase -> Maybe BadgeCredential -> StatementEntry -> Maybe BadgeAlert
unansweredBadgeAlert now p@UserBadgePurchase {alertAcked, alertSnoozeUntil} shownCred balance =
  case derivedBadgeAlert now p shownCred balance of
    Just alert@BadgeAlert {kind, episode}
      | alertAcked /= Just (kind, episode) || maybe False (now >=) alertSnoozeUntil -> Just alert
    _ -> Nothing

emitBadgeAlert :: User -> TVar (Maybe BadgeOccurrence) -> UserBadgePurchase -> Maybe BadgeCredential -> UTCTime -> StatementEntry -> CM ()
emitBadgeAlert user emitted p@UserBadgePurchase {alertSnoozeUntil} shownCred now balance =
  forM_ (unansweredBadgeAlert now p shownCred balance) $ \alert@BadgeAlert {kind, episode} -> do
    let occurrence = Just (kind, episode, alertSnoozeUntil)
    raised <- atomically $ stateTVar' emitted (,occurrence)
    when (raised /= occurrence) $ toView $ CEvtBadgeAlert user alert

-- | Scoped to one profile, so another profile's store purchase, which may be hidden, never shows under it.
badgeStateResponse :: User -> CM ChatResponse
badgeStateResponse user = do
  badgeState <- getUserBadgeState user
  now <- badgeNow
  CRBadgeState user badgeState . map finalError <$> withStore' (\db -> getOpenStorePurchases db user now)
  where
    -- like a renewal's, only a failure that cannot clear on its own is the user's to know about
    finalError p@OpenStorePurchase {creditError} = p {creditError = find (not . badgeFailureTransient) creditError}

-- | Read from stored rows alone; the worker's results follow as CEvtBadgeChanged.
getUserBadgeState :: User -> CM (Maybe BadgeState)
getUserBadgeState user = do
  now <- badgeNow
  withStore' (`getUserBadgePurchase` user) >>= \case
    Nothing -> pure Nothing
    Just p@UserBadgePurchase {badgePurchaseId} ->
      fmap (badgeStateOf now p) <$> withStore' (`getBadgeLedgerLastEntry` badgePurchaseId)
  where
    badgeStateOf now p@UserBadgePurchase {badgePurchaseId, purchaseKey, badgeType, shown, nextWakeAt, purchaseKind} balance =
      let shownCred = shownBadgeCredential user p
          subscription = case purchaseKind of
            PKSubscription s -> Just s
            PKPrepaid -> Nothing
          (renewsAt, willRenew) = badgeRenewal (L.paidThrough balance) subscription
       in BadgeState
            { badgePurchaseId,
              purchaseKey,
              badgeType,
              shown = BoolDef shown,
              monthsLeft = balanceMonths balance,
              paidThrough = L.paidThrough balance,
              renewsAt,
              willRenew,
              alert = unansweredBadgeAlert now p shownCred balance,
              issueError = shownIssueError now p shownCred,
              nextWakeAt,
              subscription
            }

-- | renewsAt and willRenew predate the subscription's state, and say only whether it was last seen renewing.
badgeRenewal :: UTCTime -> Maybe BadgeSubscription -> (Maybe UTCTime, Bool)
badgeRenewal paidThrough = \case
  Just BadgeSubscription {status = Just SSRenewing} -> (Just paidThrough, True)
  _ -> (Nothing, False)

-- | The longest a month that did not issue waits before it is tried again, whatever stopped it: until the next
-- daily moment of the shown expiry, or this long after a thrown error. Not derived from the failure, so a
-- misclassified one cannot leave a funded badge to expire.
badgeStalledInterval :: NominalDiffTime
badgeStalledInterval = nominalDay

-- | Counted from the first answer after which the ledger covered nothing. Apple retries a failed renewal for up to 60 days, the
-- longest either store recovers one with Play's pause off (its grace and hold default to 60 days together); a week more, the grace
-- contacts give an expired credential, covers Play's period ending days after the ledger's and the daily request that finds a charge.
subscriptionRecoveryWindow :: NominalDiffTime
subscriptionRecoveryWindow = 60 * nominalDay + badgeGraceInterval

-- | The wait after a service refusal, floored at initialInterval so answering 0 cannot spin the
-- worker, and uncapped above it.
badgeRetryAfter :: RetryInterval -> Maybe Word32 -> NominalDiffTime
badgeRetryAfter ri = maybe badgeStalledInterval (max (retryFloor ri) . fromIntegral)

retryFloor :: RetryInterval -> NominalDiffTime
retryFloor RetryInterval {initialInterval} = fromIntegral initialInterval / 1000000

-- | How far ahead of the shown credential's expiry the renewal is requested - a day, so a failure
-- has that long to retry. The wake and the due check both derive from it and have to agree.
badgeRequestLead :: NominalDiffTime
badgeRequestLead = nominalDay

-- | The credential the profile is showing for this purchase. Nothing when the purchase is not the
-- one being shown, or when a crash left the issuance written and the profile not.
shownBadgeCredential :: User -> UserBadgePurchase -> Maybe BadgeCredential
shownBadgeCredential User {profile = LocalProfile {localBadge}} UserBadgePurchase {shown}
  | not shown = Nothing
  | otherwise = case localBadge of
      Just (OwnBadge cred _) -> Just cred
      _ -> Nothing

credentialExpiry :: BadgeCredential -> UTCTime
credentialExpiry (BadgeCredential _ _ _ BadgeInfo {badgeExpiry}) = badgeExpiry

-- | Timed off the shown credential, not the period end: renewing around its shared expiry is what
-- joins the anonymity set. Latest still equal to shown means this month has not been asked for.
-- A subscription is asked about at zero months too: its next month comes from a store charge.
badgeRequestDue :: UTCTime -> PurchaseKind -> Maybe BadgeCredential -> Maybe BadgeCredential -> StatementEntry -> Bool
badgeRequestDue now purchaseKind shownCred latestCred balance =
  (balanceMonths balance > 0 || subscribed) && latestCred == shownCred && maybe False lapsingSoon shownCred
  where
    subscribed = case purchaseKind of
      PKSubscription _ -> True
      PKPrepaid -> False
    lapsingSoon cred = credentialExpiry cred <= badgeRequestLead `addUTCTime` now

-- | The request and the presentation, a day apart, both read off the credential the profile shows,
-- and the end of what is paid for. The credential's expiry window is what covers renewal, so it
-- says nothing about entitlement: paidThrough is when that ends and the badge has to come off.
-- TODO [badges] every client whose credential shares an expiry requests at the same instant. Only
-- the expiry has to be shared, so the request could fall anywhere in its lead without splitting
-- the anonymity set - spreading the load, and any outage, off a single moment.
badgeBoundary :: UTCTime -> Maybe BadgeCredential -> StatementEntry -> Maybe UTCTime
badgeBoundary now shownCred balance = case filter (> now) moments of
  [] -> Nothing
  ts -> Just $ minimum ts
  where
    moments = L.paidThrough balance : maybe [] renewalMoments shownCred
    renewalMoments cred =
      let expiry = credentialExpiry cred
       in [negate badgeRequestLead `addUTCTime` expiry, expiry]

-- | The first moment after now a whole number of stall intervals from the shown credential's expiry. Every client whose
-- credential shares that expiry asks at these moments, so a request an activation sent late is followed by one among them.
badgeStallUntil :: UTCTime -> BadgeCredential -> UTCTime
badgeStallUntil now cred = (fromInteger (stalls + 1) * badgeStalledInterval) `addUTCTime` expiry
  where
    expiry = credentialExpiry cred
    stalls = floor $ diffUTCTime now expiry / badgeStalledInterval

earliestTime :: [Maybe UTCTime] -> Maybe UTCTime
earliestTime ts = case catMaybes ts of
  [] -> Nothing
  ts' -> Just $ minimum ts'

-- | temporaryOrHostError covers failing to reach the server; the service timeout is a request sent and not answered.
badgeIssueFailure :: ChatError -> BadgeIssueFailure
badgeIssueFailure e = case e of
  ChatErrorAgent {agentError = AGENT (A_SERVICE ASETimeout)} -> BIFServiceTimeout
  ChatErrorAgent {agentError}
    | temporaryOrHostError agentError -> BIFNetwork {agentError = tshow agentError}
    | otherwise -> BIFUnexpected {message = tshow agentError}
  ChatError (CECommandError m) -> BIFUnexpected {message = T.pack m}
  ChatError (CEInternalError m) -> BIFUnexpected {message = T.pack m}
  ChatError (CEBadgeRedeemError BREUnknownKeyIndex) -> BIFInvalidCredential
  ChatError (CEBadgeRedeemError BRECredentialNotVerified) -> BIFInvalidCredential
  _ -> BIFUnexpected {message = tshow e}

-- | Whether a failure can clear on its own, which decides whether the alert waits for the shown
-- credential to lapse - and, for a thrown error, whether the pass retries it.
badgeFailureTransient :: BadgeIssueFailure -> Bool
badgeFailureTransient = \case
  -- the service withholds retryAfter from internal to avoid being pressed while failing, not because it is final
  BIFServiceError {code = STEInternal} -> True
  BIFServiceError {retryable} -> retryable
  BIFServiceTimeout -> True
  BIFNetwork {} -> True
  BIFInvalidCredential -> False
  BIFUnexpected {} -> False

-- | Only a failure that can clear on its own is repeated; every other throw is terminal, and
-- repeating it would spin. Service errors are classified by retryAfter in sendBadgeIssue.
badgeErrorRetry :: ChatError -> Bool
badgeErrorRetry = badgeFailureTransient . badgeIssueFailure

-- | Ask the service for the month that is due and apply the response. A timeout stores no ledger row,
-- so the same request is sent again on the next pass. 'Left' is a service error, already reported,
-- since a service error is answered rather than thrown. Any request that
-- ends without a credential the ledger still owes is recorded on the purchase as a failed renewal;
-- nothing else records one.
requestBadgeIssue :: UserId -> UserBadgePurchase -> UTCTime -> CM (Either (StoreServiceErrorCode, Maybe Word32) (StatementEntry, Maybe SubscriptionState))
requestBadgeIssue userId p now = do
  sendTarget <- chatReadVar currentStoreService >>= maybe (throwCmdError "store service not configured") pure
  withEntityLock "badgeIssue" (CLBadgeUser userId) $ sendBadgeIssue sendTarget userId p STCIssueBadge (recordBadgeIssueFailure p) now

recordBadgeIssueFailure :: UserBadgePurchase -> BadgeIssueFailure -> CM ()
recordBadgeIssueFailure UserBadgePurchase {badgePurchaseId} failure = do
  failedAt <- badgeNow
  withStore' $ \db -> setBadgeIssueError db badgePurchaseId failedAt failure

-- | 'requestBadgeIssue' for a caller that already holds the owner's badge lock, which is not reentrant.
sendBadgeIssue :: ConnectTarget 'CMContact -> UserId -> UserBadgePurchase -> (BadgeBalance -> StoreServiceCommand) -> (BadgeIssueFailure -> CM ()) -> UTCTime -> CM (Either (StoreServiceErrorCode, Maybe Word32) (StatementEntry, Maybe SubscriptionState))
sendBadgeIssue sendTarget userId UserBadgePurchase {badgePurchaseId, badgeType, purchaseKey, purchasePrivKey, masterKey} command recordFailure now = do
  user <- withStore $ \db -> getUser db userId
  lastEntry <- withStore' (`getBadgeLedgerLastEntry` badgePurchaseId) >>= maybe (throwCmdError "badge ledger has no entry to assert") pure
  let req =
        StoreServiceRequest
          { version = currentStoreServiceVersion,
            purchaseKey = Just purchaseKey,
            request = command BadgeBalance {lastEntry}
          }
  respData <-
    sendServiceRequestTo NRMBackground user sendTarget Nothing (Just purchasePrivKey) req
      `catchAllErrors` \e -> recordFailure (badgeIssueFailure e) >> throwError e
  case J.fromJSON (J.Object respData) of
    J.Success STPBadgeCredential {credential = sentCred_, statement, subscription} -> do
      verifiedCred_ <- verifyIssuedCredential masterKey sentCred_
      g <- asks random
      -- read again: now was taken before a lock wait and an untimed request, and the check reads
      -- it as the client's clock against the timestamps the service put on the rows
      storedAt <- badgeNow
      let -- past the asserted coverage the state is the store's, except within an hour of an earlier check, when it can be
          -- the last successful check's (a later fresh answer or device report corrects it); before then it can be a year old.
          -- Ended is never stale: the service answers it only from a store check, or once the payment moved to another key, after which it grants nothing.
          -- Its receiver must retire on it: a pass reads a stored ended with the badge still shown as the device's report
          storedSubscription = boundedSubscriptionState <$> find (\s -> L.paidThrough lastEntry <= now || s == SSEnded) subscription
      (applied, balance_) <- withStore' $ \db -> do
        applied <- applyBadgeStatement db g badgePurchaseId badgeType statement verifiedCred_ storedAt
        forM_ storedSubscription $ setBadgeSubscriptionStatus db badgePurchaseId
        (applied,) <$> getBadgeLedgerLastEntry db badgePurchaseId
      -- the statement is applied either way, so a month can be spent with nothing to show for it
      case (sentCred_, verifiedCred_, applied) of
        (Just _, Nothing, _) -> recordFailure BIFInvalidCredential
        (_, _, False) -> recordUnexpected "issued badge credential has no ledger row to store it against"
        -- no credential is the service saying nothing is owed - the months ran out, or a subscription
        -- waits for its store to charge - which its statement then shows; ended after a move leaves the issued month running
        (Nothing, _, _) | subscription /= Just SSEnded && maybe False ((> storedAt) . L.paidThrough) balance_ -> recordUnexpected "store service issued no credential"
        _ -> pure ()
      maybe (throwCmdError "badge ledger has no balance") (pure . Right . (,storedSubscription)) balance_
    J.Success STPError {code, retryAfter} -> do
      eToView $ ChatError $ CECommandError $ "store service error: " <> T.unpack (storeServiceErrorText code)
      -- retryAfter only marks the failure as one that can clear: the retry waits a stall like any request that
      -- issued nothing, since a shorter wait would let the service choose how often activations reach it
      recordFailure BIFServiceError {code = boundedServiceErrorCode code, retryable = isJust retryAfter}
      pure $ Left (code, retryAfter)
    _ -> do
      recordFailure BIFUnexpected {message = unexpectedResponse}
      throwCmdError $ T.unpack unexpectedResponse
  where
    unexpectedResponse = "unexpected store service response"
    recordUnexpected message = do
      eToView $ ChatError $ CEInternalError $ T.unpack message
      recordFailure BIFUnexpected {message}

-- | The signature covers the master key inside the credential, so it verifies no matter which key
-- that is - the credential is stored only when that key is also this purchase's.
verifyIssuedCredential :: BadgeMasterKey -> Maybe BadgeCredential -> CM (Maybe BadgeCredential)
verifyIssuedCredential _ Nothing = pure Nothing
verifyIssuedCredential masterKey (Just cred@(BadgeCredential _ credMasterKey _ _)) =
  verifyOwnBadge cred >>= \case
    Just True | credMasterKey == masterKey -> pure $ Just cred
    Just True -> Nothing <$ eToView (ChatError $ CEInternalError "issued badge credential is for a different master key")
    _ -> Nothing <$ eToView (ChatError $ CEInternalError "issued badge credential does not verify")

-- | Present the newest issued credential once the one on the profile has run out. It is written in
-- a separate transaction from the issuance, so a crash between the two is repaired at the next run.
presentIssuedBadge :: User -> UserBadgePurchase -> UTCTime -> CM ()
presentIssuedBadge user p@UserBadgePurchase {badgePurchaseId, shown} now
  | not shown = pure ()
  | otherwise = do
      cred_ <- withStore' (`getLatestIssuedCredential` badgePurchaseId)
      forM_ cred_ $ \cred@(BadgeCredential _ _ _ info) ->
        when (presentDue cred) $ withUserProfileLock "presentIssuedBadge" $ do
          user' <- withStore $ \db -> setUserBadge db user (Just $ OwnBadge cred (mkBadgeStatus now (Just True) info))
          presentUserBadgeToContacts user'
  where
    shownCred = shownBadgeCredential user p
    shownType = (\(BadgeCredential _ _ _ BadgeInfo {badgeType}) -> badgeType) <$> shownCred
    -- Held back until the shown credential lapses, so the broadcast does not correlate with the
    -- request that produced it. Nothing shown at all is the state a lost profile write leaves.
    -- A raised tier is presented at once, whichever request granted it: the subscriber raised it in
    -- the store, so the broadcast tells it nothing new; a lower tier keeps the hold-back.
    presentDue cred@(BadgeCredential _ _ _ BadgeInfo {badgeType}) =
      Just cred /= shownCred && (maybe False (`raisesTier` badgeType) shownType || maybe True ((<= now) . credentialExpiry) shownCred)

-- | The visible half of "the badge ended".
retireBadge :: User -> UserBadgePurchase -> CM Bool
retireBadge user UserBadgePurchase {badgePurchaseId, shown}
  | not shown = pure False
  | otherwise = withUserProfileLock "retireBadge" $ do
      user' <- withStore $ \db -> do
        liftIO $ clearShownBadge db user badgePurchaseId
        setUserBadge db user Nothing
      True <$ presentUserBadgeToContacts user'

-- | Waiting on the var rather than skipping an empty one is what catches a worker whose creator
-- had not filled it when the map was swapped out.
stopBadgeWorkers :: TM.TMap UserId (SessionVar BadgeWorker) -> IO ()
stopBadgeWorkers workers =
  atomically (swapTVar workers M.empty) >>= mapM_ cancelBadgeWorker
  where
    cancelBadgeWorker v =
      void $ forkIO $ atomically (badgeWorkerAsync <$> readTMVar (sessionVar v)) >>= uninterruptibleCancel

-- | Verify the credential before writing anything; the purchase, its subscription's state, the statement's
-- rows, the issuance and the profile's badge go in one transaction. Answers the user to tell contacts about,
-- which the caller does once the badge lock is released.
storeRedeemedBadge :: User -> BadgeStash -> BadgeCredential -> BadgeStatement -> Maybe SubscriptionState -> CM (Maybe User, ChatResponse)
storeRedeemedBadge user@User {userId} stash@BadgeStash {masterKey} cred@(BadgeCredential _ credMasterKey _ info@BadgeInfo {badgeType}) statement subscription_ =
  verifyOwnBadge cred >>= \case
    Nothing -> throwRedeemError BREUnknownKeyIndex
    Just False -> throwRedeemError BRECredentialNotVerified
    -- verifyCredential checks the signature against the key inside the credential, not the one we
    -- sent - so a credential over any other master key also verifies
    Just True | credMasterKey /= masterKey -> throwRedeemError $ BREInvalidResponse "credential is for a different master key"
    Just True -> do
      g <- asks random
      now <- badgeNow
      let badge = OwnBadge cred (mkBadgeStatus now (Just True) info)
      -- TODO [badges] retire a previously held badge
      (user', newBadge, applied) <- withStore $ \db -> do
        (purchaseId, newBadge) <- liftIO $ createStashBadgePurchase db user stash cred now
        when newBadge $ forM_ subscription_ $ liftIO . setBadgeSubscriptionStatus db purchaseId
        applied <- liftIO $ applyBadgeStatement db g purchaseId badgeType statement (Just cred) now
        -- a replay must not put a superseded badge back, or tell every contact again
        user' <- if newBadge then setUserBadge db user (Just badge) else getUser db userId
        pure (user', newBadge, applied)
      unless applied $ eToView $ ChatError $ CEInternalError "redeemed badge credential has no ledger row to store it against"
      -- nothing is due yet, but a pass is what arms the next wake, and this is the first purchase
      lift $ startBadgeWork user'
      badgeState <- getUserBadgeState user'
      pure (if newBadge then Just user' else Nothing, CRBadgeRedeemed user' badge newBadge badgeState)

-- | Store the statement's rows, then the credential against the badge debit row among them.
-- 'False' when that row cannot be found, which the caller reports rather than drop in silence.
applyBadgeStatement :: DB.Connection -> TVar ChaChaDRG -> Int64 -> BadgeType -> BadgeStatement -> Maybe BadgeCredential -> UTCTime -> IO Bool
applyBadgeStatement db g purchaseId badgeType BadgeStatement {entries} cred_ now = do
  -- TODO [badges] a service that no longer holds the asserted row re-sends its whole history, which
  -- joins onto the tip without following it, and every row of it verifies. The service is to heal
  -- and restate as one opening credit instead (badges-rpc.md), which is checked without a tip.
  tip <- getBadgeLedgerLastEntry db purchaseId
  storeBadgeStatement db purchaseId badgeType tip entries now
  getBadgeLedgerLastEntry db purchaseId >>= mapM_ (\StatementEntry {balanceBadgeType} -> setBadgePurchaseType db purchaseId balanceBadgeType now)
  case (,) <$> cred_ <*> issuedEntryId of
    Nothing -> pure True
    Just (cred, entryUuid) ->
      getBadgeLedgerEntryId db purchaseId entryUuid >>= \case
        Nothing -> pure False
        Just entryId -> storeBadgeIssuance db g purchaseId entryId cred now
  where
    -- the credential belongs to the last month the statement issued
    issuedEntryId = case [entryId | StatementEntry {entryId, entryType = SEDebit SDBadge} <- entries] of
      [] -> Nothing
      ids -> Just (last ids)

sendServiceRequestTo :: J.ToJSON a => NetworkRequestMode -> User -> ConnectTarget 'CMContact -> Maybe NominalDiffTime -> Maybe C.PrivateKeyEd25519 -> a -> CM J.Object
sendServiceRequestTo nm user sendTarget requestTimeout signKey request =
  sendServiceRequestBytes nm user sendTarget requestTimeout signKey request
    >>= either (const $ throwCmdError "invalid service response") pure . J.eitherDecodeStrict'

sendServiceRequestBytes :: J.ToJSON a => NetworkRequestMode -> User -> ConnectTarget 'CMContact -> Maybe NominalDiffTime -> Maybe C.PrivateKeyEd25519 -> a -> CM ByteString
sendServiceRequestBytes nm user sendTarget requestTimeout signKey request = do
  cReq <- resolveServiceTarget sendTarget
  withAgent $ \a -> sendServiceRequestAsync a (aUserId user) cReq requestTimeout signKey (LB.toStrict $ J.encode request)
  where
    resolveServiceTarget = \case
      CTFullContact cReq -> pure cReq
      CTShortContact (CTLink sLnk) -> resolveShortLink sLnk
      CTShortContact (CTName SimplexNameInfo {nameType, nameDomain}) -> case nameType of
        NTContact -> resolveDomain nameDomain
        _ -> throwCmdError "service request target must be a contact"
      CTDomain d -> resolveDomain d
    resolveDomain d = do
      nr <- resolveNameRecord user nm d
      case firstNameLink CCTContact (nrSimplexContact nr) of
        Just sLnk -> resolveShortLink sLnk
        Nothing -> throwChatError $ CESimplexDomainNotReady d SDENoValidLink
    resolveShortLink sLnk = (\(_, _, cReq, _) -> cReq) <$> getShortLinkConnReq nm user sLnk

assertDirectAllowed :: User -> MsgDirection -> Contact -> CMEventTag e -> CM ()
assertDirectAllowed user dir ct event =
  unless (allowedChatEvent || anyDirectOrUsed ct) . unlessM directMessagesAllowed $
    throwChatError (CEDirectMessagesProhibited dir ct)
  where
    directMessagesAllowed = any (uncurry $ groupFeatureMemberAllowed' SGFDirectMessages) <$> withStore' (\db -> getContactGroupPreferences db user ct)
    allowedChatEvent = case event of
      XMsgNew_ -> False
      XMsgUpdate_ -> False
      XMsgDel_ -> False
      XFile_ -> False
      XGrpInv_ -> False
      XCallInv_ -> False
      _ -> True

startExpireCIThread :: User -> CM' ()
startExpireCIThread user@User {userId} = do
  expireThreads <- asks expireCIThreads
  atomically (TM.lookup userId expireThreads) >>= \case
    Nothing -> do
      a <- Just <$> async runExpireCIs
      atomically $ TM.insert userId a expireThreads
    _ -> pure ()
  where
    runExpireCIs = do
      delay <- asks (initialCleanupManagerDelay . config)
      liftIO $ threadDelay' delay
      interval <- asks $ ciExpirationInterval . config
      forever $ do
        flip catchAllErrors' (eToView') $ do
          expireFlags <- asks expireCIFlags
          atomically $ TM.lookup userId expireFlags >>= \b -> unless (b == Just True) retry
          lift waitChatStartedAndActivated
          ttl <- withStore' (`getChatItemTTL` user)
          expireChatItems user ttl False
        liftIO $ threadDelay' interval

setChatItemsExpiration :: User -> Int64 -> Int -> CM' ()
setChatItemsExpiration user newTTL ttlCount
  | newTTL > 0 || ttlCount > 0 = do
      startExpireCIThread user
      whenM chatStarted $ setExpireCIFlag user True
  | otherwise = setExpireCIFlag user False

setExpireCIFlag :: User -> Bool -> CM' ()
setExpireCIFlag User {userId} b = do
  expireFlags <- asks expireCIFlags
  atomically $ TM.insert userId b expireFlags

setAllExpireCIFlags :: Bool -> CM' ()
setAllExpireCIFlags b = do
  expireFlags <- asks expireCIFlags
  atomically $ do
    keys <- M.keys <$> readTVar expireFlags
    forM_ keys $ \k -> TM.insert k b expireFlags

agentSubscriber :: CM' ()
agentSubscriber = do
  q <- asks $ subQ . smpAgent
  forever (atomically (readTBQueue q) >>= process)
    `catchOwn` \e -> do
      eToView' $ chatErrorAgent $ CRITICAL True $ "Message reception stopped: " <> show e
      E.throwIO e
  where
    process :: (ACorrId, AEntityId, AEvt) -> CM' ()
    process (corrId, entId, AEvt e msg) = run $ case e of
      SAENone -> processAgentMessageNoConn msg
      SAEConn -> processAgentMessage corrId entId msg
      SAERcvFile -> processAgentMsgRcvFile corrId entId msg
      SAESndFile -> processAgentMsgSndFile corrId entId msg
      where
        run action = action `catchAllOwnErrors'` eToView'

type AgentSubResult = Map ConnId (Either AgentErrorType ())

cleanupManager :: CM ()
cleanupManager = do
  interval <- asks (cleanupManagerInterval . config)
  runWithoutInitialDelay interval
  initialDelay <- asks (initialCleanupManagerDelay . config)
  liftIO $ threadDelay' initialDelay
  stepDelay <- asks (cleanupManagerStepDelay . config)
  forever $ do
    flip catchAllErrors eToView $ do
      lift waitChatStartedAndActivated
      users <- withStore' getUsers
      let (us, us') = partition activeUser users
      forM_ us $ cleanupUser interval stepDelay
      forM_ us' $ cleanupUser interval stepDelay
      cleanupMessages `catchAllErrors` eToView
      cleanupDeliveryTasks `catchAllErrors` eToView
      cleanupDeliveryJobs `catchAllErrors` eToView
      -- TODO possibly, also cleanup async commands
      cleanupProbes `catchAllErrors` eToView
      cleanupStoreReceipts `catchAllErrors` eToView
      cleanupLinkNotices `catchAllErrors` eToView
    liftIO $ threadDelay' $ diffToMicroseconds interval
  where
    runWithoutInitialDelay cleanupInterval = flip catchAllErrors eToView $ do
      lift waitChatStartedAndActivated
      users <- withStore' getUsers
      let (us, us') = partition activeUser users
      forM_ us $ \u -> cleanupTimedItems cleanupInterval u `catchAllErrors` eToView
      forM_ us' $ \u -> cleanupTimedItems cleanupInterval u `catchAllErrors` eToView
    cleanupUser cleanupInterval stepDelay user = do
      cleanupTimedItems cleanupInterval user `catchAllErrors` eToView
      liftIO $ threadDelay' stepDelay
      -- TODO remove in future versions: legacy step - contacts are no longer marked as deleted
      cleanupDeletedContacts user `catchAllErrors` eToView
      liftIO $ threadDelay' stepDelay
      cleanupInProgressGroups user `catchAllErrors` eToView
      liftIO $ threadDelay' stepDelay
      cleanupStaleRelayTestConns user `catchAllErrors` eToView
      liftIO $ threadDelay' stepDelay
      cleanupRemovedMembers user `catchAllErrors` eToView
      liftIO $ threadDelay' stepDelay
    cleanupTimedItems cleanupInterval user = do
      ts <- liftIO getCurrentTime
      let startTimedThreadCutoff = addUTCTime cleanupInterval ts
      timedItems <- withStore' $ \db -> getTimedItems db user startTimedThreadCutoff
      forM_ timedItems $ \(itemRef, deleteAt) -> startTimedItemThread user itemRef deleteAt `catchAllErrors` const (pure ())
    cleanupDeletedContacts user = do
      cxt <- chatStoreCxt
      contacts <- withStore' $ \db -> getDeletedContacts db cxt user
      forM_ contacts $ \ct ->
        withStore (\db -> deleteContactWithoutGroups db user ct)
          `catchAllErrors` eToView
    cleanupInProgressGroups user = do
      cxt <- chatStoreCxt
      ts <- liftIO getCurrentTime
      -- older than 30 minutes to avoid deleting a newly created group
      let cutoffTs = addUTCTime (- 1800) ts
      inProgressGroups <- withStore' $ \db -> getInProgressGroups db cxt user cutoffTs
      forM_ inProgressGroups $ \gInfo ->
        deleteInProgressGroup user gInfo `catchAllErrors` eToView
    cleanupStaleRelayTestConns user = do
      ts <- liftIO getCurrentTime
      let cutoffTs = addUTCTime (-300) ts
      staleConns <- withStore' $ \db -> getStaleRelayTestConns db user cutoffTs
      forM_ staleConns $ \acId -> do
        deleteAgentConnectionAsync acId
        withStore' $ \db -> deleteConnectionByAgentConnId db user acId
    cleanupRemovedMembers user = do
      cxt <- chatStoreCxt
      ts <- liftIO getCurrentTime
      let cutoffTs = addUTCTime (-nominalDay) ts
      removedMembers <- withStore' $ \db -> getRemovedMembersToCleanup db cxt user cutoffTs
      forM_ removedMembers $ \m ->
        withStore' (\db -> deleteGroupMember db user m) `catchAllErrors` eToView
    cleanupMessages = do
      ts <- liftIO getCurrentTime
      let cutoffTs = addUTCTime (-(30 * nominalDay)) ts
      withStore' (`deleteOldMessages` cutoffTs)
    cleanupDeliveryTasks = do
      ts <- liftIO getCurrentTime
      let cutoffTs = addUTCTime (-(7 * nominalDay)) ts
      withStore' (`deleteDoneDeliveryTasks` cutoffTs)
    cleanupDeliveryJobs = do
      ts <- liftIO getCurrentTime
      let cutoffTs = addUTCTime (-(7 * nominalDay)) ts
      withStore' (`deleteDoneDeliveryJobs` cutoffTs)
    cleanupProbes = do
      ts <- liftIO getCurrentTime
      let cutoffTs = addUTCTime (-(14 * nominalDay)) ts
      withStore' (`deleteOldProbes` cutoffTs)
    -- the badge clock, which the records are written with
    cleanupStoreReceipts = do
      ts <- badgeNow
      let cutoffTs = addUTCTime (-(30 * nominalDay)) ts
      withStore' (`deleteUnfundedStoreReceipts` cutoffTs)
    cleanupLinkNotices = do
      ts <- liftIO getCurrentTime
      withStore' (`deleteExpiredLinkNotices` ts)

deleteInProgressGroup :: User -> GroupInfo -> CM ()
deleteInProgressGroup user gInfo = do
  deleteGroupLinkIfExists user gInfo
  deleteGroupConnections user gInfo False
  withFastStore' $ \db -> deleteGroup db user gInfo

runRelayGroupLinkChecks :: User -> CM ()
runRelayGroupLinkChecks user = do
  interval <- asks (relayChecksInterval . config)
  liftIO $ threadDelay' $ diffToMicroseconds interval
  forever $ do
    flip catchAllErrors eToView $ do
      lift waitChatStartedAndActivated
      checkRelayServedGroups
      checkRelayInactiveGroups
    liftIO $ threadDelay' $ diffToMicroseconds interval
  where
    checkRelayServedGroups = do
      cxt <- chatStoreCxt
      relayGroups <- withStore $ \db -> getRelayServedGroups db cxt user
      forM_ relayGroups $ \g@(GIK gInfo@GroupInfo {groupProfile = gp} _) -> flip catchAllErrors eToView $ do
        case publicGroup gp of
          Just PublicGroupProfile {groupLink = sLnk} -> do
            (_, ContactLinkData _ UserContactData {relays = relayLinks}, _, _) <-
              getShortLinkConnReq' NRMBackground user sLnk
            gLink_ <- withStore' $ \db -> runExceptT $ getGroupLink db user gInfo
            case gLink_ of
              Right GroupLink {connLinkContact = CCLink _ (Just ourLink)} ->
                if ourLink `elem` relayLinks
                  then do
                    -- TODO [relays] emit event to UI when relay own status promoted to RSActive
                    -- CEvtGroupRelayUpdated requires GroupRelay (owner-side), not available on relay side
                    void $ withStore' $ \db -> updateRelayOwnStatus_ db gInfo RSActive
                  else void $ withStore' $ \db -> updateRelayOwnStatusFromTo db gInfo RSActive RSInactive
              _ -> pure ()
          _ -> pure ()
        sendRelayCapIfNeeded user g
    checkRelayInactiveGroups = do
      cxt <- chatStoreCxt
      ttl <- asks (relayInactiveTTL . config)
      inactiveGroups <- withStore' $ \db -> getRelayInactiveGroups db cxt user ttl
      forM_ inactiveGroups $ \gInfo -> flip catchAllErrors eToView $
        deleteGroupConnections user gInfo False

expireChatItems :: User -> Int64 -> Bool -> CM ()
expireChatItems user@User {userId} globalTTL sync = do
  currentTs <- liftIO getCurrentTime
  cxt <- chatStoreCxt
  -- this is to keep group messages created during last 12 hours even if they're expired according to item_ts
  let createdAtCutoff = addUTCTime (-43200 :: NominalDiffTime) currentTs
  lift waitChatStartedAndActivated
  contactIds <- withStore' $ \db -> getUserContactsToExpire db user globalTTL
  loop contactIds $ expireContactChatItems user cxt globalTTL
  lift waitChatStartedAndActivated
  groupIds <- withStore' $ \db -> getUserGroupsToExpire db user globalTTL
  loop groupIds $ expireGroupChatItems user cxt globalTTL createdAtCutoff
  where
    loop :: [Int64] -> (Int64 -> CM ()) -> CM ()
    loop [] _ = pure ()
    loop (a : as) process = continue $ do
      process a `catchAllErrors` eToView
      loop as process
    continue :: CM () -> CM ()
    continue a =
      if sync
        then a
        else do
          expireFlags <- asks expireCIFlags
          expire <- atomically $ TM.lookup userId expireFlags
          when (expire == Just True) $ threadDelay 100000 >> a

expireContactChatItems :: User -> StoreCxt -> Int64 -> ContactId -> CM ()
expireContactChatItems user cxt globalTTL ctId =
  -- reading contacts and groups inside the loop,
  -- to allow ttl changing while processing and to reduce memory usage
  tryAllErrors (withStore $ \db -> getContact db cxt user ctId) >>= mapM_ process
  where
    process ct@Contact {chatItemTTL} =
      withExpirationDate globalTTL chatItemTTL $ \expirationDate -> do
        lift waitChatStartedAndActivated
        filesInfo <- withStore' $ \db -> getContactExpiredFileInfo db user ct expirationDate
        deleteCIFiles user filesInfo
        withStore' $ \db -> deleteContactExpiredCIs db user ct expirationDate

expireGroupChatItems :: User -> StoreCxt -> Int64 -> UTCTime -> GroupId -> CM ()
expireGroupChatItems user cxt globalTTL createdAtCutoff groupId =
  tryAllErrors (withStore $ \db -> getGroupInfo db cxt user groupId) >>= mapM_ process
  where
    process gInfo@GroupInfo {chatItemTTL} =
      withExpirationDate globalTTL chatItemTTL $ \expirationDate -> do
        lift waitChatStartedAndActivated
        filesInfo <- withStore' $ \db -> getGroupExpiredFileInfo db user gInfo expirationDate createdAtCutoff
        deleteCIFiles user filesInfo
        withStore' $ \db -> deleteGroupExpiredCIs db user gInfo expirationDate createdAtCutoff
        membersToDelete <- withStore' $ \db -> getGroupMembersForExpiration db cxt user gInfo
        forM_ membersToDelete $ \m -> withStore' $ \db -> deleteGroupMember db user m

withExpirationDate :: Int64 -> Maybe Int64 -> (UTCTime -> CM ()) -> CM ()
withExpirationDate globalTTL chatItemTTL action = do
  currentTs <- liftIO getCurrentTime
  let ttl = fromMaybe globalTTL chatItemTTL
  when (ttl > 0) $ action $ addUTCTime (-1 * fromIntegral ttl) currentTs

chatCommandP :: Parser ChatCommand
chatCommandP =
  choice
    [ "/mute " *> ((`SetShowMessages` MFNone) <$> chatNameP),
      "/unmute " *> ((`SetShowMessages` MFAll) <$> chatNameP),
      "/unmute mentions " *> ((`SetShowMessages` MFMentions) <$> chatNameP),
      "/receipts " *> (SetSendReceipts <$> chatNameP <* " " <*> ((Just <$> onOffP) <|> ("default" $> Nothing))),
      "/block #" *> (SetShowMemberMessages <$> displayNameP <* A.space <*> (char_ '@' *> displayNameP) <*> pure False),
      "/unblock #" *> (SetShowMemberMessages <$> displayNameP <* A.space <*> (char_ '@' *> displayNameP) <*> pure True),
      "/_create user " *> (CreateActiveUser <$> jsonP),
      "/create user " *> (CreateActiveUser <$> newUserP False),
      "/create chat relay user " *> (CreateActiveUser <$> newUserP True),
      "/create bot " *> (CreateActiveUser <$> newBotUserP),
      "/users" $> ListUsers,
      "/_user " *> (APISetActiveUser <$> A.decimal <*> optional (A.space *> jsonP)),
      ("/user " <|> "/u ") *> (SetActiveUser <$> displayNameP <*> optional (A.space *> pwdP)),
      "/set receipts all " *> (SetAllContactReceipts <$> onOffP),
      "/_set receipts contacts " *> (APISetUserContactReceipts <$> A.decimal <* A.space <*> receiptSettings),
      "/set receipts contacts " *> (SetUserContactReceipts <$> receiptSettings),
      "/_set receipts groups " *> (APISetUserGroupReceipts <$> A.decimal <* A.space <*> receiptSettings),
      "/set receipts groups " *> (SetUserGroupReceipts <$> receiptSettings),
      "/_set accept member contacts " *> (APISetUserAutoAcceptMemberContacts <$> A.decimal <* A.space <*> onOffP),
      "/set accept member contacts " *> (SetUserAutoAcceptMemberContacts <$> onOffP),
      "/_set accept group invitations " *> (APISetUserAutoAcceptGroupInvitations <$> A.decimal <* A.space <*> onOffP),
      "/set accept group invitations " *> (SetUserAutoAcceptGroupInvitations <$> onOffP),
      "/_hide user " *> (APIHideUser <$> A.decimal <* A.space <*> jsonP),
      "/_unhide user " *> (APIUnhideUser <$> A.decimal <* A.space <*> jsonP),
      "/_mute user " *> (APIMuteUser <$> A.decimal),
      "/_unmute user " *> (APIUnmuteUser <$> A.decimal),
      "/hide user " *> (HideUser <$> pwdP),
      "/unhide user " *> (UnhideUser <$> pwdP),
      "/mute user" $> MuteUser,
      "/unmute user" $> UnmuteUser,
      "/set client service " *> (SetClientService <$> A.decimal <* A.char ':' <*> displayNameP <* A.space <*> onOffP),
      "/_delete user " *> (APIDeleteUser <$> A.decimal <* " del_smp=" <*> onOffP <*> optional (A.space *> jsonP)),
      "/delete user " *> (DeleteUser <$> displayNameP <*> pure True <*> optional (A.space *> pwdP)),
      ("/user" <|> "/u") $> ShowActiveUser,
      "/_start " *> do
        mainApp <- "main=" *> onOffP
        enableSndFiles <- " snd_files=" *> onOffP <|> pure mainApp
        serviceRequests <- " service_requests=" *> onOffP <|> pure False
        pure StartChat {mainApp, enableSndFiles, serviceRequests},
      "/_start" $> StartChat {mainApp = True, enableSndFiles = True, serviceRequests = False},
      "/_check running" $> CheckChatRunning,
      "/_stop" $> APIStopChat,
      "/_app activate restore=" *> (APIActivateChat <$> onOffP),
      "/_app activate" $> APIActivateChat True,
      "/_app suspend " *> (APISuspendChat <$> A.decimal),
      "/_connections diff" *> (ShowConnectionsDiff <$> (" show_ids=" *> onOffP <|> pure False)),
      "/_resubscribe all" $> ResubscribeAllConnections,
      -- deprecated, use /set file paths
      "/_temp_folder " *> (SetTempFolder <$> filePath),
      -- /_files_folder deprecated, use /set file paths
      ("/_files_folder " <|> "/files_folder ") *> (SetFilesFolder <$> filePath),
      -- deprecated, use /set file paths
      "/remote_hosts_folder " *> (SetRemoteHostsFolder <$> filePath),
      "/set file paths " *> (APISetAppFilePaths <$> jsonP),
      "/_files_encrypt " *> (APISetEncryptLocalFiles <$> onOffP),
      "/contact_merge " *> (SetContactMergeEnabled <$> onOffP),
#if !defined(dbPostgres)
      "/_db export " *> (APIExportArchive <$> jsonP),
      "/db export" $> ExportArchive,
      "/_db import " *> (APIImportArchive <$> jsonP),
      "/_db delete" $> APIDeleteStorage,
      "/_db encryption " *> (APIStorageEncryption <$> jsonP),
      "/db encrypt " *> (APIStorageEncryption . dbEncryptionConfig "" <$> dbKeyP),
      "/db key " *> (APIStorageEncryption <$> (dbEncryptionConfig <$> dbKeyP <* A.space <*> dbKeyP)),
      "/db decrypt " *> (APIStorageEncryption . (`dbEncryptionConfig` "") <$> dbKeyP),
      "/db test key " *> (TestStorageEncryption <$> dbKeyP),
      "/sql slow" $> SlowSQLQueries,
#endif
      "/_save app settings" *> (APISaveAppSettings <$> jsonP),
      "/_get app settings" *> (APIGetAppSettings <$> optional (A.space *> jsonP)),
      "/sql chat " *> (ExecChatStoreSQL <$> textP),
      "/sql agent " *> (ExecAgentStoreSQL <$> textP),
      "/_get tags " *> (APIGetChatTags <$> A.decimal),
      "/_get chats "
        *> ( APIGetChats
              <$> A.decimal
              <*> (" pcc=on" $> True <|> " pcc=off" $> False <|> pure False)
              <*> optional (A.space *> paginationByTimeP)
              <*> (A.space *> jsonP <|> pure clqNoFilters)
           ),
      "/_get chat " *> (APIGetChat <$> chatRefP <*> optional (" content=" *> strP) <* A.space <*> chatPaginationP <*> optional (" search=" *> textP)),
      "/_get content types " *> (APIGetChatContentTypes <$> chatRefP),
      "/_get items " *> (APIGetChatItems <$> chatPaginationP <*> optional (" search=" *> textP)),
      "/_get item info " *> (APIGetChatItemInfo <$> chatRefP <* A.space <*> A.decimal),
      "/_send " *> (APISendMessages <$> sendRefP <*> liveMessageP <*> sendMessageTTLP <*> signMessagesP <*> (" json " *> jsonP <|> " text " *> composedMessagesTextP)),
      "/_create tag " *> (APICreateChatTag <$> jsonP),
      "/_tags " *> (APISetChatTags <$> chatRefP <*> optional _strP),
      "/_delete tag " *> (APIDeleteChatTag <$> A.decimal),
      "/_update tag " *> (APIUpdateChatTag <$> A.decimal <* A.space <*> jsonP),
      "/_reorder tags " *> (APIReorderChatTags <$> strP),
      "/_create *" *> (APICreateChatItems <$> A.decimal <*> (" json " *> jsonP <|> " text " *> composedMessagesTextP)),
      "/_report #" *> (APIReportMessage <$> A.decimal <* A.space <*> A.decimal <*> (" reason=" *> strP) <*> (A.space *> textP <|> pure "")),
      "/report #" *> (ReportMessage <$> displayNameP <*> optional (" @" *> displayNameP) <*> _strP <* A.space <*> msgTextP),
      "/_update item " *> (APIUpdateChatItem <$> chatRefP <* A.space <*> A.decimal <*> liveMessageP <*> (" json" *> jsonP <|> " text " *> updatedMessagesTextP)),
      "/_delete item " *> (APIDeleteChatItem <$> chatRefP <*> _strP <*> _strP),
      "/_delete member item #" *> (APIDeleteMemberChatItem <$> A.decimal <*> _strP),
      "/_archive reports #" *> (APIArchiveReceivedReports <$> A.decimal),
      "/_delete reports #" *> (APIDeleteReceivedReports <$> A.decimal <*> _strP <*> _strP),
      "/_reaction " *> (APIChatItemReaction <$> chatRefP <* A.space <*> A.decimal <* A.space <*> onOffP <* A.space <*> (knownReaction <$?> jsonP)),
      "/_reaction members " *> (APIGetReactionMembers <$> A.decimal <* " #" <*> A.decimal <* A.space <*> A.decimal <* A.space <*> (knownReaction <$?> jsonP)),
      "/_forward plan " *> (APIPlanForwardChatItems <$> chatRefP <*> _strP),
      "/_forward " *> (APIForwardChatItems <$> chatRefP <*> (" as_group=" *> onOffP <|> pure False) <* A.space <*> chatRefP <*> _strP <*> sendMessageTTLP),
      "/_share chat content " *> (APIShareChatMsgContent <$> chatRefP <* A.space <*> sendRefP),
      "/_share address " *> (APIShareMyAddress <$> sendRefP),
      "/_read user " *> (APIUserRead <$> A.decimal),
      "/read user" $> UserRead,
      "/_read chat " *> (APIChatRead <$> chatRefP),
      "/_read chat items " *> (APIChatItemsRead <$> chatRefP <*> _strP),
      "/_unread chat " *> (APIChatUnread <$> chatRefP <* A.space <*> onOffP),
      "/_delete " *> (APIDeleteChat <$> chatRefP <*> chatDeleteMode <*> optional (" notice=" *> jsonP)),
      "/_clear chat " *> (APIClearChat <$> chatRefP),
      "/_accept" *> (APIAcceptContact <$> incognitoOnOffP <* A.space <*> A.decimal),
      "/_reject " *> (APIRejectContact <$> A.decimal <*> (" notify=" *> onOffP <|> pure False)),
      "/_service_request " *> (APISendServiceRequest <$> A.decimal <* A.space <*> strP <*> optional (" timeout=" *> (realToFrac <$> A.double)) <*> optional (" sign_key=" *> strP) <* A.space <*> jsonP),
      "/_redeem_badge_code " *> (APIRedeemBadgeCode <$> A.decimal <* A.space <*> textP),
      "/_badge purchase " *> (APIPurchaseBadge <$> A.decimal <*> optional (" invoice=" *> (safeDecodeUtf8 <$> A.takeTill (== ' '))) <*> (" listed" $> SROListed <|> " restored" $> SRORestored <|> pure SROPurchased) <* A.space <*> jsonP),
      "/_badge subscription " *> (APISetBadgeSubscriptionStatus <$> subscriptionStateP <* A.space <*> jsonP),
      "/_badge invoice " *> (APICreateBadgeInvoice <$> A.decimal),
      "/_badge state " *> (APIGetBadgeState <$> A.decimal),
      "/_badge ledger " *> (APIGetBadgeLedger <$> A.decimal <* A.space <*> A.decimal),
      "/_badge ack " *> (APIAckBadgeAlert <$> A.decimal <* A.space <*> A.decimal <* A.space <*> badgeAlertKindP <* A.space <*> onOffP <* A.space <*> textP),
      "/_badge request " *> (APIRequestBadge <$> A.decimal),
      "/_store service " *> (APISetStoreService <$> strP),
      "/_service_response " *> (APISendServiceResponse <$> A.decimal <* A.space <*> strP <* A.space <*> jsonP),
      "/_wallet create new" $> APICreateWallet,
      "/_wallet create account " *> (APICreateWalletAccount <$> A.decimal),
      "/_wallet export master" $> APIExportWalletMnemonic,
      "/_wallet delete" $> APIDeleteWallet,
      "/_wallet " *> (APIGetWallet <$> A.decimal),
      "/_name code " *> (APICheckNameCode <$> A.decimal <* A.space <*> textP),
      "/_name search " *> (APISearchName <$> A.decimal <* A.space <*> (StrJSON <$> strP)),
      "/_name order " *> (APICreateNameOrder <$> A.decimal <* A.space <*> (StrJSON <$> strP) <* A.space <*> nameOpensP <*> optional (A.space *> textP)),
      "/_name browser " *> (APIPayNameInBrowser <$> A.decimal <* A.space <*> A.decimal <* A.space <*> strP),
      "/_name delete " *> (APIDeleteNameOrder <$> A.decimal <* A.space <*> A.decimal),
      "/_name register " *> (APIRegisterNameWithCode <$> A.decimal <* A.space <*> A.decimal <* A.space <*> strP),
      "/_name orders " *> (APIGetNameOrders <$> A.decimal),
      "/_name terms " *> (APIGetNameTerms <$> A.decimal <* A.space <*> (StrJSON <$> strP)),
      "/_name remove " *> (APIRemoveOrderName <$> A.decimal <* A.space <*> A.decimal),
      "/_name sign " *> (APISignNameOrder <$> A.decimal <* A.space <*> A.decimal <* A.space <*> strP),
      "/_name move " *> (APIMoveName <$> A.decimal <* A.space <*> (safeDecodeUtf8 <$> A.takeTill (== ' ')) <* A.space <*> strP),
      "/_name select " *> (APISelectOrderName <$> A.decimal <* A.space <*> A.decimal <* A.space <*> (StrJSON <$> strP) <* A.space <*> nameOpensP <* A.space <*> strP),
      "/name code " *> (CheckNameCode <$> textP),
      "/name search " *> (SearchName . StrJSON <$> strP),
      "/name register " *> (RegisterName <$> (StrJSON <$> strP) <* A.space <*> (safeDecodeUtf8 <$> A.takeTill (== ' ')) <*> (" nothing" $> NONothing <|> pure NOAddress) <*> optional (" terms=" *> strP)),
      "/name orders" $> GetNameOrders,
      "/_call invite @" *> (APISendCallInvitation <$> A.decimal <* A.space <*> jsonP),
      "/call " *> char_ '@' *> (SendCallInvitation <$> displayNameP <*> pure defaultCallType),
      "/_call reject @" *> (APIRejectCall <$> A.decimal),
      "/_call offer @" *> (APISendCallOffer <$> A.decimal <* A.space <*> jsonP),
      "/_call answer @" *> (APISendCallAnswer <$> A.decimal <* A.space <*> jsonP),
      "/_call extra @" *> (APISendCallExtraInfo <$> A.decimal <* A.space <*> jsonP),
      "/_call end @" *> (APIEndCall <$> A.decimal),
      "/_call status @" *> (APICallStatus <$> A.decimal <* A.space <*> strP),
      "/_call get" $> APIGetCallInvitations,
      "/_profile " *> (APIUpdateProfile <$> A.decimal <* A.space <*> jsonP),
      "/_set domain " *> (APISetUserDomain <$> A.decimal <*> optional (A.space *> (StrJSON <$> strP))),
      "/_set alias @" *> (APISetContactAlias <$> A.decimal <*> (A.space *> textP <|> pure "")),
      "/_set alias #" *> (APISetGroupAlias <$> A.decimal <*> (A.space *> textP <|> pure "")),
      "/_set alias :" *> (APISetConnectionAlias <$> A.decimal <*> (A.space *> textP <|> pure "")),
      "/_set prefs @" *> (APISetContactPrefs <$> A.decimal <* A.space <*> jsonP),
      "/_set theme user " *> (APISetUserUIThemes <$> A.decimal <*> optional (A.space *> jsonP)),
      "/_set theme " *> (APISetChatUIThemes <$> chatRefP <*> optional (A.space *> jsonP)),
      "/_set custom #" *> (APISetGroupCustomData <$> A.decimal <*> optional (A.space *> jsonP)),
      "/_set custom @" *> (APISetContactCustomData <$> A.decimal <*> optional (A.space *> jsonP)),
      "/_ntf get" $> APIGetNtfToken,
      "/_ntf register " *> (APIRegisterToken <$> strP_ <*> strP),
      "/_ntf verify " *> (APIVerifyToken <$> strP <* A.space <*> strP <* A.space <*> strP),
      "/_ntf check " *> (APICheckToken <$> strP),
      "/_ntf delete " *> (APIDeleteToken <$> strP),
      "/_ntf conns " *> (APIGetNtfConns <$> strP <* A.space <*> strP),
      "/_ntf conn messages " *> (APIGetConnNtfMessages <$> connMsgsP),
      "/_add #" *> (APIAddMember <$> A.decimal <* A.space <*> A.decimal <*> memberRole),
      "/_add #" *> (APIAddMemberViaGroup <$> A.decimal <* " #" <*> A.decimal <* A.space <*> A.decimal <*> memberRole),
      "/_join #" *> (APIJoinGroup <$> A.decimal <*> pure MFAll), -- needs to be changed to support in UI
      "/_accept member #" *> (APIAcceptMember <$> A.decimal <* A.space <*> A.decimal <*> memberRole),
      "/_delete member chat #" *> (APIDeleteMemberSupportChat <$> A.decimal <* A.space <*> A.decimal),
      "/_member role #" *> (APIMembersRole <$> A.decimal <*> _strP <*> memberRole),
      "/_block #" *> (APIBlockMembersForAll <$> A.decimal <*> _strP <* " blocked=" <*> onOffP),
      "/_remove #" *> (APIRemoveMembers <$> A.decimal <*> _strP <*> (" messages=" *> onOffP <|> pure False) <*> optional (" notice=" *> jsonP)),
      "/_leave #" *> (APILeaveGroup <$> A.decimal),
      "/_members #" *> (APIListMembers <$> A.decimal),
      -- "/_archive conversations #" *> (APIArchiveGroupConversations <$> A.decimal <*> _strP),
      -- "/_delete conversations #" *> (APIDeleteGroupConversations <$> A.decimal <*> _strP),
      "/_server test " *> (APITestProtoServer <$> A.decimal <* A.space <*> strP),
      "/smp test " *> (TestProtoServer . AProtoServerWithAuth SPSMP <$> strP),
      "/xftp test " *> (TestProtoServer . AProtoServerWithAuth SPXFTP <$> strP),
      "/ntf test " *> (TestProtoServer . AProtoServerWithAuth SPNTF <$> strP),
      "/smp " *> (SetUserProtoServers (AProtocolType SPSMP) . map (AProtoServerWithAuth SPSMP) <$> protocolServersP),
      "/xftp " *> (SetUserProtoServers (AProtocolType SPXFTP) . map (AProtoServerWithAuth SPXFTP) <$> protocolServersP),
      "/smp" $> GetUserProtoServers (AProtocolType SPSMP),
      "/xftp" $> GetUserProtoServers (AProtocolType SPXFTP),
      "/_relay test " *> (APITestChatRelay <$> A.decimal <* A.space <*> strP),
      "/relay test " *> (TestChatRelay <$> strP),
      "/_relay allow #" *> (APIAllowRelayGroup <$> A.decimal),
      "/group allow #" *> (AllowRelayGroup <$> displayNameP),
      "/relays " *> (SetUserChatRelays <$> chatRelaysP),
      "/relays" $> GetUserChatRelays,
      "/_operators" $> APIGetServerOperators,
      "/_operators " *> (APISetServerOperators <$> jsonP),
      "/operators " *> (SetServerOperators . L.fromList <$> operatorRolesP `A.sepBy1` A.char ','),
      "/_servers " *> (APIGetUserServers <$> A.decimal),
      "/_servers " *> (APISetUserServers <$> A.decimal <* A.space <*> jsonP),
      "/_validate_servers " *> (APIValidateServers <$> A.decimal <* A.space <*> jsonP),
      "/_conditions" $> APIGetUsageConditions,
      "/_conditions_notified " *> (APISetConditionsNotified <$> A.decimal),
      "/_accept_conditions " *> (APIAcceptConditions <$> A.decimal <*> _strP),
      "/_ttl " *> (APISetChatItemTTL <$> A.decimal <* A.space <*> A.decimal),
      "/_ttl " *> (APISetChatTTL <$> A.decimal <* A.space <*> chatRefP <* A.space <*> ciTTLDecimal),
      "/_ttl " *> (APIGetChatItemTTL <$> A.decimal),
      "/ttl " *> (SetChatItemTTL <$> ciTTL),
      "/ttl" $> GetChatItemTTL,
      "/ttl " *> (SetChatTTL <$> chatNameP <* A.space <*> (("default" $> Nothing) <|> (Just <$> ciTTL))),
      "/ttl " *> (GetChatTTL <$> chatNameP),
      "/_network info " *> (APISetNetworkInfo <$> jsonP),
      "/_network " *> (APISetNetworkConfig <$> jsonP),
      ("/network " <|> "/net ") *> (SetNetworkConfig <$> netCfgP),
      ("/network" <|> "/net") $> APIGetNetworkConfig,
      "/reconnect " *> (ReconnectServer <$> A.decimal <* A.space <*> strP),
      "/reconnect" $> ReconnectAllServers,
      "/_settings " *> (APISetChatSettings <$> chatRefP <* A.space <*> jsonP),
      "/_member settings #" *> (APISetMemberSettings <$> A.decimal <* A.space <*> A.decimal <* A.space <*> jsonP),
      "/_info #" *> (APIGroupMemberInfo <$> A.decimal <* A.space <*> A.decimal),
      "/_info #" *> (APIGroupInfo <$> A.decimal),
      "/_get group link data #" *> (APIGetUpdatedGroupLinkData <$> A.decimal),
      "/_info @" *> (APIContactInfo <$> A.decimal),
      ("/info #" <|> "/i #") *> (GroupMemberInfo <$> displayNameP <* A.space <* char_ '@' <*> displayNameP),
      ("/info #" <|> "/i #") *> (ShowGroupInfo <$> displayNameP),
      ("/info " <|> "/i ") *> char_ '@' *> (ContactInfo <$> displayNameP),
      "/_queue info #" *> (APIGroupMemberQueueInfo <$> A.decimal <* A.space <*> A.decimal),
      "/_queue info @" *> (APIContactQueueInfo <$> A.decimal),
      ("/queue info #" <|> "/qi #") *> (GroupMemberQueueInfo <$> displayNameP <* A.space <* char_ '@' <*> displayNameP),
      ("/queue info " <|> "/qi ") *> char_ '@' *> (ContactQueueInfo <$> displayNameP),
      "/_switch #" *> (APISwitchGroupMember <$> A.decimal <* A.space <*> A.decimal),
      "/_switch @" *> (APISwitchContact <$> A.decimal),
      "/_abort switch #" *> (APIAbortSwitchGroupMember <$> A.decimal <* A.space <*> A.decimal),
      "/_abort switch @" *> (APIAbortSwitchContact <$> A.decimal),
      "/_sync #" *> (APISyncGroupMemberRatchet <$> A.decimal <* A.space <*> A.decimal <*> (" force=on" $> True <|> pure False)),
      "/_sync @" *> (APISyncContactRatchet <$> A.decimal <*> (" force=on" $> True <|> pure False)),
      "/switch #" *> (SwitchGroupMember <$> displayNameP <* A.space <* char_ '@' <*> displayNameP),
      "/switch " *> char_ '@' *> (SwitchContact <$> displayNameP),
      "/abort switch #" *> (AbortSwitchGroupMember <$> displayNameP <* A.space <* char_ '@' <*> displayNameP),
      "/abort switch " *> char_ '@' *> (AbortSwitchContact <$> displayNameP),
      "/sync #" *> (SyncGroupMemberRatchet <$> displayNameP <* A.space <* char_ '@' <*> displayNameP <*> (" force=on" $> True <|> pure False)),
      "/sync " *> char_ '@' *> (SyncContactRatchet <$> displayNameP <*> (" force=on" $> True <|> pure False)),
      "/_get code @" *> (APIGetContactCode <$> A.decimal),
      "/_get code #" *> (APIGetGroupMemberCode <$> A.decimal <* A.space <*> A.decimal),
      "/_verify code @" *> (APIVerifyContact <$> A.decimal <*> optional (A.space *> verifyCodeP)),
      "/_verify code #" *> (APIVerifyGroupMember <$> A.decimal <* A.space <*> A.decimal <*> optional (A.space *> verifyCodeP)),
      "/_enable @" *> (APIEnableContact <$> A.decimal),
      "/_enable #" *> (APIEnableGroupMember <$> A.decimal <* A.space <*> A.decimal),
      "/code " *> char_ '@' *> (GetContactCode <$> displayNameP),
      "/code #" *> (GetGroupMemberCode <$> displayNameP <* A.space <* char_ '@' <*> displayNameP),
      "/verify " *> char_ '@' *> (VerifyContact <$> displayNameP <*> optional (A.space *> verifyCodeP)),
      "/verify #" *> (VerifyGroupMember <$> displayNameP <* A.space <* char_ '@' <*> displayNameP <*> optional (A.space *> verifyCodeP)),
      "/enable " *> char_ '@' *> (EnableContact <$> displayNameP),
      "/enable #" *> (EnableGroupMember <$> displayNameP <* A.space <* char_ '@' <*> displayNameP),
      ("/help files" <|> "/help file" <|> "/hf") $> ChatHelp HSFiles,
      ("/help groups" <|> "/help group" <|> "/hg") $> ChatHelp HSGroups,
      ("/help contacts" <|> "/help contact" <|> "/hc") $> ChatHelp HSContacts,
      ("/help address" <|> "/ha") $> ChatHelp HSMyAddress,
      ("/help incognito" <|> "/hi") $> ChatHelp HSIncognito,
      ("/help messages" <|> "/hm") $> ChatHelp HSMessages,
      ("/help remote" <|> "/hr") $> ChatHelp HSRemote,
      ("/help settings" <|> "/hs") $> ChatHelp HSSettings,
      ("/help db" <|> "/hd") $> ChatHelp HSDatabase,
      ("/help" <|> "/h") $> ChatHelp HSMain,
      ("/group" <|> "/g") *> (NewGroup <$> incognitoP <* A.space <* char_ '#' <*> groupProfile),
      "/_group " *> (APINewGroup <$> A.decimal <*> incognitoOnOffP <* A.space <*> jsonP),
      ("/public group" <|> "/pg") *> (NewPublicGroup <$> incognitoP <* " relays=" <*> strP <* A.space <* char_ '#' <*> channelProfile),
      "/_public group " *> (APINewPublicGroup <$> A.decimal <*> incognitoOnOffP <*> _strP <* A.space <*> jsonP),
      "/_get relays #" *> (APIGetGroupRelays <$> A.decimal),
      "/_add relays #" *> (APIAddGroupRelays <$> A.decimal <*> _strP),
      ("/add " <|> "/a ") *> char_ '#' *> (AddMember <$> displayNameP <* A.space <* char_ '@' <*> displayNameP <*> (memberRole <|> pure GRMember)),
      ("/join " <|> "/j ") *> char_ '#' *> (JoinGroup <$> displayNameP <*> (" mute" $> MFNone <|> pure MFAll)),
      "/accept member " *> char_ '#' *> (AcceptMember <$> displayNameP <* A.space <* char_ '@' <*> displayNameP <*> (memberRole <|> pure GRMember)),
      ("/member role " <|> "/mr ") *> char_ '#' *> (MemberRole <$> displayNameP <* A.space <* char_ '@' <*> displayNameP <*> memberRole),
      "/block for all #" *> (BlockForAll <$> displayNameP <* A.space <*> (char_ '@' *> displayNameP) <*> pure True),
      "/unblock for all #" *> (BlockForAll <$> displayNameP <* A.space <*> (char_ '@' *> displayNameP) <*> pure False),
      ("/remove " <|> "/rm ") *> char_ '#' *> (RemoveMembers <$> displayNameP <* A.space <*> (L.fromList <$> (char_ '@' *> displayNameP) `A.sepBy1'` A.char ',') <*> (" messages=" *> onOffP <|> pure False) <*> optional (" notice=" *> jsonP)),
      ("/leave " <|> "/l ") *> char_ '#' *> (LeaveGroup <$> displayNameP),
      ("/delete #" <|> "/d #") *> (DeleteGroup <$> displayNameP),
      ("/delete " <|> "/d ") *> char_ '@' *> (DeleteContact <$> displayNameP <*> chatDeleteMode),
      "/clear *" $> ClearNoteFolder,
      "/clear #" *> (ClearGroup <$> displayNameP),
      "/clear " *> char_ '@' *> (ClearContact <$> displayNameP),
      ("/members " <|> "/ms ") *> char_ '#' *> (ListMembers <$> displayNameP),
      "/member support chats #" *> (ListMemberSupportChats <$> displayNameP),
      "/_groups " *> (APIListGroups <$> A.decimal <*> optional (" @" *> A.decimal) <*> optional (A.space *> textP)),
      ("/groups" <|> "/gs") *> (ListGroups <$> optional (" @" *> displayNameP) <*> optional (A.space *> textP)),
      "/_group_profile #" *> (APIUpdateGroupProfile <$> A.decimal <* A.space <*> jsonP),
      ("/group_profile " <|> "/gp ") *> char_ '#' *> (UpdateGroupNames <$> displayNameP <* A.space <*> groupProfile),
      ("/group_profile " <|> "/gp ") *> char_ '#' *> (ShowGroupProfile <$> displayNameP),
      "/public group access " *> char_ '#' *> (SetPublicGroupAccess <$> displayNameP <*> publicGroupAccessP),
      "/group_descr " *> char_ '#' *> (UpdateGroupDescription <$> displayNameP <*> optional (A.space *> msgTextP)),
      "/set welcome " *> char_ '#' *> (UpdateGroupDescription <$> displayNameP <* A.space <*> (Just <$> msgTextP)),
      "/delete welcome " *> char_ '#' *> (UpdateGroupDescription <$> displayNameP <*> pure Nothing),
      "/show welcome " *> char_ '#' *> (ShowGroupDescription <$> displayNameP),
      "/_public group access #" *> (APISetPublicGroupAccess <$> A.decimal <* A.space <*> jsonP),
      "/_create link #" *> (APICreateGroupLink <$> A.decimal <*> (memberRole <|> pure GRMember)),
      "/_set link role #" *> (APIGroupLinkMemberRole <$> A.decimal <*> memberRole),
      "/_delete link #" *> (APIDeleteGroupLink <$> A.decimal),
      "/_get link #" *> (APIGetGroupLink <$> A.decimal),
      "/_short link #" *> (APIAddGroupShortLink <$> A.decimal),
      "/create link #" *> (CreateGroupLink <$> displayNameP <*> (memberRole <|> pure GRMember)),
      "/set link role #" *> (GroupLinkMemberRole <$> displayNameP <*> memberRole),
      "/delete link #" *> (DeleteGroupLink <$> displayNameP),
      "/show link #" *> (ShowGroupLink <$> displayNameP),
      "/_create member contact #" *> (APICreateMemberContact <$> A.decimal <* A.space <*> A.decimal),
      "/_invite member contact @" *> (APISendMemberContactInvitation <$> A.decimal <*> optional (A.space *> msgContentP)),
      "/_accept member contact @" *> (APIAcceptMemberContact <$> A.decimal),
      (">#" <|> "> #") *> (SendGroupMessageQuote <$> displayNameP <* A.space <*> pure Nothing <*> quotedMsg <*> msgTextP),
      (">#" <|> "> #") *> (SendGroupMessageQuote <$> displayNameP <* A.space <* char_ '@' <*> (Just <$> displayNameP) <* A.space <*> quotedMsg <*> msgTextP),
      "/_contacts " *> (APIListContacts <$> A.decimal),
      "/contacts" $> ListContacts,
      "/_connect plan " *> (APIConnectPlan <$> A.decimal <* A.space <*> ((Just <$> strP) <|> A.takeTill (== ' ') $> Nothing) <*> ((" resolve=" *> planResolveModeP) <|> pure PRMUnknown) <*> optional (" sig=" *> jsonP)),
      "/_prepare contact " *> (APIPrepareContact <$> A.decimal <* A.space <*> connLinkP <*> optional (" domain=" *> (StrJSON <$> strP)) <* A.space <*> jsonP),
      "/_prepare group " *> (APIPrepareGroup <$> A.decimal <* A.space <*> connLinkP' <*> (" direct=" *> onOffP <|> pure True) <*> optional (" domain=" *> (StrJSON <$> strP)) <* A.space <*> jsonP),
      "/_set contact user @" *> (APIChangePreparedContactUser <$> A.decimal <* A.space <*> A.decimal),
      "/_set group user #" *> (APIChangePreparedGroupUser <$> A.decimal <* A.space <*> A.decimal),
      "/_connect contact @" *> (APIConnectPreparedContact <$> A.decimal <*> incognitoOnOffP <*> optional (A.space *> msgContentP)),
      "/_connect group #" *> (APIConnectPreparedGroup <$> A.decimal <*> incognitoOnOffP <*> optional (A.space *> ownerContactP) <*> optional (A.space *> msgContentP)),
      "/_connect " *> (APIAddContact <$> A.decimal <*> incognitoOnOffP),
      "/_connect " *> (APIConnect <$> A.decimal <*> incognitoOnOffP <* A.space <*> connLinkP_),
      "/_set incognito :" *> (APISetConnectionIncognito <$> A.decimal <* A.space <*> onOffP),
      "/_set conn user :" *> (APIChangeConnectionUser <$> A.decimal <* A.space <*> A.decimal),
      ("/connect" <|> "/c") *> (AddContact <$> incognitoP),
      ("/connect" <|> "/c") *> (Connect <$> incognitoP <* A.space <*> ((Just <$> strP) <|> A.takeTill isSpace $> Nothing)),
      "/_verify domain @" *> (APIVerifyContactDomain <$> A.decimal),
      "/_verify domain #" *> (APIVerifyGroupDomain <$> A.decimal),
      ForwardMessage <$> chatNameP <* " <- @" <*> displayNameP <* A.space <*> msgTextP,
      ForwardGroupMessage <$> chatNameP <* " <- #" <*> displayNameP <* A.space <* A.char '@' <*> (Just <$> displayNameP) <* A.space <*> msgTextP,
      ForwardGroupMessage <$> chatNameP <* " <- #" <*> displayNameP <*> pure Nothing <* A.space <*> msgTextP,
      ForwardLocalMessage <$> chatNameP <* " <- * " <*> msgTextP,
      "/share chat #" *> (SharePublicGroup <$> displayNameP <* A.space <*> chatNameP),
      "/share address " *> (ShareMyAddress <$> chatNameP),
      SendMessage <$> sendNameP <* A.space <*> msgTextP,
      "@#" *> (SendMemberContactMessage <$> displayNameP <* A.space <* char_ '@' <*> displayNameP <* A.space <*> msgTextP),
      "/accept_member_contact @" *> (AcceptMemberContact <$> displayNameP),
      "/live " *> (SendLiveMessage <$> chatNameP <*> (A.space *> msgTextP <|> pure "")),
      (">@" <|> "> @") *> sendMsgQuote (AMsgDirection SMDRcv),
      (">>@" <|> ">> @") *> sendMsgQuote (AMsgDirection SMDSnd),
      ("\\ " <|> "\\") *> (DeleteMessage <$> chatNameP <* A.space <*> textP),
      ("\\\\ #" <|> "\\\\#") *> (DeleteMemberMessage <$> displayNameP <* A.space <* char_ '@' <*> displayNameP <* A.space <*> textP),
      ("! " <|> "!") *> (EditMessage <$> chatNameP <* A.space <*> (quotedMsg <|> pure "") <*> msgTextP),
      ReactToMessage <$> (("+" $> True) <|> ("-" $> False)) <*> reactionP <* A.space <*> chatNameP' <* A.space <*> textP,
      "/feed " *> (SendMessageBroadcast . MCText <$> msgTextP),
      ("/chats" <|> "/cs") *> (LastChats <$> (" all" $> Nothing <|> Just <$> (A.space *> A.decimal <|> pure 20))),
      ("/tail" <|> "/t") *> (LastMessages <$> optional (A.space *> chatNameP) <*> msgCountP <*> pure Nothing),
      ("/search" <|> "/?") *> (LastMessages <$> optional (A.space *> chatNameP) <*> msgCountP <*> (Just <$> (A.space *> textP))),
      "/last_item_id" *> (LastChatItemId <$> optional (A.space *> chatNameP) <*> (A.space *> A.decimal <|> pure 0)),
      "/show" *> (ShowLiveItems <$> (A.space *> onOffP <|> pure True)),
      "/show " *> (ShowChatItem . Just <$> A.decimal),
      "/item info " *> (ShowChatItemInfo <$> chatNameP <* A.space <*> msgTextP),
      ("/file " <|> "/f ") *> (SendFile <$> chatNameP' <* A.space <*> cryptoFileP),
      ("/image " <|> "/img ") *> (SendImage <$> chatNameP' <* A.space <*> cryptoFileP),
      ("/fforward " <|> "/ff ") *> (ForwardFile <$> chatNameP' <* A.space <*> A.decimal),
      ("/image_forward " <|> "/imgf ") *> (ForwardImage <$> chatNameP' <* A.space <*> A.decimal),
      ("/fdescription " <|> "/fd") *> (SendFileDescription <$> chatNameP' <* A.space <*> filePath),
      ("/freceive " <|> "/fr ") *> (ReceiveFile <$> A.decimal <*> (" approved_relays=" *> onOffP <|> pure False) <*> optional (" encrypt=" *> onOffP) <*> optional (" inline=" *> onOffP) <*> optional (A.space *> filePath)),
      "/_set_file_to_receive " *> (SetFileToReceive <$> A.decimal <*> (" approved_relays=" *> onOffP <|> pure False) <*> optional (" encrypt=" *> onOffP)),
      ("/fcancel " <|> "/fc ") *> (CancelFile <$> A.decimal),
      ("/fstatus " <|> "/fs ") *> (FileStatus <$> A.decimal),
      "/_connect contact " *> (APIConnectContactViaAddress <$> A.decimal <*> incognitoOnOffP <* A.space <*> A.decimal),
      "/simplex" *> (ConnectSimplex <$> incognitoP),
      "/_address " *> (APICreateMyAddress <$> A.decimal <*> optional (A.space *> strP) <*> optional (" pq_ratchet=" *> onOffP)),
      ("/address" <|> "/ad") *> (CreateMyAddress <$> optional (" pq_ratchet=" *> onOffP)),
      "/_delete_address " *> (APIDeleteMyAddress <$> A.decimal),
      ("/delete_address" <|> "/da") $> DeleteMyAddress,
      "/_show_address " *> (APIShowMyAddress <$> A.decimal),
      ("/show_address" <|> "/sa") $> ShowMyAddress,
      "/_short_link_address " *> (APIAddMyAddressShortLink <$> A.decimal <*> optional (" pq_ratchet=" *> onOffP)),
      "/_rotate_address_keys " *> (APIRotateAddressRatchetKeys <$> A.decimal),
      "/_profile_address " *> (APISetProfileAddress <$> A.decimal <* A.space <*> onOffP),
      ("/profile_address " <|> "/pa ") *> (SetProfileAddress <$> onOffP),
      "/_address_settings " *> (APISetAddressSettings <$> A.decimal <*> optional (" pq_ratchet=" *> onOffP) <* A.space <*> jsonP),
      "/auto_accept" *> (uncurry . SetAddressSettings <$> optional (" pq_ratchet=" *> onOffP) <* A.space <*> autoAcceptP),
      ("/accept" <|> "/ac") *> (AcceptContact <$> incognitoP <* A.space <* char_ '@' <*> displayNameP),
      ("/reject " <|> "/rc ") *> char_ '@' *> (RejectContact <$> displayNameP <*> (" notify" $> True <|> pure False)),
      ("/markdown" <|> "/m") $> ChatHelp HSMarkdown,
      ("/welcome" <|> "/w") $> Welcome,
      "/set profile image file " *> (UpdateProfileImageFromFile <$> filePath),
      "/set profile image " *> (UpdateProfileImage . Just . ImageData <$> imageP),
      "/delete profile image" $> UpdateProfileImage Nothing,
      "/show profile image" $> ShowProfileImage,
      ("/profile " <|> "/p ") *> (uncurry UpdateProfile <$> profileNameDescr),
      ("/profile" <|> "/p") $> ShowProfile,
      "/badge add " *> (AddBadge <$> jsonP),
      "/set bot commands " *> (SetBotCommands <$> botCommandsP),
      "/delete bot commands" $> SetBotCommands [],
      "/set voice #" *> (SetGroupFeatureRole (AGFR SGFVoice) <$> displayNameP <*> _strP <*> optional memberRole),
      "/set voice @" *> (SetContactFeature (ACF SCFVoice) <$> displayNameP <*> optional (A.space *> strP)),
      "/set voice " *> (SetUserFeature (ACF SCFVoice) <$> strP),
      "/set files #" *> (SetGroupFeatureRole (AGFR SGFFiles) <$> displayNameP <*> _strP <*> optional memberRole),
      "/set files @" *> (SetContactFeature (ACF SCFFiles) <$> displayNameP <*> optional (A.space *> strP)),
      "/set files " *> (SetUserFeature (ACF SCFFiles) <$> strP),
      "/set history #" *> (SetGroupFeature (AGFNR SGFHistory) <$> displayNameP <*> (A.space *> strP)),
      "/set reactions #" *> (SetGroupFeature (AGFNR SGFReactions) <$> displayNameP <*> (A.space *> strP)),
      "/set calls @" *> (SetContactFeature (ACF SCFCalls) <$> displayNameP <*> optional (A.space *> strP)),
      "/set calls " *> (SetUserFeature (ACF SCFCalls) <$> strP),
      "/set delete #" *> (SetGroupFeatureRole (AGFR SGFFullDelete) <$> displayNameP <*> _strP <*> optional memberRole),
      "/set delete @" *> (SetContactFeature (ACF SCFFullDelete) <$> displayNameP <*> optional (A.space *> strP)),
      "/set delete " *> (SetUserFeature (ACF SCFFullDelete) <$> strP),
      "/set direct #" *> (SetGroupFeatureRole (AGFR SGFDirectMessages) <$> displayNameP <*> _strP <*> optional memberRole),
      "/set disappear #" *> (SetGroupTimedMessages <$> displayNameP <*> (A.space *> timedTTLOnOffP)),
      "/set disappear @" *> (SetContactTimedMessages <$> displayNameP <*> optional (A.space *> timedMessagesEnabledP)),
      "/set disappear " *> (SetUserTimedMessages <$> (("yes" $> True) <|> ("no" $> False))),
      "/set reports #" *> (SetGroupFeature (AGFNR SGFReports) <$> displayNameP <*> _strP),
      "/set signatures #" *> (SetGroupFeature (AGFNR SGFSignMessages) <$> displayNameP <*> _strP),
      "/set support #" *> (SetGroupFeature (AGFNR SGFSupport) <$> displayNameP <*> (A.space *> strP)),
      "/set links #" *> (SetGroupFeatureRole (AGFR SGFSimplexLinks) <$> displayNameP <*> _strP <*> optional memberRole),
      "/set admission review #" *> (SetGroupMemberAdmissionReview <$> displayNameP <*> (A.space *> memberCriteriaP)),
      "/set layout #" *> (SetGroupChatLayout <$> displayNameP <* A.space <*> chatLayoutP_),
      ("/incognito" <* optional (A.space *> onOffP)) $> ChatHelp HSIncognito,
      "/set device name " *> (SetLocalDeviceName <$> textP),
      "/list remote hosts" $> ListRemoteHosts,
      "/switch remote host " *> (SwitchRemoteHost <$> ("local" $> Nothing <|> (Just <$> A.decimal))),
      "/start remote host " *> (StartRemoteHost <$> ("new" $> Nothing <|> (Just <$> ((,) <$> A.decimal <*> (" multicast=" *> onOffP <|> pure False)))) <*> optional (A.space *> rcCtrlAddressP) <*> optional (" port=" *> A.decimal)),
      "/stop remote host " *> (StopRemoteHost <$> ("new" $> RHNew <|> RHId <$> A.decimal)),
      "/delete remote host " *> (DeleteRemoteHost <$> A.decimal),
      "/store remote file " *> (StoreRemoteFile <$> A.decimal <*> optional (" encrypt=" *> onOffP) <* A.space <*> filePath),
      "/get remote file " *> (GetRemoteFile <$> A.decimal <* A.space <*> jsonP),
      ("/connect remote ctrl " <|> "/crc ") *> (ConnectRemoteCtrl <$> strP),
      "/find remote ctrl" $> FindKnownRemoteCtrl,
      "/confirm remote ctrl " *> (ConfirmRemoteCtrl <$> A.decimal),
      "/verify remote ctrl " *> (VerifyRemoteCtrlSession <$> textP),
      "/list remote ctrls" $> ListRemoteCtrls,
      "/stop remote ctrl" $> StopRemoteCtrl,
      "/delete remote ctrl " *> (DeleteRemoteCtrl <$> A.decimal),
      "/_upload " *> (APIUploadStandaloneFile <$> A.decimal <* A.space <*> cryptoFileP),
      "/_download info " *> (APIStandaloneFileInfo <$> strP),
      "/_download " *> (APIDownloadStandaloneFile <$> A.decimal <* A.space <*> strP_ <*> cryptoFileP),
      ("/quit" <|> "/q" <|> "/exit") $> QuitChat,
      ("/version" <|> "/v") $> ShowVersion,
      "/debug locks" $> DebugLocks,
      "/debug event " *> (DebugEvent <$> jsonP),
      "/get subs total " *> (GetAgentSubsTotal <$> A.decimal),
      "/get servers summary " *> (GetAgentServersSummary <$> A.decimal),
      "/reset servers stats" $> ResetAgentServersStats,
      "/get subs" $> GetAgentSubs,
      "/get subs details" $> GetAgentSubsDetails,
      "/get workers" $> GetAgentWorkers,
      "/get workers details" $> GetAgentWorkersDetails,
      "/get queues" $> GetAgentQueuesInfo,
      "//" *> (CustomChatCommand <$> A.takeByteString)
    ]
  where
    choice = A.choice . map (\p -> p <* A.takeWhile (== ' ') <* A.endOfInput)
    connLinkP = do
      (ACR m cReq) <- strP
      sLink_ <- optional (A.space *> strP)
      pure $ ACCL m (CCLink cReq sLink_)
    connLinkP' = do
      cReq <- strP
      sLink_ <- optional (A.space *> strP)
      pure $ CCLink cReq sLink_
    connLinkP_ =
      ((Just <$> connLinkP) <|> A.takeTill (== ' ') $> Nothing)
    incognitoP = (A.space *> ("incognito" <|> "i")) $> True <|> pure False
    incognitoOnOffP = (A.space *> "incognito=" *> onOffP) <|> pure False
    ownerContactP = "contact=" *> (GroupOwnerContact <$> A.decimal <* " owner=" <*> strP)
    imagePrefix = (<>) <$> "data:" <*> ("image/png;base64," <|> "image/jpg;base64,")
    imageP = safeDecodeUtf8 <$> ((<>) <$> imagePrefix <*> (B64.encode <$> base64P))
    chatTypeP = A.char '@' $> CTDirect <|> A.char '#' $> CTGroup <|> A.char '*' $> CTLocal <|> A.char ':' $> CTContactConnection
    chatPaginationP =
      (CPLast <$ "count=" <*> A.decimal)
        <|> (CPAfter <$ "after=" <*> A.decimal <* A.space <* "count=" <*> A.decimal)
        <|> (CPBefore <$ "before=" <*> A.decimal <* A.space <* "count=" <*> A.decimal)
        <|> (CPAround <$ "around=" <*> A.decimal <* A.space <* "count=" <*> A.decimal)
        <|> (CPInitial <$ "initial=" <*> A.decimal)
    paginationByTimeP =
      (PTLast <$ "count=" <*> A.decimal)
        <|> (PTAfter <$ "after=" <*> strP <* A.space <* "count=" <*> A.decimal)
        <|> (PTBefore <$ "before=" <*> strP <* A.space <* "count=" <*> A.decimal)
    mcTextP = MCText . safeDecodeUtf8 <$> A.takeByteString
    msgContentP = "text " *> mcTextP <|> "json " *> jsonP
    chatDeleteMode =
      A.choice
        [ " full" *> (CDMFull <$> notifyP),
          " entity" *> (CDMEntity <$> notifyP),
          " messages" $> CDMMessages,
          " archive" $> CDMArchive,
          CDMFull <$> notifyP -- backwards compatible
        ]
      where
        notifyP = " notify=" *> onOffP <|> pure True
    sendMsgQuote msgDir = SendMessageQuote <$> displayNameP <* A.space <*> pure msgDir <*> quotedMsg <*> msgTextP
    quotedMsg = safeDecodeUtf8 <$> (A.char '(' *> A.takeTill (== ')') <* A.char ')') <* optional A.space
    reactionP = MREmoji <$> (mrEmojiChar <$?> (toEmoji <$> A.anyChar))
    toEmoji = \case
      '1' -> '👍'
      '+' -> '👍'
      '-' -> '👎'
      ')' -> '😀'
      ',' -> '😢'
      '*' -> head "❤️"
      '^' -> '🚀'
      c -> c
    composedMessagesTextP = do
      text <- mcTextP
      pure [composedMessage Nothing text]
    updatedMessagesTextP = (`UpdatedMessage` []) <$> mcTextP
    liveMessageP = " live=" *> onOffP <|> pure False
    signMessagesP = " sign=" *> onOffP <|> pure False
    sendMessageTTLP = " ttl=" *> ((Just <$> A.decimal) <|> ("default" $> Nothing)) <|> pure Nothing
    receiptSettings = do
      enable <- onOffP
      clearOverrides <- (" clear_overrides=" *> onOffP) <|> pure False
      pure UserMsgReceiptSettings {enable, clearOverrides}
    onOffP = ("on" $> True) <|> ("off" $> False)
    publicGroupAccessP = do
      groupWebPage <- optional (" web=" *> (safeDecodeUtf8 <$> A.takeTill A.isSpace))
      groupDomain <- optional (" domain=" *> strP)
      domainWebPage <- (" domain_page=" *> onOffP) <|> pure False
      allowEmbedding <- (" embed=" *> onOffP) <|> pure False
      pure PublicGroupAccess {groupWebPage, groupDomainClaim = mkDomainClaim <$> groupDomain, domainWebPage, allowEmbedding}
    profileNameDescr = (,) <$> displayNameP <*> shortDescrP
    -- 'Help with bot':'link <ID>','Menu of commands':[...]
    botCommandsP :: Parser [ChatBotCommand]
    botCommandsP = commandP `A.sepBy'` A.char ','
      where
        commandP = do
          label <- safeDecodeUtf8 <$> ((quoted <|> A.takeTill (== ':')) <* A.char ':')
          when (T.null label) $ fail "empty command label"
          A.peekChar' >>= \case
            '{' -> A.char '{' *> (CBCMenu label <$> botCommandsP) <* A.char '}'
            _ -> do
              cmd <- safeDecodeUtf8 <$> (optional (A.char '/') *> (quoted <|> A.takeTill (A.inClass ":,}")))
              (keyword, params) <- case T.words cmd of
                [] -> fail "empty command"
                k : ws -> pure (k, if null ws then Nothing else Just $ T.unwords ws)
              pure CBCCommand {label, keyword, params}
        quoted = A.char '\'' *> A.takeTill (== '\'') <* A.char '\''
    newUserP relay = do
      (cName, shortDescr) <- profileNameDescr
      service <- (" service=" *> onOffP) <|> pure False
      let profile = Just Profile {displayName = cName, fullName = "", shortDescr, description = Nothing, image = Nothing, contactLink = Nothing, peerType = Nothing, preferences = Nothing, badge = Nothing, contactDomain = Nothing}
      pure NewUser {profile, pastTimestamp = False, userChatRelay = BoolDef relay, clientService = BoolDef service}
    newBotUserP = do
      files_ <- optional $ "files=" *> onOffP <* A.space
      service <- ("service=" *> onOffP <* A.space) <|> pure False
      (cName, shortDescr) <- profileNameDescr
      let preferences = case files_ of
            Just True -> Nothing
            _ -> Just (emptyChatPrefs :: Preferences) {files = Just FilesPreference {allow = FANo}}
          profile = Just Profile {displayName = cName, fullName = "", shortDescr, description = Nothing, image = Nothing, contactLink = Nothing, peerType = Just CPTBot, preferences, badge = Nothing, contactDomain = Nothing}
      pure NewUser {profile, pastTimestamp = False, userChatRelay = BoolDef False, clientService = BoolDef service}
    jsonP :: J.FromJSON a => Parser a
    jsonP = J.eitherDecodeStrict' <$?> A.takeByteString
    groupProfile = do
      (gName, shortDescr) <- profileNameDescr
      let groupPreferences =
            Just
              (emptyGroupPrefs :: GroupPreferences)
                { directMessages = Just DirectMessagesGroupPreference {enable = FEOn, role = Nothing},
                  history = Just HistoryGroupPreference {enable = FEOn}
                }
      pure GroupProfile {displayName = gName, fullName = "", shortDescr, description = Nothing, image = Nothing, publicGroup = Nothing, groupPreferences, memberAdmission = Nothing, chatLayout = Nothing}
    channelProfile = do
      p@GroupProfile {groupPreferences = prefs_} <- groupProfile
      let prefs = (fromMaybe emptyGroupPrefs prefs_) {support  = Just SupportGroupPreference {enable = FEOff}} :: GroupPreferences
      pure p {groupPreferences = Just prefs}
    memberCriteriaP = ("all" $> Just MCAll) <|> ("off" $> Nothing)
    chatLayoutP = ("classic" $> CLClassic) <|> ("terminal" $> CLTerminal)
    chatLayoutP_ = ("default" $> Nothing) <|> (Just <$> chatLayoutP)
    shortDescrP = do
      descr <- A.takeWhile1 isSpace *> (T.dropWhileEnd isSpace <$> textP) <|> pure ""
      pure $ if T.null descr then Nothing else Just $ T.take 160 descr
    textP = safeDecodeUtf8 <$> A.takeByteString
    nameOpensP = "address" $> NOAddress <|> "nothing" $> NONothing <|> "channel=" *> (NOChannel <$> A.decimal)
    badgeAlertKindP = do
      t <- A.takeTill (== ' ')
      maybe (fail "bad badge alert kind") pure $ textDecode $ safeDecodeUtf8 t
    subscriptionStateP =
      A.takeTill (== ' ') >>= \case
        "renewing" -> pure SSRenewing
        "cancelled" -> pure SSCancelled
        "billingRetry" -> pure SSBillingRetry
        "ended" -> pure SSEnded
        _ -> fail "bad subscription state"
    pwdP = jsonP <|> (UserPwd . safeDecodeUtf8 <$> A.takeTill (== ' '))
    verifyCodeP = safeDecodeUtf8 <$> A.takeWhile (\c -> isDigit c || c == ' ')
    msgTextP = jsonP <|> textP
    stringP = T.unpack . safeDecodeUtf8 <$> A.takeByteString
    filePath = stringP
    cryptoFileP = do
      cfArgs <- optional $ CFArgs <$> (" key=" *> strP <* A.space) <*> (" nonce=" *> strP)
      path <- filePath
      pure $ CryptoFile path cfArgs
    connMsgsP = L.fromList <$> connMsgP `A.sepBy1'` A.char ','
    connMsgP = do
      AgentConnId msgConnId <- strP <* A.char ':'
      msgDbQueueId <- strP <* A.char ':'
      ts <- strP
      pure ConnMsgReq {msgConnId, msgDbQueueId, msgTs = Just ts}
    memberRole =
      A.choice
        [ " owner" $> GROwner,
          " admin" $> GRAdmin,
          " moderator" $> GRModerator,
          " member" $> GRMember,
          " observer" $> GRObserver
        ]
    chatNameP =
      chatTypeP >>= \case
        CTLocal -> pure $ ChatName CTLocal ""
        ct -> ChatName ct <$> displayNameP
    chatNameP' = ChatName <$> (chatTypeP <|> pure CTDirect) <*> displayNameP
    chatRefP = do
      chatTypeP >>= \case
        CTGroup -> ChatRef CTGroup <$> A.decimal <*> optional gcScopeP
        cType -> (\chatId -> ChatRef cType chatId Nothing) <$> A.decimal
    sendRefP =
      (A.char '@' $> SRDirect <*> A.decimal)
        <|> (A.char '#' $> SRGroup <*> A.decimal <*> optional gcScopeP <*> asGroupP)
    asGroupP = ("(as_group=" *> onOffP <* A.char ')') <|> pure False
    gcScopeP = "(_support" *> (GCSMemberSupport <$> optional (A.char ':' *> A.decimal)) <* A.char ')'
    sendNameP =
      (A.char '@' $> SNDirect <*> displayNameP)
        <|> (A.char '#' $> SNGroup <*> displayNameP <*> gScopeNameP)
        <|> ("/*" $> SNLocal)
    gScopeNameP =
      (supportPfx *> (Just . GSNMemberSupport <$> optional supportMember) <* A.char ')')
        -- this branch fails on "(support" followed by incorrect syntax,
        -- to avoid sending message to the whole group as `optional gScopeNameP` would do
        <|> (optional supportPfx >>= mapM (\_ -> fail "bad chat scope"))
      where
        supportPfx = A.takeWhile isSpace *> "(support"
        supportMember = safeDecodeUtf8 <$> (A.char ':' *> A.takeWhile isSpace *> (A.take . lengthTillLastParen =<< A.lookAhead displayNameP_))
        lengthTillLastParen s = case B.unsnoc s of
          Just (_, ')') -> B.length s - 1
          _ -> B.length s
    msgCountP = A.space *> A.decimal <|> pure 10
    ciTTLDecimal = ("default" $> Nothing) <|> (Just <$> A.decimal)
    ciTTL =
      ("day" $> 86400)
        <|> ("week" $> (7 * 86400))
        <|> ("month" $> (30 * 86400))
        <|> ("year" $> (365 * 86400))
        <|> ("none" $> 0)
    timedTTLP =
      ("30s" $> 30)
        <|> ("5min" $> 300)
        <|> ("1h" $> 3600)
        <|> ("8h" $> (8 * 3600))
        <|> ("day" $> 86400)
        <|> ("week" $> (7 * 86400))
        <|> ("month" $> (30 * 86400))
        <|> A.decimal
    timedTTLOnOffP =
      optional ("on" *> A.space) *> (Just <$> timedTTLP)
        <|> ("off" $> Nothing)
    timedMessagesEnabledP =
      optional ("yes" *> A.space) *> (TMEEnableSetTTL <$> timedTTLP)
        <|> ("yes" $> TMEEnableKeepTTL)
        <|> ("no" $> TMEDisableKeepTTL)
    chatRelaysP = chatRelayP `A.sepBy1` A.char ' '
    chatRelayP = do
      name <- "name=" *> text1P
      address <- _strP
      pure CLINewRelay {name, address}
    operatorRolesP = do
      operatorId' <- A.decimal
      enabled' <- A.char ':' *> onOffP
      smpRoles' <- (":smp=" *> srvRolesP) <|> pure allRoles
      xftpRoles' <- (":xftp=" *> srvRolesP) <|> pure allRoles
      pure ServerOperatorRoles {operatorId', enabled', smpRoles', xftpRoles'}
    srvRolesP = srvRoles <$?> A.takeTill (\c -> c == ':' || c == ',')
      where
        srvRoles = \case
          "off" -> Right $ ServerRoles False False False
          "proxy" -> Right ServerRoles {storage = False, proxy = True, names = False}
          "storage" -> Right ServerRoles {storage = True, proxy = False, names = False}
          "on" -> Right allRoles
          _ -> Left "bad ServerRoles"
    netCfgP = do
      socksProxy <- "socks=" *> ("off" $> Nothing <|> "on" $> Just defaultSocksProxyWithAuth <|> Just <$> strP)
      socksMode <- " socks-mode=" *> strP <|> pure SMAlways
      hostMode <- " host-mode=" *> (textToHostMode . safeDecodeUtf8 <$?> A.takeTill (== ' ')) <|> pure (defaultHostMode socksProxy)
      requiredHostMode <- (" required-host-mode" $> True) <|> pure False
      smpProxyMode_ <- optional $ " smp-proxy=" *> strP
      smpProxyFallback_ <- optional $ " smp-proxy-fallback=" *> strP
      smpWebPortServers <- (" smp-web-port-servers=" *> strP) <|> (" smp-web-port" $> SWPAll) <|> pure SWPPreset
      t_ <- optional $ " timeout=" *> A.decimal
      logTLSErrors <- " log=" *> onOffP <|> pure False
      let tcpTimeout_ = (1000000 *) <$> t_
      pure $ SimpleNetCfg {socksProxy, socksMode, hostMode, requiredHostMode, smpProxyMode_, smpProxyFallback_, smpWebPortServers, tcpTimeout_, logTLSErrors}
#if !defined(dbPostgres)
    dbKeyP = nonEmptyKey <$?> strP
    nonEmptyKey k@(DBEncryptionKey s) = if BA.null s then Left "empty key" else Right k
    dbEncryptionConfig currentKey newKey = DBEncryptionConfig {currentKey, newKey, keepKey = Just False}
#endif
    -- TODO [short links] parser for address settings
    autoAcceptP = ifM onOffP (businessAA <|> addressAA) (toSettings False Nothing <$> layoutP <*> pure Nothing)
      where
        addressAA = toSettings False <$> (Just . AutoAccept <$> (" incognito=" *> onOffP <|> pure False)) <*> layoutP <*> autoReply
        businessAA = " business" *> (toSettings True (Just $ AutoAccept False) <$> layoutP <*> autoReply)
        toSettings business autoAccept chatLayout_ autoReply_ = (AddressSettings business autoAccept Nothing autoReply_, chatLayout_)
        layoutP = optional (" layout=" *> chatLayoutP_)
        autoReply = optional (A.space *> msgContentP)
    rcCtrlAddressP = RCCtrlAddress <$> ("addr=" *> strP) <*> (" iface=" *> (quotedP <|> text1P))
    quotedP = safeDecodeUtf8 <$> (A.char '"' *> A.takeTill (== '"') <* A.char '"')
    text1P = safeDecodeUtf8 <$> A.takeTill (== ' ')
    char_ = optional . A.char

displayNameP :: Parser Text
displayNameP = safeDecodeUtf8 <$> displayNameP_
{-# INLINE displayNameP #-}

displayNameP_ :: Parser ByteString
displayNameP_ = quoted '\'' <|> takeNameTill (\c -> isSpace c || c == ',')
  where
    takeNameTill p =
      A.peekChar' >>= \c ->
        if refChar c then A.takeTill p else fail "invalid first character in display name"
    quoted c = A.char c *> takeNameTill (== c) <* A.char c
    refChar c = c > ' ' && c /= '#' && c /= '@' && c /= '\''

mkValidName :: String -> String
mkValidName = noLdnSuffix . dropWhileEnd isSpace . take 50 . reverse . fst3 . foldl' addChar ("", '\NUL', 0 :: Int)
  where
    noLdnSuffix s = case break (== '_') (reverse s) of
      (ds@(_ : _), '_' : rest@(_ : _)) | all isDigit ds -> reverse rest <> ('-' : reverse ds)
      _ -> s
    fst3 (x, _, _) = x
    addChar (r, prev, punct) c' = if validChar then (c : r, c, punct') else (r, prev, punct)
      where
        c = if isSpace c' then ' ' else c'
        cat = generalCategory c
        isPunct = case cat of
          ConnectorPunctuation -> True
          DashPunctuation -> True
          OtherPunctuation -> True
          _ -> False
        punct'
          | isPunct = punct + 1
          | c == ' ' = punct
          | otherwise = 0
        validChar
          | c `elem` prohibited = False
          | prev == '\NUL' = c > ' ' && validFirstNameChar
          | prev == ' ' = validFirstChar || (punct == 0 && isPunct)
          | punct > 0 = validFirstChar || c == ' '
          | otherwise = validFirstChar || c == ' ' || isMark c || isPunct
        validFirstNameChar = isLetter c || cat == DecimalNumber || cat == OtherSymbol
        validFirstChar = validFirstNameChar || cat == CurrencySymbol || cat == MathSymbol
        prohibited = ".,;/\\#@'\"`~" :: String
