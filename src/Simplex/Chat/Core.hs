{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -fno-warn-ambiguous-fields #-}

module Simplex.Chat.Core
  ( simplexChatCore,
    runSimplexChat,
    sendChatCmdStr,
    sendChatCmd,
    printResponseEvent,
    runRelayOperatorsGroupOption,
    relayChatHooks,
    runRelayOperatorsCommands,
  )
where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM (TMVar, TQueue, atomically, readTMVar, readTVarIO, tryPutTMVar, writeTQueue)
import Control.Exception (fromException, mask, onException, throwTo)
import Control.Logger.Simple
import Control.Monad
import Control.Monad.Except
import Control.Monad.Reader
import qualified Data.Attoparsec.ByteString.Char8 as A
import qualified Data.ByteString.Char8 as B
import Data.Char (isSpace)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock (getCurrentTime)
import Data.Time.LocalTime (getCurrentTimeZone)
import Data.Void (Void, absurd)
import Simplex.Chat
import Simplex.Chat.Bot.ManagedGroup (ManagedGroup (ManagedGroup), ManagedGroupConfig (ManagedGroupConfig), ManagedGroupEvent, ManagedGroupStore (ManagedGroupStore), createManagedGroup, managedGroupAcceptance, managedGroupEvent, runManagedGroup)
import Simplex.Chat.Controller
import Simplex.Chat.Library.Commands
import Simplex.Chat.Library.Internal (chatStoreCxt, getRelayOperatorsGroup, operatorsGroupCommands, operatorsGroupProfile, relayCommandLine, removeCommands, sendRelayNotice, shortenShortLink')
import Simplex.Chat.Messages (AChat (AChat), Chat (Chat), ChatInfo (GroupChat), ChatRef (ChatRef), ChatType (CTGroup), SChatType (SCTGroup))
import Simplex.Chat.Options (ChatOpts (..), CoreChatOpts (..), CreateBotOpts (..), RelayOperatorsGroupOption (..))
import Simplex.Chat.Protocol (ChatRelayNotice (CRNText), MsgContent (MCText), MsgPriority (MPNormal))
import Simplex.Chat.Remote.Types (RemoteHostId)
import Simplex.Chat.Store.Delivery (hasPendingRelayRemovedJob)
import Simplex.Chat.Store.Groups (getActiveRelayOperatorsGroup, getRelayGroupsByLink, getRelayOperatorsGroupId, setActiveRelayOperatorsGroup, setActiveRelayOwnerSet)
import Simplex.Chat.Store.Profiles
import Simplex.Chat.Store.Shared (StoreError (..))
import Simplex.Chat.Types
import Simplex.Chat.Types.Preferences (FeatureAllowed (..), FilesPreference (..), Preferences (..), emptyChatPrefs)
import Simplex.Chat.Types.Shared (GroupMemberRole (..), RelayStatus (..))
import Simplex.Chat.View (ChatResponseEvent, serializeChatError, serializeChatResponse, simplexChatContact)
import Simplex.Messaging.Agent.Protocol
import Simplex.Messaging.Agent.Store.Common (DBStore, withTransaction)
import Simplex.Messaging.Agent.Store.Shared (MigrationConfig (..), MigrationConfirmation (..))
import Simplex.Messaging.Encoding.String
import Simplex.Messaging.Util (catchAllErrors, ifM, safeDecodeUtf8)
import System.Exit (exitFailure)
import System.IO (hFlush, stdout)
import Text.Read (readMaybe)
import UnliftIO.Async
import UnliftIO.Exception (finally)

simplexChatCore :: ChatConfig -> ChatOpts -> (User -> ChatController -> IO ()) -> IO ()
simplexChatCore cfg@ChatConfig {confirmMigrations, testView, chatHooks} opts@ChatOpts {coreOptions = coreOptions@CoreChatOpts {dbOptions, logAgent, yesToUpMigrations, migrationBackupPath, maintenance}, createBot, userDisplayName, userImageFile} chat =
  case logAgent of
    Just level -> do
      setLogLevel level
      withGlobalLogging logCfg initRun
    _ -> initRun
  where
    initRun = createChatDatabase dbOptions migrationConfig >>= either exit run
    migrationConfig = MigrationConfig (if confirmMigrations == MCConsole && yesToUpMigrations then MCYesUp else confirmMigrations) migrationBackupPath
    exit e = do
      putStrLn $ "Error opening database: " <> show e
      exitFailure
    run db@ChatDatabase {chatStore} = do
      users <- withTransaction chatStore getUsers
      u_ <- selectActiveUser coreOptions chatStore users
      let backgroundMode = maintenance
      newChatController db u_ cfg opts backgroundMode >>= \case
        Left e -> do
          putStrLn $ "Error starting chat: " <> show e
          exitFailure
        Right cc -> do
          forM_ (preStartHook chatHooks) ($ cc)
          u <- case u_ of
            Nothing -> do
              noMaintenance
              img_ <- mapM loadImageFile userImageFile
              createActiveUser cc coreOptions createBot userDisplayName img_
            Just u@User {profile = LocalProfile {displayName}} -> do
              forM_ userDisplayName $ \name ->
                when (displayName /= name) $ do
                  putStrLn $ "Active user display name " <> show displayName <> " does not match --user-display-name " <> show name
                  exitFailure
              -- --user-image-file only applies when the profile is created; ignore it for an existing user
              forM_ userImageFile $ \_ ->
                putStrLn "Note: --user-image-file is ignored for an existing user (it only sets the image on profile creation); use \"/set profile image file <path>\" to change it"
              pure u
          unless testView $ putStrLn $ "Current user: " <> userStr u
          runSimplexChat cfg opts u cc chat
    noMaintenance = when maintenance $ do
      putStrLn "exiting: no active user in maintenance mode"
      exitFailure

runSimplexChat :: ChatConfig -> ChatOpts -> User -> ChatController -> (User -> ChatController -> IO ()) -> IO ()
runSimplexChat ChatConfig {testView} ChatOpts {coreOptions = CoreChatOpts {chatRelay, ownServerDomains, chatRelayServer, relayOperatorsGroup, headless, maintenance}} u cc@ChatController {config = ChatConfig {chatHooks}} chat
  | maintenance = wait =<< async (chat u cc)
  | otherwise = do
      a1 <- runReaderT (startChatController True True False) cc `onException` stopChatController cc
      flip finally (stopUnlessCancelled a1) $ do
        when (chatRelay && not testView) $ do
          when (null ownServerDomains) $ putStrLn "Warning: --own-server-domains option is not set, so the relay will keep serving channels with deleted or blocked links"
          askCreateRelayAddress cc u chatRelayServer headless
        forM_ relayOperatorsGroup $ runRelayOperatorsGroupOption cc u
        forM_ (postStartHook chatHooks) ($ cc)
        -- throwTo waits while the callback is masked, so an outside interrupt cancels it from a forked thread.
        -- A /_stop sent from the callback ends a1 first, which leaves the callback running.
        mask $ \restore -> do
          a2 <- asyncWithUnmask $ \unmask -> unmask (chat u cc)
          let cancelCallback = poll a1 >>= \r -> when (isNothing r) $ void $ forkIO $ throwTo (asyncThreadId a2) AsyncCancelled
          restore (waitEither_ a1 a2) `onException` cancelCallback
  where
    stopUnlessCancelled a1 =
      poll a1 >>= \case
        Just (Left e) | fromException e == Just AsyncCancelled -> pure ()
        _ -> stopChatController cc

sendChatCmdStr :: ChatController -> String -> IO (Either ChatError ChatResponse)
sendChatCmdStr cc s = runReaderT (execChatCommand CSLocal (encodeUtf8 $ T.pack s) 0) cc

sendChatCmd :: ChatController -> ChatCommand -> IO (Either ChatError ChatResponse)
sendChatCmd cc cmd = runReaderT (execChatCommand' cmd 0) cc

selectActiveUser :: CoreChatOpts -> DBStore -> [User] -> IO (Maybe User)
selectActiveUser CoreChatOpts {chatRelay} st users
  | chatRelay =
      case find (\User {userChatRelay} -> isTrue userChatRelay) users of
        Just u
          | activeUser u -> pure $ Just u
          | otherwise -> Just <$> withTransaction st (`setActiveUser` u)
        Nothing -> pure Nothing
  | otherwise =
      case find activeUser users of
        Just u -> pure $ Just u
        Nothing -> selectUser
  where
    selectUser :: IO (Maybe User)
    selectUser = case users of
      [] -> pure Nothing
      [user] -> Just <$> withTransaction st (`setActiveUser` user)
      _users -> do
        putStrLn "Select user profile:"
        forM_ (zip [1 :: Int ..] users) $ \(n, user) -> putStrLn $ show n <> ": " <> userStr user
        loop
        where
          loop = do
            nStr <- withPrompt ("user number (1 .. " <> show (length users) <> "): ") getLine
            case readMaybe nStr :: Maybe Int of
              Nothing -> putStrLn "not a number" >> loop
              Just n
                | n <= 0 || n > length users -> putStrLn "invalid user number" >> loop
                | otherwise ->
                    let user = users !! (n - 1)
                     in Just <$> withTransaction st (`setActiveUser` user)

createActiveUser :: ChatController -> CoreChatOpts -> Maybe CreateBotOpts -> Maybe Text -> Maybe ImageData -> IO User
createActiveUser cc CoreChatOpts {chatRelay, headless} createBot_ userDisplayName_ img_ = case createBot_ of
  Just CreateBotOpts {botDisplayName, allowFiles, clientService} -> do
    let preferences = if allowFiles then Nothing else Just emptyChatPrefs {files = Just FilesPreference {allow = FANo}}
    createUser exitFailure clientService $ (mkProfile botDisplayName) {peerType = Just CPTBot, preferences}
  Nothing -> case userDisplayName_ of
    Just displayName -> createUser exitFailure False $ (mkProfile displayName :: Profile) {image = img_}
    Nothing
      | headless -> putStrLn "No user profile found and no --user-display-name provided (required with --headless)" >> exitFailure
      | otherwise -> putStrLn prompt >> loop
      where
        prompt
          | chatRelay =
              "No chat relay user profile found, it will be created now.\n\
              \Please choose chat relay display name."
          | otherwise =
              "No user profiles found, it will be created now.\n\
              \Please choose your display name.\n\
              \It will be sent to your contacts when you connect.\n\
              \It is only stored on your device and you can change it later."
  where
    loop = do
      displayName <- T.pack <$> withPrompt "display name: " getLine
      createUser loop False $ mkProfile displayName
    mkProfile displayName = Profile {displayName, fullName = "", shortDescr = Nothing, description = Nothing, image = Nothing, contactLink = Nothing, peerType = Nothing, preferences = Nothing, badge = Nothing, contactDomain = Nothing}
    createUser onError clientService p =
      execChatCommand' (CreateActiveUser NewUser {profile = Just p, pastTimestamp = False, userChatRelay = BoolDef chatRelay, clientService = BoolDef clientService}) 0 `runReaderT` cc >>= \case
        Right (CRActiveUser user) -> pure user
        r -> printResponseEvent (Nothing, Nothing) (config cc) r >> onError

askCreateRelayAddress :: ChatController -> User -> Maybe SMPServerWithAuth -> Bool -> IO ()
askCreateRelayAddress cc@ChatController {chatStore} user@User {userId} server_ headless =
  withTransaction chatStore (\db -> runExceptT $ getUserAddress db user) >>= \case
    Right _ -> pure ()
    Left SEUserContactLinkNotFound -> promptCreate
    Left e -> printChatError (config cc) $ ChatErrorStore e
  where
    promptCreate :: IO ()
    promptCreate = do
      ok <- if headless then pure True else onOffPrompt "Create relay address" True
      when ok $
        execChatCommand' (APICreateMyAddress userId server_ Nothing) 0 `runReaderT` cc >>= \case
          Right (CRUserContactLinkCreated _ address) -> do
            putStrLn "Chat relay address is created:"
            putStrLn $ addressStr address
          r -> printResponseEvent (Nothing, Nothing) (config cc) r

addressStr :: CreatedLinkContact -> String
addressStr (CCLink cReq shortLink) = B.unpack $ maybe cReqStr strEncode shortLink
  where
    cReqStr = strEncode $ simplexChatContact cReq

runRelayOperatorsGroupOption :: ChatController -> User -> RelayOperatorsGroupOption -> IO ()
runRelayOperatorsGroupOption cc@ChatController {chatStore, config = cfg@ChatConfig {testView}} user@User {userId} = \case
  ROGCreate -> unlessHasGroup $
    createManagedGroup cc relayOperatorsGroupStore user operatorsGroupProfile >>= \case
      Right (_, l) -> out $ "Operators' group link, for the first owner: " <> addressStr l
      Left e -> out $ T.unpack e
  ROGJoin sLnk -> unlessHasGroup $
    sendChatCmd cc (APIConnectPlan userId (Just $ ACTarget SCMContact $ CTShortContact $ CTLink sLnk) PRMUnknown Nothing) >>= \case
      Right CRConnectionPlan {connLink = ACCL SCMContact ccLink, connectionPlan = CPGroupLink (GLPOk (Just GroupShortLinkInfo {direct = True}) (Just gld) _) _} ->
        sendChatCmd cc (APIPrepareGroup userId ccLink True Nothing gld) >>= \case
          Right (CRNewPreparedChat _ (AChat SCTGroup (Chat (GroupChat GroupInfo {groupId} _) _ _))) -> do
            withTransaction chatStore $ \db -> setActiveRelayOperatorsGroup db groupId True
            sendChatCmd cc (APIConnectPreparedGroup groupId False Nothing Nothing) >>= \case
              Right CRStartedConnectionToGroup {} -> out "Joining the operators' group"
              r -> do
                void $ sendChatCmd cc $ APIDeleteChat (ChatRef CTGroup groupId Nothing) (CDMFull True) Nothing
                printResponse r
          r -> printResponse r
      r@(Right CRConnectionPlan {connectionPlan = CPGroupLink (GLPOk (Just GroupShortLinkInfo {direct = False}) _ _) _}) ->
        printResponse r >> out "not a group link: the operators' group needs a group link"
      r -> printResponse r
  ROGDelete ->
    withTransaction chatStore (`getRelayOperatorsGroupId` user) >>= \case
      Nothing -> out "the relay has no operators' group"
      Just groupId ->
        sendChatCmd cc (APIGroupInfo groupId) >>= \case
          Right CRGroupInfo {groupInfo = GroupInfo {membership}}
            | memberCurrent membership ->
                sendChatCmd cc (APILeaveGroup groupId) >>= \case
                  Right CRLeftMemberUser {} -> deleteGroup groupId
                  r -> printResponse r
            | otherwise -> deleteGroup groupId
          r -> printResponse r
  where
    unlessHasGroup a =
      runReaderT (runExceptT $ getRelayOperatorsGroup user) cc >>= \case
        Right Nothing -> a
        Right (Just _) -> out "the relay has an operators' group"
        Left e -> unless testView $ printChatError cfg e
    deleteGroup groupId =
      sendChatCmd cc (APIDeleteChat (ChatRef CTGroup groupId Nothing) (CDMFull True) Nothing) >>= \case
        Right CRGroupDeletedUser {} -> out "Operators' group deleted"
        r -> printResponse r
    out = unless testView . putStrLn
    printResponse r = unless testView $ printResponseEvent (Nothing, Just user) cfg r

relayOperatorsGroupStore :: ManagedGroupStore
relayOperatorsGroupStore =
  ManagedGroupStore
    (fmap (fmap $ uncurry ManagedGroup) . getActiveRelayOperatorsGroup)
    (\db groupId _ -> setActiveRelayOperatorsGroup db groupId False)
    setActiveRelayOwnerSet

relayChatHooks :: TMVar ChatController -> TQueue (ManagedGroupEvent Void) -> ChatHooks -> ChatHooks
relayChatHooks ccVar q hooks@ChatHooks {postStartHook, eventHook} =
  hooks
    { postStartHook = Just $ \cc -> do
        void $ atomically $ tryPutTMVar ccVar cc
        forM_ postStartHook ($ cc),
      eventHook = Just $ \cc r -> do
        forM_ (either (const Nothing) managedGroupEvent r) $ atomically . writeTQueue q
        maybe (pure r) (\hook -> hook cc r) eventHook,
      acceptMember = Just $ managedGroupAcceptance ccVar relayOperatorsGroupStore
    }

runRelayOperatorsCommands :: TMVar ChatController -> TQueue (ManagedGroupEvent Void) -> IO ()
runRelayOperatorsCommands ccVar q = do
  cc <- atomically $ readTMVar ccVar
  runManagedGroup cc (ManagedGroupConfig relayOperatorsGroupStore operatorsGroupCommands (\_ -> pure ()) (onCommand cc) (const absurd) id) q
  where
    onCommand cc ogId role t =
      when (role >= GRAdmin) $
        forM_ (A.parseOnly (relayCommandP <* A.endOfInput) $ encodeUtf8 $ T.dropWhileEnd isSpace t) $ \cmd ->
          readTVarIO (currentUser cc) >>= mapM_ (\user -> void $ runReaderT (runExceptT $ runCommand ogId role user cmd `catchAllErrors` eToView) cc)
    runCommand ogId role user RelayCommand {action, groupLink} = do
      cxt <- chatStoreCxt
      ownerLink <- shortenShortLink' $ case groupLink of CSLContact _ ct srv k -> CSLContact SLSServer ct srv k
      targets <- filter fits <$> withStore (\db -> getRelayGroupsByLink db cxt user groupLink ownerLink)
      unless (null targets) $
        if action == RCADelete && role /= GROwner
          then reply "Only owners of the operators' group can delete a channel."
          else forM_ targets $ runAction >=> reply
      where
        fits (GIK g@GroupInfo {membership, relayOwnStatus} _) = case action of
          RCALeave -> memberCurrent membership || relayOwnStatus == Just RSRejected
          RCAAllow -> relayOwnStatus == Just RSRejected
          RCADelete -> True
          _ -> relayServesGroup g
        runAction gik@(GIK g@GroupInfo {groupId, membership, groupProfile = GroupProfile {displayName}} _) =
          let done = pure $ relayCommandReply action groupLink displayName
           in case action of
                RCASuspend -> setRelayDeliverySuspended user gik True >> done
                RCAResume -> setRelayDeliverySuspended user gik False >> done
                RCANotice noticeText -> sendRelayNotice user gik Nothing (CRNText noticeText) >> done
                RCALeave -> when (memberCurrent membership) (chatCmd $ APILeaveGroup groupId) >> done
                RCAAllow -> chatCmd (APIAllowRelayGroup groupId) >> done
                RCADelete
                  | memberCurrent membership -> pure $ "Leave the channel first: " <> relayCommandLine "leave" (safeDecodeUtf8 $ strEncode groupLink)
                  | otherwise ->
                      ifM
                        (withStore' (`hasPendingRelayRemovedJob` g))
                        (pure $ removeCommands $ "Still leaving " <> displayName <> ", try again later.")
                        (chatCmd (APIDeleteChat (ChatRef CTGroup groupId Nothing) (CDMFull True) Nothing) >> done)
        reply text = chatCmd $ APISendMessages (SRGroup ogId Nothing False) False Nothing False (ComposedMessage Nothing Nothing (MCText text) M.empty MPNormal :| [])
        chatCmd :: ChatCommand -> CM ()
        chatCmd cmd = lift (execChatCommand' cmd 0) >>= either throwError (\_ -> pure ())

printResponseEvent :: ChatResponseEvent r => (Maybe RemoteHostId, Maybe User) -> ChatConfig -> Either ChatError r -> IO ()
printResponseEvent hu cfg = \case
  Right r -> do
    ts <- getCurrentTime
    tz <- getCurrentTimeZone
    putStrLn $ serializeChatResponse hu cfg ts tz (fst hu) r
  Left e -> printChatError cfg e

printChatError :: ChatConfig -> ChatError -> IO ()
printChatError cfg e = putStrLn $ serializeChatError True cfg e

withPrompt :: String -> IO a -> IO a
withPrompt s a = putStr s >> hFlush stdout >> a

onOffPrompt :: String -> Bool -> IO Bool
onOffPrompt prompt def =
  withPrompt (prompt <> if def then " (Yn): " else " (yN): ") $
    getLine >>= \case
      "" -> pure def
      "y" -> pure True
      "Y" -> pure True
      "n" -> pure False
      "N" -> pure False
      _ -> putStrLn "Invalid input, please enter 'y' or 'n'" >> onOffPrompt prompt def

loadImageFile :: FilePath -> IO ImageData
loadImageFile path = loadImageData path >>= either (\e -> putStrLn ("--user-image-file: " <> e) >> exitFailure) pure

userStr :: User -> String
userStr User {localDisplayName, profile = LocalProfile {fullName}} =
  T.unpack $ localDisplayName <> if T.null fullName || localDisplayName == fullName then "" else " (" <> fullName <> ")"
