{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -fno-warn-ambiguous-fields #-}

module StoreService.Group
  ( ensureManagedGroup,
    joinerAcceptance,
    runGroupLane,
    runCmd,
    NamesOn,
    inertGroupConfig,
    GroupEvent (..),
    GroupAction (..),
    groupEvent,
    reportToGroup,
    hasTracker,
    refreshTracker,
    coalesceTrackerRefreshes,
    TrackerAction (..),
    trackerDecision,
    codeInTracker,
    fmtTime,
    noOwnerHint,
    orphanHint,
  )
where

import StoreService.Codes (issueFailedText, issueOneCode, revokeBadgeCode, singleUse)
import StoreService.Config (GroupConfig (..))
import StoreService.Group.Command (CmdAction (..), GroupCmd (..), MoneyCmd, NameListCmd, SaleCmd, groupCmdAction, groupCommands)
import StoreService.Names.Codes (issueNameCode, revokeNameCode)
import StoreService.Names.Store (CmdSource (..), groupNameCodesIssuedSince)
import StoreService.Names.Turns (Turns)
import StoreService.Store (CodeTracker (..), ManagedGroup (..), RevokeResult (..), clearCodeGroupItems, getCodeTracker, getEditableTrackers, getManagedGroup, insertManagedGroup, markOwnerBootstrapped, setCodeGroupItem)
import StoreService.Store.Invoices (truncateToSecond)
import Control.Concurrent.STM (TMVar, TQueue, atomically, flushTQueue, readTMVar, readTQueue, readTVarIO, writeTQueue)
import Control.Logger.Simple (logError, logNote, logWarn)
import Control.Monad (forM_, forever, mfilter, replicateM, unless, void)
import Control.Monad.Except (runExceptT)
import Data.Bifunctor (bimap)
import Data.Either (partitionEithers)
import Data.Functor (($>), (<&>))
import Data.Int (Int64)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime, nominalDay)
import Data.Time.Format (defaultTimeLocale, formatTime)
import GHC.Stack (HasCallStack, withFrozenCallStack)
import Simplex.Chat.Badges.Code (BadgeCode, formatBadgeCode, formatNameCode, parseBadgeCode)
import Simplex.Chat.Badges.Types (BadgeCodePaymentStatus (..))
import Simplex.Chat.Bot.Store (withDB')
import Simplex.Chat.Controller
import Simplex.Chat.Core (sendChatCmd)
import Simplex.Chat.Markdown (viewName)
import Simplex.Chat.Messages
import Simplex.Chat.Messages.CIContent (CIContent (..), ciContentToText)
import Simplex.Chat.Protocol (MsgContent (..), MsgPriority (..))
import Simplex.Chat.Store.Messages (getGroupChatItem)
import Simplex.Chat.Store.Profiles (GroupLinkInfo (..))
import Simplex.Chat.Store.Shared (StoreError (..), getGroupInfo)
import Simplex.Chat.Types
import Simplex.Chat.Types.Preferences (GroupPreferences (..), emptyGroupPrefs)
import Simplex.Chat.Types.Shared (GroupAcceptance (..), GroupMemberRole (..))
import Simplex.Chat.View (simplexChatContact)
import Simplex.Messaging.Agent.Protocol (CreatedConnLink (..), UserId)
import Simplex.Messaging.Encoding.String (StrEncoding, buildBytes, strEncode)
import Simplex.Messaging.Util (catchOwn', safeDecodeUtf8, tshow, ($>>=))
import System.Exit (exitFailure)

buildGroupProfile :: GroupConfig -> GroupProfile
buildGroupProfile GroupConfig {gDisplayName, gDescription} =
  GroupProfile
    { displayName = gDisplayName,
      fullName = "",
      shortDescr = Nothing,
      description = gDescription,
      image = Nothing,
      publicGroup = Nothing,
      groupPreferences = Just (emptyGroupPrefs {commands = Just groupCommands} :: GroupPreferences),
      memberAdmission = Nothing,
      chatLayout = Nothing
    }

ensureManagedGroup :: ChatController -> GroupConfig -> IO (Maybe GroupId)
ensureManagedGroup cc gc =
  withDB' "getManagedGroup" cc getManagedGroup >>= \case
    -- A read error must not fall through to create, which would orphan a second group.
    -- The service stops instead, so a restart retries rather than leaving the group unserved.
    Left _ -> logError "badge group lookup failed, stopping" >> exitFailure
    -- The join link is a bearer secret, so it is never logged.
    Right (Just ManagedGroup {mgGroupId, mgOwnerBootstrapped}) ->
      sendChatCmd cc (APIGroupInfo mgGroupId) >>= \case
        Right CRGroupInfo {groupInfo = GroupInfo {membership, groupProfile = p}}
          | memberCurrent membership -> do
              forM_ (inertGroupConfig gc p) logWarn
              syncServiceProfile cc mgGroupId mgOwnerBootstrapped p
              logNote "badge group ready"
              pure (Just mgGroupId)
          | otherwise -> groupGone
        Left (ChatErrorStore SEGroupNotFound {}) -> groupGone
        r -> do
          logError ("badge group info failed: " <> tshow r)
          pure (Just mgGroupId)
    Right Nothing ->
      readTVarIO (currentUser cc) >>= \case
        Nothing -> logError "badge group not created: no current user" >> pure Nothing
        Just User {userId} -> createManagedGroup cc gc userId
  where
    groupGone = do
      logError "badge group was deleted or the service was removed from it; delete the sx_badge_service_group row and restart to create a new group"
      pure Nothing

createManagedGroup :: ChatController -> GroupConfig -> UserId -> IO (Maybe GroupId)
createManagedGroup cc gc userId =
  sendChatCmd cc (APINewGroup userId False (buildGroupProfile gc)) >>= \case
    Right CRGroupCreated {groupInfo = g@GroupInfo {groupId}} ->
      sendChatCmd cc (APICreateGroupLink groupId GRMember) >>= \case
        Right CRGroupLinkCreated {groupLink = GroupLink {connLinkContact}} -> do
          now <- truncateToSecond <$> getCurrentTime
          let linkText = groupLinkText connLinkContact
          withDB' "insertManagedGroup" cc (\db -> insertManagedGroup db groupId linkText now >> clearCodeGroupItems db) >>= \case
            Right () -> do
              logNote "badge group created; its join link is in group_link of sx_badge_service_group"
              pure (Just groupId)
            Left _ -> logError ("badge group " <> tshow groupId <> " not recorded - " <> orphanHint (groupName' g)) >> pure Nothing
        r -> logError ("badge group " <> tshow groupId <> " link failed: " <> tshow r <> " - " <> orphanHint (groupName' g)) >> pure Nothing
    r -> logError ("badge group creation failed: " <> tshow r) >> pure Nothing

-- The next start creates another group, so a partly created one is left for the operator to delete.
orphanHint :: GroupName -> Text
orphanHint gName = "delete this orphan group with /d #" <> viewName gName <> " in --run-cli mode"

-- An existing group gets the current commands, so an upgrade that changes them reaches its members.
syncServiceProfile :: ChatController -> GroupId -> Bool -> GroupProfile -> IO ()
syncServiceProfile cc groupId ownerSetUp groupProfile =
  unless (p' == groupProfile) $
    sendChatCmd cc (APIUpdateGroupProfile groupId p') >>= \case
      Right CRGroupUpdated {} -> logNote "badge group profile updated"
      r -> logError ("badge group profile update failed: " <> tshow r)
  where
    p' = serviceProfile ownerSetUp groupProfile

restoreServiceProfile :: ChatController -> GroupId -> IO ()
restoreServiceProfile cc groupId =
  withDB' "getManagedGroup" cc getManagedGroup >>= \case
    Right (Just ManagedGroup {mgOwnerBootstrapped}) ->
      sendChatCmd cc (APIGroupInfo groupId) >>= \case
        Right CRGroupInfo {groupInfo = GroupInfo {groupProfile}} -> syncServiceProfile cc groupId mgOwnerBootstrapped groupProfile
        r -> logError ("badge group info failed: " <> tshow r)
    _ -> pure ()

serviceProfile :: Bool -> GroupProfile -> GroupProfile
serviceProfile ownerSetUp p@GroupProfile {groupPreferences, memberAdmission} =
  p {groupPreferences = Just (prefs {commands = Just groupCommands} :: GroupPreferences), memberAdmission = admission}
  where
    prefs = fromMaybe emptyGroupPrefs groupPreferences
    admission
      | ownerSetUp = Just (fromMaybe emptyGroupMemberAdmission memberAdmission) {review = Just MCAll}
      | otherwise = memberAdmission

-- The first joiner is not held for review, as nobody could approve them before the group has an owner.
joinerAcceptance :: TMVar ChatController -> GroupInfo -> GroupLinkInfo -> Profile -> IO (Either GroupRejectionReason (GroupAcceptance, GroupMemberRole))
joinerAcceptance startedCC GroupInfo {groupId} GroupLinkInfo {memberRole} _ = do
  cc <- atomically $ readTMVar startedCC
  withDB' "getManagedGroup" cc getManagedGroup <&> \managed -> Right (acceptance managed, memberRole)
  where
    acceptance = \case
      Right (Just ManagedGroup {mgGroupId, mgOwnerBootstrapped}) | mgGroupId == groupId && mgOwnerBootstrapped -> GAPendingReview
      Right _ -> GAAccepted
      Left _ -> GAPendingReview

-- Config is applied only at creation, since a group rename is broadcast to every member.
inertGroupConfig :: GroupConfig -> GroupProfile -> Maybe Text
inertGroupConfig GroupConfig {gDisplayName, gDescription} GroupProfile {displayName, description}
  | null diverged = Nothing
  | otherwise = Just $ "badge group config is not applied to an existing group: " <> T.intercalate "; " diverged
  where
    diverged =
      [ field <> " \"" <> configured <> "\", group has \"" <> live <> "\""
        | (field, configured, live) <-
            [ ("display_name", gDisplayName, displayName),
              ("description", fromMaybe "" gDescription, fromMaybe "" description)
            ],
          configured /= live
      ]

groupLinkText :: CreatedLinkContact -> Text
groupLinkText (CCLink cReq sLnk_) = maybe (strEncodeTxt (simplexChatContact cReq)) strEncodeTxt sLnk_

strEncodeTxt :: StrEncoding a => a -> Text
strEncodeTxt = safeDecodeUtf8 . buildBytes . strEncode

data GroupEvent
  = GEInGroup GroupId GroupAction
  | GETracker Int64 BadgeCode
  | GEReport Text
  deriving (Eq, Show)

data GroupAction
  = GAJoined
  | GAProfileUpdated
  | GACommand GroupMemberRole Text
  deriving (Eq, Show)

-- Support-scope, moderated or blocked, and live items are ignored: the reply would go to the main group,
-- moderation or blocking without Full Delete keeps the content, and a live item holds only partial text.
groupEvent :: ChatEvent -> Maybe GroupEvent
groupEvent = \case
  CEvtJoinedGroupMember {groupInfo = GroupInfo {groupId}} -> Just $ GEInGroup groupId GAJoined
  CEvtGroupUpdated {toGroup = GroupInfo {groupId}} -> Just $ GEInGroup groupId GAProfileUpdated
  CEvtNewChatItems {chatItems = AChatItem _ _ (GroupChat GroupInfo {groupId} scope) ChatItem {chatDir = CIGroupRcv m, content = CIRcvMsgContent (MCText t), meta = CIMeta {itemDeleted, itemLive}} : _}
    | isNothing scope && isNothing itemDeleted && itemLive /= Just True -> Just $ GEInGroup groupId (GACommand (memberRole' m) t)
  _ -> Nothing

-- A refresh reads the code's count when it runs, so the last one queued shows every claim before it.
coalesceTrackerRefreshes :: [GroupEvent] -> [GroupEvent]
coalesceTrackerRefreshes = snd . foldr keepLast (S.empty, [])
  where
    keepLast ev (seen, kept) = case ev of
      GETracker badgeCodeId _
        | badgeCodeId `S.member` seen -> (seen, kept)
        | otherwise -> (S.insert badgeCodeId seen, ev : kept)
      _ -> (seen, ev : kept)

logUncaught :: HasCallStack => IO () -> IO ()
logUncaught a = a `catchOwn'` withFrozenCallStack (logError . tshow)

handleGroupEvent :: ChatController -> Turns -> Maybe Int -> (MoneyCmd -> IO (Either Text Text)) -> (NameListCmd -> IO (Either Text Text)) -> (SaleCmd -> IO (Either Text Text)) -> GroupId -> GroupEvent -> IO ()
handleGroupEvent cc turns nameCodesPerDay_ runMoney runNameList runSale groupId ev = logUncaught (handle ev)
  where
    handle = \case
      GEInGroup gid action
        | gid /= groupId -> pure ()
        | otherwise -> case action of
            GAJoined -> promoteOwner cc groupId
            GAProfileUpdated -> restoreServiceProfile cc groupId
            GACommand role t -> case groupCmdAction role t of
              RunCmd cmd -> runGroupCmd cc turns nameCodesPerDay_ runMoney runNameList runSale groupId cmd
              ReplyText txt -> void $ sendGroupText cc groupId "command reply" txt
              IgnoreMsg -> pure ()
      GETracker badgeCodeId code -> updateTracker cc groupId badgeCodeId code
      GEReport report -> void $ sendGroupText cc groupId "report" report

reportToGroup :: Maybe (TQueue GroupEvent) -> Text -> IO ()
reportToGroup q_ report = forM_ q_ $ \q -> atomically $ writeTQueue q $ GEReport report

promoteFirstOwner :: ChatController -> GroupInfo -> GroupMember -> IO ()
promoteFirstOwner cc g@GroupInfo {groupId, groupProfile} member =
  -- The flag is set before promoting, so a retry cannot promote a second owner.
  withDB' "markOwnerBootstrapped" cc (`markOwnerBootstrapped` groupId) >>= \case
    Right True -> do
      sendChatCmd cc (APIMembersRole groupId (groupMemberId' member :| []) GROwner) >>= \case
        -- The core returns no members when every store update failed.
        Right CRMembersRoleUser {members = _ : _} -> logNote $ "badge group owner promoted: member " <> tshow (groupMemberId' member)
        r -> logError $ "badge group owner promotion failed: " <> tshow r <> " - " <> noOwnerHint (groupName' g)
      syncServiceProfile cc groupId True groupProfile
    _ -> pure ()

-- Nothing is a group that is not served, so its events are drained.
runGroupLane :: ChatController -> Turns -> Maybe Int -> (MoneyCmd -> IO (Either Text Text)) -> (NameListCmd -> IO (Either Text Text)) -> (SaleCmd -> IO (Either Text Text)) -> TQueue GroupEvent -> Maybe GroupId -> IO ()
runGroupLane cc turns nameCodesPerDay_ runMoney runNameList runSale q groupId_ = case groupId_ of
  Just groupId -> do
    promoteOwner cc groupId
    -- Reconciling precedes the first batch, so queued events write after the correction.
    reconcileTrackers cc groupId
    forever $ do
      evs <- atomically $ (:) <$> readTQueue q <*> flushTQueue q
      mapM_ (handleGroupEvent cc turns nameCodesPerDay_ runMoney runNameList runSale groupId) (coalesceTrackerRefreshes evs)
  Nothing -> forever $ void $ atomically (readTQueue q)

-- The earliest joined member is promoted, not the one who just joined, so a join the lane never handled
-- (under --run-cli, or lost in a crash) or a failed attempt never hands the group to a later joiner.
promoteOwner :: ChatController -> GroupId -> IO ()
promoteOwner cc groupId =
  withDB' "getManagedGroup" cc getManagedGroup >>= \case
    Right (Just ManagedGroup {mgOwnerBootstrapped}) ->
      sendChatCmd cc (APIListMembers groupId) >>= \case
        Right CRGroupMembers {group = Group {groupInfo = groupInfo@GroupInfo {groupProfile}, members}}
          -- An owner made by hand only needs the flag set, or promoting would add a second owner.
          | any (\m -> memberRole' m == GROwner && memberCurrent m) members -> do
              unless mgOwnerBootstrapped $ void $ withDB' "markOwnerBootstrapped" cc (`markOwnerBootstrapped` groupId)
              syncServiceProfile cc groupId True groupProfile
          -- A crash between setting the flag and promoting leaves no owner, and only the operator may retry.
          | mgOwnerBootstrapped -> logError $ noOwnerHint (groupName' groupInfo)
          | otherwise -> mapM_ (promoteFirstOwner cc groupInfo) $ listToMaybe $ sortOn groupMemberId' $ filter joined members
        r -> logError $ "badge group members not listed: " <> tshow r
    _ -> pure ()
  where
    -- A member still joining cannot act yet, so it is not a candidate.
    joined m = memberStatus m `elem` [GSMemConnected, GSMemComplete]

-- The live local name, quoted as --run-cli parses it, can differ from the configured one after a name clash or a rename.
noOwnerHint :: GroupName -> Text
noOwnerHint gName =
  "the badge group has no member owner, make one with /mr #" <> viewName gName <> " <member> owner in --run-cli mode"
    <> ", or a member pending review with /accept member #" <> viewName gName <> " @<member> owner in --run-cli mode"

runGroupCmd :: ChatController -> Turns -> Maybe Int -> (MoneyCmd -> IO (Either Text Text)) -> (NameListCmd -> IO (Either Text Text)) -> (SaleCmd -> IO (Either Text Text)) -> GroupId -> GroupCmd -> IO ()
runGroupCmd cc turns nameCodesPerDay_ runMoney runNameList runSale groupId = \case
  GCIssue bt months uses status
    | hasTracker uses ->
        issueOneCode cc bt months status uses >>= \case
          Left _ -> reply issueFailedText
          Right (code, badgeCodeId) -> do
            now <- truncateToSecond <$> getCurrentTime
            sendGroupText cc groupId ("tracker, code " <> tshow badgeCodeId <> " is lost") (initialTrackerBody code uses)
              >>= mapM_ (\iid -> withDB' "setCodeGroupItem" cc $ \db -> setCodeGroupItem db badgeCodeId iid now)
  cmd@GCIssueName {} | Just nameCodesPerDay <- nameCodesPerDay_ -> withinNameCodes nameCodesPerDay $ answer cmd >>= reply
  cmd@GCMoney {} -> answer cmd >>= void . sendGroupText cc groupId "money reply, /balance shows what was recorded"
  GCSale cmd -> runSale cmd >>= void . sendGroupText cc groupId "sale reply, /sale shows the sale" . either id id
  cmd -> answer cmd >>= reply
  where
    answer = fmap (either id id) . runCmd FromGroup cc turns (isJust nameCodesPerDay_) runMoney runNameList
    reply = void . sendGroupText cc groupId "reply, any codes in it are lost"
    withinNameCodes nameCodesPerDay issue = do
      since <- addUTCTime (negate nominalDay) <$> getCurrentTime
      withDB' "groupNameCodesIssuedSince" cc (`groupNameCodesIssuedSince` since) >>= \case
        Right issued
          | issued < nameCodesPerDay -> issue
          | otherwise -> reply $ "At most " <> tshow nameCodesPerDay <> " name codes are issued in a day, " <> tshow issued <> " so far. Issue more with //issue name in --run-cli."
        Left _ -> reply issueFailedText

type NamesOn = Bool

runCmd :: CmdSource -> ChatController -> Turns -> NamesOn -> (MoneyCmd -> IO (Either Text Text)) -> (NameListCmd -> IO (Either Text Text)) -> GroupCmd -> IO (Either Text Text)
runCmd source cc turns namesOn runMoney runNameList = \case
  GCIssue bt months uses status -> codeReply formatBadgeCode . fmap fst <$> issueOneCode cc bt months status uses
  GCBulk bt months count -> Right <$> issueMany count (fmap (formatBadgeCode . fst) <$> issueOneCode cc bt months CPSFree singleUse)
  GCIssueName {} | not namesOn -> pure $ Left namesOffText
  GCIssueName len years status expiresAt_ -> do
    now <- getCurrentTime
    if maybe False (<= now) expiresAt_
      then pure $ Left "Not issued: the date is in the past."
      else codeReply (\(code, expiresAt) -> formatNameCode code <> ". Valid until " <> fmtTime expiresAt <> ".") <$> issueNameCode cc source len years status expiresAt_
  -- Naming the code tells concurrent revokes apart; the command already made it public.
  GCRevoke code -> named (formatBadgeCode code) <$> revokeWithTracker cc code
  GCRevokeName code -> named (formatNameCode code) <$> revokeNameCode turns cc code
  GCMoney cmd -> runMoney cmd
  GCNameList cmd -> runNameList cmd
  GCSale _ -> pure $ Left "Registration is shown and switched only in the service's group."
  where
    codeReply format = bimap (const issueFailedText) (("Code: " <>) . format)
    named shown = let prefixed = ((shown <> ": ") <>) in bimap prefixed prefixed
    issueMany count issueOne = do
      (errs, issued) <- partitionEithers <$> replicateM count issueOne
      pure . T.intercalate "\n" $ case errs of
        [] -> issued
        _ : _ -> issued <> ["Issued " <> tshow (length issued) <> " of " <> tshow count <> " codes. The remaining codes could not be issued."]

namesOffText :: Text
namesOffText = "Names are not enabled on this service, so name codes cannot be issued."

-- The label says what is lost when the send fails, since the log line is its only trace.
sendGroupText :: HasCallStack => ChatController -> GroupId -> Text -> Text -> IO (Maybe ChatItemId)
sendGroupText cc groupId label txt =
  sendChatCmd cc (APISendMessages (SRGroup groupId Nothing False) False Nothing False (ComposedMessage Nothing Nothing (MCText txt) M.empty MPNormal :| [])) >>= \case
    Right CRNewChatItems {chatItems = ci : _} -> pure (Just (aChatItemId ci))
    r -> withFrozenCallStack logError ("badge group message not sent (" <> label <> "): " <> tshow r) $> Nothing

initialTrackerBody :: BadgeCode -> Int -> Text
initialTrackerBody code total = trackerBody code total total Nothing

-- The body is dated by the last redemption, not now, because reconcile rewrites it after a restart.
-- The code is green only while it can still be redeemed.
trackerBody :: BadgeCode -> Int -> Int -> Maybe UTCTime -> Text
trackerBody code remaining total redeemedAt
  | remaining > 0 = "!2 " <> formatBadgeCode code <> "!\n" <> tshow remaining <> " of " <> tshow total <> " uses remaining" <> lastUsed
  | otherwise = formatBadgeCode code <> "\nAll " <> tshow total <> " uses redeemed" <> lastUsed
  where
    lastUsed = maybe "" ((", last used " <>) . fmtTime) redeemedAt

revokedBody :: BadgeCode -> Text
revokedBody code = formatBadgeCode code <> "\nRevoked, can no longer be redeemed"

fmtTime :: UTCTime -> Text
fmtTime = T.pack . formatTime defaultTimeLocale "%Y-%m-%d %H:%M UTC"

data TrackerAction = Edit | Repost
  deriving (Eq, Show)

-- The core refuses to edit a sent message older than this.
editWindow :: NominalDiffTime
editWindow = nominalDay

trackerDecision :: UTCTime -> UTCTime -> TrackerAction
trackerDecision now sentAt
  | diffUTCTime now sentAt < editWindow = Edit
  | otherwise = Repost

-- A repost publishes the code a second time, so the reconcile pass may only edit.
data RepostPolicy = MayRepost | EditOnly

-- A deleted or moderated tracker is not reposted, because deleting it does not revoke the code.
setTrackerBody :: ChatController -> GroupId -> Int64 -> RepostPolicy -> (CodeTracker -> Maybe Text) -> IO ()
setTrackerBody cc groupId badgeCodeId policy mkBody =
  withDB' "getCodeTracker" cc (`getCodeTracker` badgeCodeId) >>= \case
    Right (Just tracker@CodeTracker {trackerItemId, trackerSentAt}) ->
      forM_ (mkBody tracker) $ \body -> do
        now <- truncateToSecond <$> getCurrentTime
        let repost =
              trackerItemText cc groupId trackerItemId >>= \case
                Nothing -> logWarn $ "badge group tracker not reposted, code " <> tshow badgeCodeId <> " is no longer published"
                -- Past the window every write reposts, so an unchanged body is not posted again.
                Just current ->
                  unless (current == body) $
                    sendGroupText cc groupId ("tracker repost, code " <> tshow badgeCodeId <> " keeps its old message") body
                      >>= mapM_ (\i -> withDB' "setCodeGroupItem" cc (\db -> setCodeGroupItem db badgeCodeId i now))
            -- The core can also refuse an edit inside the window, because it uses the message's own timestamp.
            uneditable = case policy of
              MayRepost -> repost
              EditOnly -> logWarn $ "badge group tracker left uncorrected, code " <> tshow badgeCodeId <> " can no longer be edited"
        case trackerDecision now trackerSentAt of
          Edit ->
            sendChatCmd cc (APIUpdateChatItem (ChatRef CTGroup groupId Nothing) trackerItemId False False (UpdatedMessage (MCText body) M.empty MPNormal)) >>= \case
              Right CRChatItemUpdated {} -> pure ()
              Right CRChatItemNotChanged {} -> pure ()
              Left (ChatError CEInvalidChatItemUpdate) -> uneditable
              -- Any other failure may still have applied the edit, so a repost could publish the code twice.
              r -> logError $ "badge group tracker not updated, code " <> tshow badgeCodeId <> ": " <> tshow r
          Repost -> uneditable
    _ -> pure ()

-- A revoke and a redemption can arrive in either order, so a revoked tracker is left alone.
counterBody :: BadgeCode -> CodeTracker -> Maybe Text
counterBody code CodeTracker {redeemCount, redeemLimit, revokedAt, redeemedAt}
  | isJust revokedAt = Nothing
  | otherwise = Just $ trackerBody code (redeemLimit - redeemCount) redeemLimit redeemedAt

hasTracker :: Int -> Bool
hasTracker redeemLimit = redeemLimit > singleUse

-- The tracker edit reaches every member, so the group lane runs it off the request path.
-- Without a lane (--run-cli, or no [group]) it runs here, before the response.
refreshTracker :: ChatController -> Maybe (TQueue GroupEvent) -> Int64 -> BadgeCode -> IO ()
refreshTracker cc trackerQ_ badgeCodeId code = case trackerQ_ of
  Just q -> atomically $ writeTQueue q (GETracker badgeCodeId code)
  Nothing -> logUncaught $ withManagedGroup cc $ \groupId -> updateTracker cc groupId badgeCodeId code

updateTracker :: ChatController -> GroupId -> Int64 -> BadgeCode -> IO ()
updateTracker cc groupId badgeCodeId code = setTrackerBody cc groupId badgeCodeId MayRepost (counterBody code)

-- | Left is a refusal or a failure; both sides are the text to show whoever sent the revoke.
revokeWithTracker :: ChatController -> BadgeCode -> IO (Either Text Text)
revokeWithTracker cc code =
  revokeBadgeCode cc code >>= \case
    -- The message is retired before the answer, so the answer never sits beside a live counter.
    Right (Revoked badgeCodeId) -> Right "Revoked." <$ retire badgeCodeId
    -- A repeated revoke repairs a message that an earlier revoke failed to update.
    Right (AlreadyRevoked badgeCodeId) -> Right "Already revoked." <$ retire badgeCodeId
    Right AlreadyRedeemed -> pure $ Left "Fully redeemed. It cannot be revoked."
    Right NoSuchCode -> pure $ Left "No such code."
    Left _ -> pure $ Left "The code could not be revoked."
  where
    retire badgeCodeId = logUncaught $ withManagedGroup cc $ \groupId ->
      setTrackerBody cc groupId badgeCodeId MayRepost (const $ Just $ revokedBody code)

withManagedGroup :: ChatController -> (GroupId -> IO ()) -> IO ()
withManagedGroup cc action =
  withDB' "getManagedGroup" cc getManagedGroup >>= \case
    Right (Just ManagedGroup {mgGroupId}) -> action mgGroupId
    _ -> pure ()

-- A claim's refresh is queued after the claim commits, so a crash can drop it.
reconcileTrackers :: ChatController -> GroupId -> IO ()
reconcileTrackers cc groupId = do
  editableAfter <- addUTCTime (-editWindow) <$> getCurrentTime
  withDB' "getEditableTrackers" cc (`getEditableTrackers` editableAfter) >>= \case
    Left _ -> logError "badge group trackers not reconciled: tracked code lookup failed"
    Right codes -> forM_ codes $ \(badgeCodeId, itemId) -> logUncaught $ reconcileTracker cc groupId badgeCodeId itemId

-- An unchanged edit still walks every member, so a tracker already showing the right text is skipped.
reconcileTracker :: ChatController -> GroupId -> Int64 -> ChatItemId -> IO ()
reconcileTracker cc groupId badgeCodeId itemId =
  readTrackerCode cc groupId badgeCodeId itemId >>= mapM_ reconcile
  where
    reconcile (code, current) = setTrackerBody cc groupId badgeCodeId EditOnly (correctedBody code current)
    -- A crash after a revoke committed can leave its tracker still counting, so a revoked code is retired here.
    correctedBody code current tracker@CodeTracker {revokedAt} =
      mfilter (/= current) $ if isJust revokedAt then Just (revokedBody code) else counterBody code tracker

readTrackerCode :: ChatController -> GroupId -> Int64 -> ChatItemId -> IO (Maybe (BadgeCode, Text))
readTrackerCode cc groupId badgeCodeId itemId =
  trackerItemText cc groupId itemId >>= \case
    Nothing -> do
      logWarn $ "badge group tracker not read, code " <> tshow badgeCodeId
      pure Nothing
    Just current -> case codeInTracker current of
      Nothing -> do
        logError $ "badge group tracker carries no readable code, code " <> tshow badgeCodeId
        pure Nothing
      Just code -> pure (Just (code, current))

codeInTracker :: Text -> Maybe BadgeCode
codeInTracker = listToMaybe . mapMaybe parseBadgeCode . T.words

-- The item is read from the store, because the core's item info also loads every edit and every member's delivery status.
-- Moderation can keep a deleted item's content, so itemDeleted is checked.
trackerItemText :: ChatController -> GroupId -> ChatItemId -> IO (Maybe Text)
trackerItemText cc groupId itemId =
  readTVarIO (currentUser cc) $>>= \user ->
    withDB' "getGroupChatItem" cc (\db -> runExceptT $ getGroupInfo db (storeCxt cc) user groupId >>= \g -> getGroupChatItem db user g itemId) <&> \case
      Right (Right (CChatItem _ ChatItem {content, meta = CIMeta {itemDeleted}})) | isNothing itemDeleted -> Just (ciContentToText content)
      _ -> Nothing
