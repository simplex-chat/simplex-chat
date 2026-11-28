{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module API.Docs.Types where

import API.Docs.Syntax.Types
import API.TypeInfo
import Data.Bifunctor (second)
import Data.Char (isLower, isUpper, toLower, toUpper)
import Data.List (find, mapAccumL, sortOn)
import qualified Data.List.NonEmpty as L
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import GHC.Generics
import Simplex.Chat.Controller
import Simplex.Chat.Markdown
import Simplex.Chat.Messages
import Simplex.Chat.Messages.CIContent
import Simplex.Chat.Messages.CIContent.Events
import Simplex.Chat.Protocol
import Simplex.Chat.Store.Profiles
import Simplex.Chat.Store.Shared
import Simplex.Chat.Operators
import Simplex.Chat.ChainAddress
import Simplex.Messaging.Agent.Store.Entity (DBStored (..))
import Simplex.Chat.Badges
import Simplex.Chat.StoreService
import Simplex.Chat.Names
import Simplex.Chat.Types
import Simplex.Chat.Types.Preferences
import Simplex.Chat.Types.Shared
import Simplex.Chat.Types.UITheme
import Simplex.FileTransfer.Transport
import Simplex.FileTransfer.Types hiding (RcvFileStatus) -- the type with the same name is used in simplex-chat.
import Simplex.Messaging.Agent.Env.SQLite (ServerRoles (..))
import Simplex.Messaging.Agent.Protocol
import Simplex.Messaging.Client
import Simplex.Messaging.Crypto.File
import Simplex.Messaging.Parsers (dropPrefix, fstToLower)
import Simplex.Messaging.Protocol (BlockingInfo (..), BlockingReason (..), CommandError (..), ErrorType (..), NameErrorType (..), NetworkError (..), ProtocolType (..), ProxyError (..))
import Simplex.Messaging.Protocol.Types (ClientNotice (..))
import Simplex.Messaging.Transport
import Simplex.Messaging.Transport.KeepAlive (KeepAliveOpts (..))
import Simplex.Chat.Remote.Types (CtrlAppInfo (..))
import Simplex.RemoteControl.Types
import System.Console.ANSI.Types (Color (..))

data CTDoc = CTDoc
  { typeDef :: APITypeDef,
    typeSyntax :: Expr, -- syntax for types used in commands
    typeDescr :: Text
  }

docTypeName :: CTDoc -> String
docTypeName CTDoc {typeDef = APITypeDef name _} = name

toAPIField :: ConsName -> FieldInfo -> APIRecordField
toAPIField typeName = snd . toAPIField_ typeName (S.empty, chatTypeDefs)

chatTypeDefs :: M.Map String APITypeDef
chatTypeDefs = M.fromList $ map (\CTDoc {typeDef = td@(APITypeDef name _)} -> (name, td)) chatTypesDocs

chatTypesDocs :: [CTDoc]
chatTypesDocs = sortOn docTypeName $! snd $! mapAccumL toCTDoc (S.empty, M.empty) chatTypesDocsData
  where
    toCTDoc !tds sumTypeInfo@(STI typeName _, _, _, _, typeSyntax, typeDescr) =
      let (tds', td_) = toTypeDef tds sumTypeInfo
       in case td_ of
            Just typeDef -> (tds', CTDoc {typeDef, typeSyntax, typeDescr})
            Nothing -> error $ "Recursive type: " <> typeName

toTypeDef :: (S.Set String, M.Map String APITypeDef) -> (SumTypeInfo, SumTypeJsonEncoding, String, [ConsName], Expr, Text) -> ((S.Set String, M.Map String APITypeDef), Maybe APITypeDef)
toTypeDef acc@(!visited, !typeDefs) (STI typeName allConstrs, jsonEncoding, consPrefix, hideConstrs, _, _) =
  let constrs = filter ((`notElem` hideConstrs) . consName') allConstrs
   in case M.lookup typeName typeDefs of
        Just td -> (acc, Just td)
        Nothing
          | S.member typeName visited -> (acc, Nothing)
          | otherwise -> case jsonEncoding of
              STRecord -> case constrs of
                [RecordTypeInfo {fieldInfos}] ->
                  let fields = fromMaybe (error $ "Record type without fields: " <> typeName) $ L.nonEmpty fieldInfos
                      ((visited', typeDefs'), fields') = mapAccumL (toAPIField_ typeName) (S.insert typeName visited, typeDefs) fields
                      td = APITypeDef typeName $ ATDRecord $ L.toList fields'
                   in ((S.insert typeName visited', M.insert typeName td typeDefs'), Just td)
                _ -> error $ "Record type with " <> show (length constrs) <> " constructors: " <> typeName
              STUnion -> if length constrs > 1 then toUnionType constrs else unionError constrs
              STUnion1 -> if length constrs == 1 then toUnionType constrs else unionError constrs
              STEnum -> if length constrs > 1 then toEnumType constrs else enumError constrs
              STEnum1 -> if length constrs == 1 then toEnumType constrs else enumError constrs
              STEnum' f
                | length constrs <= 1 -> enumError constrs
                | null consPrefix -> toEnumType_ f constrs
                | otherwise -> error $ "Enum type with custom encoding and prefix: " <> typeName
  where
    toUnionType constrs =
      let ((visited', typeDefs'), members) = mapAccumL toUnionMember (S.insert typeName visited, typeDefs) $ fromMaybe (unionError constrs) $ L.nonEmpty constrs
          td = APITypeDef typeName $ ATDUnion members
       in ((S.insert typeName visited', M.insert typeName td typeDefs'), Just td)
    toUnionMember tds RecordTypeInfo {consName, fieldInfos} =
      let memberTag = normalizeConsName consPrefix consName
       in second (ATUnionMember memberTag) $ mapAccumL (toAPIField_ typeName) tds fieldInfos
    unionError constrs = error $ "Union type with " <> show (length constrs) <> " constructor(s): " <> typeName
    toEnumType = toEnumType_ $ normalizeConsName consPrefix
    toEnumType_ f constrs =
      let members = L.map toEnumMember $ fromMaybe (enumError constrs) $ L.nonEmpty constrs
          td = APITypeDef typeName $ ATDEnum members
       in ((S.insert typeName visited, M.insert typeName td typeDefs), Just td)
      where
        toEnumMember RecordTypeInfo {consName, fieldInfos} = case fieldInfos of
          [] -> f consName
          _ -> error $ "Enum type with fields in constructor: " <> typeName <> ", " <> consName
    enumError constrs = error $ "Enum type with " <> show (length constrs) <> " constructor(s): " <> typeName

toAPIField_ :: ConsName -> (S.Set String, M.Map String APITypeDef) -> FieldInfo -> ((S.Set String, M.Map String APITypeDef), APIRecordField)
toAPIField_ typeName tds (FieldInfo fieldName typeInfo) = second (APIRecordField fieldName) $ toAPIType typeInfo
  where
    toAPIType :: TypeInfo -> ((S.Set String, M.Map String APITypeDef), APIType)
    toAPIType = \case
      TIType (ST name _) -> apiTypeForName name
      TIOptional tInfo -> second ATOptional $ toAPIType tInfo
      TIArray {elemType, nonEmpty} -> second (`ATArray` nonEmpty) $ toAPIType elemType
      TIMap {keyType = ST name _, valueType}
        | name `elem` primitiveTypes -> second (ATMap (PT name)) $ toAPIType valueType
        | otherwise -> error $ "Non-primitive key type in " <> typeName <> ", " <> fieldName
    apiTypeForName :: String -> ((S.Set String, M.Map String APITypeDef), APIType)
    apiTypeForName name
      | name `elem` primitiveTypes = (tds, ATPrim $ PT name)
      | otherwise = case M.lookup name $ snd tds of
          Just td -> (tds, ATDef td)
          Nothing -> case find (\(STI name' _, _, _, _, _, _) -> name == name') chatTypesDocsData of
            Just sumTypeInfo ->
              let (tds', td_) = toTypeDef tds sumTypeInfo -- recursion to outer function, loops are resolved via type defs map lookup
               in case td_ of
                    Just td -> (tds', ATDef td)
                    Nothing -> (tds', ATRef name)
            Nothing -> error $ "Undefined type: " <> name

data SumTypeJsonEncoding = STRecord | STUnion | STUnion1 | STEnum | STEnum1 | STEnum' (ConsName -> String)

dropPfxSfx :: String -> String -> ConsName -> String
dropPfxSfx pfx sfx = dropSuffix sfx . dropPrefix pfx

fstToUpper :: String -> String
fstToUpper "" = ""
fstToUpper (h : t) = toUpper h : t

consLower :: String -> ConsName -> String
consLower pfx = map toLower . dropPrefix pfx

consSep :: String -> Char -> ConsName -> String
consSep pfx sep = foldr (\c s -> if isUpper c then sep : toLower c : s else c : s) "" . dropPrefix pfx

consSnake :: String -> ConsName -> String
consSnake pfx = snd . foldr (\c (upper, s) -> (isUpper c, if isLower c && upper then c : '_' : s else toLower c : s)) (False, "") . dropPrefix pfx

dropSuffix :: String -> String -> String
dropSuffix sfx s =
  let (s', sfx') = splitAt (length s - length sfx) s
   in fstToLower $ if sfx' == sfx then s' else s

normalizeConsName :: String -> ConsName -> ConsName
normalizeConsName pfx consName
  | null pfx && uppercase = consName
  | null pfx = fstToLower consName
  | uppercase = map toUpper noPfx
  | otherwise = noPfx
  where
    uppercase = all (\c -> isUpper c || c == '_') consName
    noPfx = dropPrefix pfx consName

-- making chatDir optional because clients use CIDirection? instead of CIQDirection (the type is replaced in Types.hs)
ciQuoteType :: SumTypeInfo
ciQuoteType = updateFields mkOptional $ sti @(CIQuote 'CTDirect)
  where
    mkOptional = map (\f@(FieldInfo n t) -> if n == "chatDir" then FieldInfo n (TIOptional t) else f)

removeField :: String -> SumTypeInfo -> SumTypeInfo
removeField n = updateFields $ mapMaybe (\f@(FieldInfo n' _) -> if n == n' then Nothing else Just f)
   
updateFields :: ([FieldInfo] -> [FieldInfo]) -> SumTypeInfo -> SumTypeInfo
updateFields f st@(STI _ records) = st {recordTypes = map (\(RecordTypeInfo name fields) -> RecordTypeInfo name $ f fields) records}

-- type info, JSON encoding, constructor prefix, removed constructors, string encoding for commands, description
chatTypesDocsData :: [(SumTypeInfo, SumTypeJsonEncoding, String, [ConsName], Expr, Text)]
chatTypesDocsData =
  [ ((sti @(Chat 'CTDirect)) {typeName = "AChat"}, STRecord, "", [], "", ""),
    ((sti @JSONBadge) {typeName = "LocalBadge"}, STRecord, "", [], "", ""),
    ((sti @JSONChatInfo) {typeName = "ChatInfo"}, STUnion, "JCInfo", ["JCInfoInvalidJSON"], "", ""),
    ((sti @JSONCIContent) {typeName = "CIContent"}, STUnion, "JCI", ["JCIInvalidJSON"], "", ""),
    ((sti @JSONCIDeleted) {typeName = "CIDeleted"}, STUnion, "JCID", [], "", ""),
    ((sti @JSONCIDirection) {typeName = "CIDirection"}, STUnion, "JCI", [], "", ""),
    ((sti @JSONCIFileStatus) {typeName = "CIFileStatus"}, STUnion, "JCIFS", [], "", ""),
    ((sti @JSONCIStatus) {typeName = "CIStatus"}, STUnion, "JCIS", [], "", ""),
    (ciQuoteType, STRecord, "", [], "", ""),
    (STI "AChatItem" [RecordTypeInfo "AChatItem" [FieldInfo "chatInfo" (ti "ChatInfo"), FieldInfo "chatItem" (ti "ChatItem")]], STRecord, "", [], "", ""),
    (STI "AChatItemUpdate" [RecordTypeInfo "AChatItemUpdate" [FieldInfo "chatInfo" (ti "ChatInfo"), FieldInfo "chatItem" (ti "ChatItem"), FieldInfo "prevChatItem" (ti "ChatItem")]], STRecord, "", [], "", "Updated message, with the message before the update."),
    (STI "ACIReaction" [RecordTypeInfo "ACIReaction" [FieldInfo "chatInfo" (ti "ChatInfo"), FieldInfo "chatReaction" (ti "CIReaction")]], STRecord, "", [], "", ""),
    -- (STI "JSONObject" [], STRecord, "", [], "Arbitrary JSON object."),
    -- (STI "UTCTime" [], STRecord, "", [], "Timestampe in ISO8601 format as string."),
    (STI "VersionRange" [RecordTypeInfo "VersionRange" [FieldInfo "minVersion" (ti TInt), FieldInfo "maxVersion" (ti TInt)]], STRecord, "", [], "", ""),
    (STI "UserContactRequestRef" [RecordTypeInfo "UserContactRequestRef" [FieldInfo "contactRequestId" (ti TInt64), FieldInfo "rejectionSupported" (ti TBool)]], STRecord, "", [], "", ""),
    (sti @(ChatItem 'CTDirect 'MDSnd), STRecord, "", [], "", ""),
    (sti @(CIFile 'MDSnd), STRecord, "", [], "", ""),
    (sti @(CIMeta 'CTDirect 'MDSnd), STRecord, "", [], "", ""),
    (sti @(CIReaction 'CTDirect 'MDSnd), STRecord, "", [], "", ""),
    (sti @(ContactUserPref SimplePreference), STUnion, "CUP", [], "", ""),
    (sti @(ContactUserPreference SimplePreference), STRecord, "", [], "", ""),
    (sti @(CreatedConnLink 'CMContact), STRecord, "", [], Param "connFullLink" <> Optional "" (" " <> Param "$0") "connShortLink", ""),
    (sti @AddRelayResult, STRecord, "", [], "", ""),
    (sti @AddressSettings, STRecord, "", [], "", ""),
    (sti @AgentCryptoError, STUnion, "", ["RATCHET_EARLIER", "RATCHET_SKIPPED"], "", ""), -- TODO add fields to types
    (sti @AgentErrorType, STUnion, "", [], "", ""),
    (sti @AgentServiceError, STUnion, "ASE", [], "", ""),
    (STI "AppVersionRange" [RecordTypeInfo "AppVersionRange" [FieldInfo "minVersion" (TIType (ST TString [])), FieldInfo "maxVersion" (TIType (ST TString []))]], STRecord, "", [], "", "Remote controller app version range (min and max as version strings)."),
    (sti @AutoAccept, STRecord, "", [], "", ""),
    (sti @BadgeProof, STRecord, "", [], "", ""),
    (sti @BadgeRedeemError, STUnion, "BRE", [], "", ""),
    (sti @BlockingInfo, STRecord, "", [], "", ""),
    (sti @BlockingReason, STEnum, "BR", [], "", ""),
    (sti @BlockToken, STUnion, "", [], "", ""),
    (sti @BrokerErrorType, STUnion, "", [], "", ""),
    (sti @BusinessChatInfo, STRecord, "", [], "", ""),
    (sti @BusinessChatType, STEnum, "BC", [], "", ""),
    (sti @ChainAddress, STRecord, "", [], "", "Chain address or URI in a message text. currency: what the link text names, resolved from the core's tables of chains and tokens. walletUri: the URI to open in a wallet."),
    (sti @ChainCurrency, STUnion, "CY", [], "", "symbol: the currency sign, ₿ for Bitcoin or ϟ for Lightning. amount: in BTC for symbol, in units of the ticker for ticker. invoice: the address is a Lightning invoice, offer or LNURL, not the recipient's address. chainName: the EVM chain other than Ethereum, or Solana for a Solana token. unknown: the chain or token is outside the core's tables; the amount is omitted."),
    (sti @ChatBotCommand, STUnion, "CBC", [], "", ""),
    (sti @ChatDeleteMode, STUnion, "CDM", [], Param "type" <> Choice "self" [("messages", ""), ("archive", "")] (OnOffParam "notify" "notify" (Just True)), ""),
    (sti @ChatError, STUnion, "Chat", ["ChatErrorDatabase", "ChatErrorRemoteHost", "ChatErrorRemoteCtrl"], "", ""),
    (sti @ChatErrorType, STUnion, "CE", ["CEContactNotFound", "CEServerProtocol", "CECallState", "CEInvalidChatMessage"], "", ""),
    (sti @BadgeStatus, STEnum, "BS", [], "", ""),
    (sti @BadgeType, STEnum, "BT", ["BTUnknown"], "", ""),
    (sti @ChatFeature, STEnum, "CF", [], "", ""),
    (sti @ChatItemDeletion, STRecord, "", [], "", "Message deletion result."),
    (sti @ChatLayout, STEnum, "CL", ["CLUnknown"], "", ""),
    (sti @ChatPeerType, STEnum, "CPT", ["CPTUnknown"], "", ""),
    (sti @ChatRef, STRecord, "", [], Param "chatType" <> Param "chatId" <> Optional "" (Param "$0") "chatScope", "Used in API commands. Chat scope can only be passed with groups."),
    (sti @ChatSettings, STRecord, "", [], "", ""),
    (sti @ChatStats, STRecord, "", [], "", ""),
    (sti @ChatType, STEnum, "CT", ["CTContactRequest", "CTContactConnection"], Choice "self" [("direct", "@"), ("group", "#"), ("local", "*")] "", ""),
    (sti @ChatWallpaper, STRecord, "", [], "", ""),
    (sti @ChatWallpaperScale, STEnum, "CWS", [], "", ""),
    (sti @CICallStatus, STEnum, "CISCall", [], "", ""),
    (sti @CIDeleteMode, STEnum, "CIDM", [], "", ""),
    (sti @CIForwardedFrom, STUnion, "CIFF", [], "", ""),
    (sti @CIGroupInvitation, STRecord, "", [], "", ""),
    (sti @CIGroupInvitationStatus, STEnum, "CIGIS", [], "", ""),
    (sti @CIMention, STRecord, "", [], "", ""),
    (sti @CIMentionMember, STRecord, "", [], "", ""),
    (sti @CIReactionCount, STRecord, "", [], "", ""),
    (sti @CITimed, STRecord, "", [], "", ""),
    (sti @ClientNotice, STRecord, "", [], "", ""),
    (sti @CtrlAppInfo, STRecord, "", [], "", "Remote controller application info."),
    (sti @Color, STEnum, "", [], "", ""),
    (sti @CommandError, STUnion, "", [], "", ""),
    (sti @CommandErrorType, STUnion, "", [], "", ""),
    (sti @CommentsGroupPreference, STRecord, "", [], "", ""),
    (sti @ComposedMessage, STRecord, "", [], "", ""),
    (sti @ConditionsAcceptance, STUnion, "CA", [], "", ""),
    (sti @Connection, STRecord, "", [], "", ""),
    (sti @ConnectionEntity, STUnion, "", [], "", ""),
    (sti @ConnectionErrorType, STUnion, "", [], "", ""),
    (sti @ConnectionMode, (STEnum' $ take 3 . consLower "CM"), "", [], "", ""),
    (sti @ConnectionPlan, STUnion, "CP", [], "", ""),
    (sti @ConnStatus, STUnion, "Conn", [], "", ""),
    (sti @ConnType, (STEnum' $ consSep "Conn" '_'), "", [], "", ""),
    (sti @Contact, STRecord, "", [], "", ""),
    (sti @ContactAddressPlan, STUnion, "CAP", [], "", ""),
    (sti @ContactShortLinkData, STRecord, "", [], "", ""),
    (sti @ContactStatus, STEnum, "CS", [], "", ""),
    (sti @ContactUserPreferences, STRecord, "", [], "", ""),
    (sti @CryptoFile, STRecord, "", [], "", ""),
    (sti @CryptoFileArgs, STRecord, "", [], "", ""),
    (sti @DomainVerification, STEnum, "DV", [], "", ""),
    (sti @DroppedMsg, STRecord, "", [], "", ""),
    (sti @E2EInfo, STRecord, "", [], "", ""),
    (sti @ErrorType, STUnion, "", [], "", ""),
    (sti @FeatureAllowed, STEnum, "FA", [], "", ""),
    (sti @FileDescr, STRecord, "", [], "", ""),
    (sti @FileError, STUnion, "FileErr", [], "", ""),
    (sti @FileErrorType, STUnion, "", [], "", ""),
    (sti @FileInvitation, STRecord, "", [], "", ""),
    (sti @FileProhibited, STRecord, "", [], "", ""),
    (sti @FileProtocol, STEnum' (consLower "FP"), "", [], "", ""),
    (sti @FileStatus, STEnum, "FS", [], "", ""),
    (sti @FileTransferMeta, STRecord, "", [], "", ""),
    (sti @FileType, STEnum' (consLower "FT"), "", [], "", ""),
    (sti @Format, STUnion, "", ["Unknown"], "", "The format markup is a token of block Markdown syntax; its text is the syntax. The format escape is the backslash of a backslash escape. Bold singleStar: written with single stars."),
    (sti @FormattedText, STRecord, "", [], "", ""),
    (sti @FullGroupPreferences, STRecord, "", [], "", ""),
    (sti @FullPreferences, STRecord, "", [], "", ""),
    (sti @Group, STRecord, "", [], "", ""),
    (sti @GroupChatScope, STUnion1, "GCS", [], "(_support" <> Optional "" (":" <> Param "$0") "groupMemberId_" <> ")", ""),
    (sti @GroupChatScopeInfo, STUnion1, "GCSI", [], "", ""),
    (sti @GroupFeature, STEnum, "GF", [], "", ""),
    (sti @GroupFeatureEnabled, STEnum, "FE", [], "", ""),
    (sti @GroupInfo, STRecord, "", [], "", ""),
    (sti @GroupLink, STRecord, "", [], "", ""),
    (sti @GroupLinkOwner, STRecord, "", [], "", ""),
    (sti @GroupLinkPlan, STUnion, "GLP", [], "", ""),
    (removeField "memberBadgeProof" $ sti @GroupMember, STRecord, "", [], "", ""),
    (sti @GroupMemberAdmission, STRecord, "", [], "", ""),
    (sti @GroupMemberCategory, STEnum' (dropPfxSfx "GC" "Member"), "", [], "", ""),
    (sti @GroupMemberRef, STRecord, "", [], "", ""),
    (sti @GroupMemberRole, STEnum' (dropPfxSfx "GR" ""), "", ["GRUnknown"], "", ""),
    (sti @GroupMemberSettings, STRecord, "", [], "", ""),
    (sti @GroupMemberStatus, STEnum' ((\case "group_deleted" -> "deleted"; "intro_invited" -> "intro-inv"; s -> s) . consSep "GSMem" '_'), "", [], "", ""),
    (sti @GroupOwnerContact, STRecord, "", [], "contact=" <> Param "contactId" <> " owner=" <> Param "memberId", ""),
    (sti @GroupPreference, STRecord, "", [], "", ""),
    (removeField "_json" $ sti @GroupPreferences, STRecord, "", [], "", ""),
    (sti @GroupProfile, STRecord, "", [], "", ""),
    (sti @GroupRelay, STRecord, "", [], "", ""),
    (sti @GroupShortLinkData, STRecord, "", [], "", ""),
    (sti @GroupShortLinkInfo, STRecord, "", [], "", ""),
    (sti @GroupSummary, STRecord, "", [], "", ""),
    (sti @GroupSupportChat, STRecord, "", [], "", ""),
    (sti @GroupType, STEnum, "GT", ["GTUnknown"], "", ""),
    (sti @HandshakeError, STEnum, "", [], "", ""),
    (sti @HostMode, STEnum, "HM", [], "", ""),
    (sti @InlineFileMode, STEnum, "IFM", [], "", ""),
    (sti @InvitationLinkPlan, STUnion, "ILP", [], "", ""),
    (sti @InvitedBy, STUnion, "IB", [], "", ""),
    (sti @KeepAliveOpts, STRecord, "", [], "", ""),
    (sti @LinkContent, STUnion, "LC", [], "", ""),
    (sti @LinkNotice, STRecord, "", [], "", "The app of the removed member or deleted contact does not join or connect via the link for `ttl` seconds, rounded up to a whole hour; a notice without `ttl` does not expire. `ttl` must be positive."),
    (sti @LinkOwnerSig, STRecord, "", [], "", ""),
    (sti @LinkPreview, STRecord, "", [], "", ""),
    (sti @ListEntry, STRecord, "", [], "", ""),
    (sti @BadgeInfo, STRecord, "", [], "", ""),
    (sti @LocalProfile, STRecord, "", [], "", ""),
    (sti @MarkdownBlock, STUnion, "", ["UnknownBlock"], "", ""),
    (sti @MemberCriteria, STEnum1, "MC", [], "", ""),
    (sti @MsgChatLink, STUnion, "MCL", [], "", "Connection link sent in a message - only short links are allowed."),
    (sti @MsgContent, STUnion, "MC", [], "", ""),
    (sti @MsgDecryptError, STEnum, "MDE", [], "", ""),
    (sti @MsgDirection, STEnum, "MD", [], "", ""),
    (sti @MsgErrorType, STUnion, "", [], "", ""), -- check, may be correct?
    (sti @MsgFilter, STEnum, "MF", [], "", ""),
    (sti @MsgReaction, STUnion, "MR", [], "", ""),
    (sti @MsgReceiptStatus, STEnum, "MR", [], "", ""),
    (sti @MsgSigStatus, STEnum, "MSS", [], "", ""),
    (sti @MsgVerified, STUnion, "MV", [], "", ""),
    (sti @NameChange, STUnion, "NC", [], "", ""),
    (sti @NameErrorType, STUnion, "", [], "", ""),
    (sti @NamePrice, STRecord, "", [], "", ""),
    (sti @NameWarning, STUnion, "NW", [], "", ""),
    (sti @NetworkConfig, STRecord, "", [], "", ""),
    (sti @NetworkError, STUnion, "NE", [], "", ""),
    (sti @NetworkTimeout, STRecord, "", [], "", ""),
    (sti @NewUser, STRecord, "", [], "", ""),
    (sti @NoteFolder, STRecord, "", [], "", ""),
    (sti @OperatorTag, STEnum, "OT", [], "", ""),
    (sti @OwnerVerification, STUnion, "OV", [], "", ""),
    (sti @PendingContactConnection, STRecord, "", [], "", ""),
    (sti @PlanResolveMode, STEnum, "PRM", [], Choice "self" [("allGroups", " resolve=allGroups"), ("never", " resolve=never")] "", ""),
    (sti @PrefEnabled, STRecord, "", [], "", ""),
    (removeField "_json" $ sti @Preferences, STRecord, "", [], "", ""),
    (sti @PreparedContact, STRecord, "", [], "", ""),
    (sti @GroupDirectInvitation, STRecord, "", [], "", ""),
    (sti @PreparedGroup, STRecord, "", [], "", ""),
    (sti @Profile, STRecord, "", [], "", ""),
    (sti @ProxyClientError, STUnion, "Proxy", [], "", ""),
    (sti @ProxyError, STUnion, "", [], "", ""),
    (sti @PublicGroupAccess, STRecord, "", [], "", ""),
    (sti @PublicGroupData, STRecord, "", [], "", ""),
    (sti @PublicGroupProfile, STRecord, "", [], "", ""),
    (sti @QueueStatus, STEnum, "", [], "", ""),
    (sti @RatchetSyncState, STEnum, "RS", [], "", ""),
    (sti @RCErrorType, STUnion, "RCE", [], "", ""),
    (sti @RcvConnEvent, STUnion, "RCE", [], "", ""),
    (sti @RcvDirectEvent, STUnion, "RDE", [], "", ""),
    (sti @RcvFileDescr, STRecord, "", [], "", ""),
    (sti @RcvFileStatus, STUnion, "RFS", [], "", ""),
    (sti @RcvFileTransfer, STRecord, "", [], "", ""),
    (sti @RcvGroupEvent, STUnion, "RGE", [], "", ""),
    (sti @RcvMsgError, STUnion, "RME", [], "", ""),
    (sti @RelayCapabilities, STRecord, "", [], "", ""),
    (sti @RelayConnectionResult, STRecord, "", [], "", ""),
    (sti @RelayProfile, STRecord, "", [], "", ""),
    (sti @RelayStatus, STEnum, "RS", [], "", ""),
    (sti @RemoteCtrlInfo, STRecord, "", [], "", ""),
    (sti @RemoteCtrlSessionState, STUnion, "RCS", [], "", ""),
    (sti @RemoteCtrlStopReason, STUnion, "RCSR", [], "", ""),
    (sti @ReportReason, STEnum' (dropPfxSfx "RR" ""), "", ["RRUnknown"], "", ""),
    (sti @RoleGroupPreference, STRecord, "", [], "", ""),
    (sti @SecurityCode, STRecord, "", [], "", ""),
    (sti @SegmentRange, STRecord, "", [], "", ""),
    ((sti @ServerOperator) {typeName = "ServerOperator"}, STRecord, "", [], "", ""),
    (sti @ServerRoles, STRecord, "", [], "", ""),
    (sti @ServerRolesOverride, STRecord, "", [], "", ""),
    (sti @SimplePreference, STRecord, "", [], "", ""),
    (sti @SimplexDomain, STRecord, "", [], "", ""),
    (sti @SimplexDomainClaim, STRecord, "", [], "", ""),
    (sti @SimplexDomainError, STUnion, "SDE", [], "", ""),
    (sti @SimplexDomainProof, STRecord, "", [], "", ""),
    (sti @SimplexLinkType, STEnum, "XL", [], "", ""),
    (sti @SimplexNameInfo, STRecord, "", [], "", ""),
    (sti @SimplexNameType, STEnum, "NT", [], "", ""),
    (sti @SimplexTLD, STEnum, "TLD", [], "", ""),
    (sti @SMPAgentError, STUnion, "", [], "", ""),
    (sti @SMPProxyFallback, STEnum, "SPF", [], "", ""),
    (sti @SMPProxyMode, STEnum, "SPM", [], "", ""),
    (sti @SMPWebPortServers, STEnum, "SWP", [], "", ""),
    (sti @SndCIStatusProgress, STEnum, "SSP", [], "", ""),
    (sti @SndConnEvent, STUnion, "SCE", [], "", ""),
    (sti @SndError, STUnion, "SndErr", [], "", ""),
    (sti @SndFileTransfer, STRecord, "", [], "", ""),
    (sti @SndGroupEvent, STUnion, "SGE", [], "", ""),
    (sti @SocksMode, STEnum, "SM", [], "", ""),
    (sti @SrvError, STUnion, "SrvErr", [], "", ""),
    (sti @StoreError, STUnion, "SE", [], "", ""),
    (sti @StoreServiceErrorCode, STEnum' (consSep "STE" '_'), "", ["STEUnknown"], "", ""),
    (sti @SubscriptionStatus, STUnion, "SS", [], "", ""),
    (sti @SupportGroupPreference, STRecord, "", [], "", ""),
    (sti @SwitchPhase, STEnum, "SP", [], "", ""),
    (sti @TableAlign, STEnum, "TA", [], "", ""),
    (sti @TimedMessagesGroupPreference, STRecord, "", [], "", ""),
    (sti @TimedMessagesPreference, STRecord, "", [], "", ""),
    (sti @TransportError, STUnion, "TE", [], "", ""),
    (sti @TransportSessionMode, STEnum, "TSM", [], "", ""),
    (sti @UIColorMode, STEnum, "UCM", [], "", ""),
    (sti @UIColors, STRecord, "", [], "", ""),
    (sti @UIThemeEntityOverride, STRecord, "", [], "", ""),
    (sti @UIThemeEntityOverrides, STRecord, "", [], "", ""),
    (sti @UnknownCurrency, STEnum, "UC", [], "", ""),
    (sti @UpdatedMessage, STRecord, "", [], "", ""),
    (sti @User, STRecord, "", [], "", ""),
    ((sti @UserChatRelay) {typeName = "UserChatRelay"}, STRecord, "", [], "", ""),
    (sti @UserContact, STRecord, "", [], "", ""),
    (sti @UserContactLink, STRecord, "", [], "", ""),
    (sti @UserContactRequest, STRecord, "", [], "", ""),
    (sti @UserInfo, STRecord, "", [], "", ""),
    (sti @UserOperatorServers, STRecord, "", [], "", ""),
    (sti @UserProfileUpdateSummary, STRecord, "", [], "", ""),
    (sti @UserPwdHash, STRecord, "", [], "", ""),
    ((sti @(UserServer 'PSMP)) {typeName = "UserServer"}, STRecord, "", [], "", ""),
    (sti @XFTPErrorType, STUnion, "", [], "", ""),
    (sti @XFTPRcvFile, STRecord, "", [], "", ""),
    (sti @XFTPSndFile, STRecord, "", [], "", ""),
    -- (sti @DatabaseError, STUnion, "DB", [], "", ""),
    (sti @ChatItemInfo, STRecord, "", [], "", ""),
    (sti @ChatItemVersion, STRecord, "", [], "", ""),
    (sti @ChatListQuery, STUnion, "CLQ", [], "", ""),
    -- (sti @ChatName, STRecord, "", [], "", ""),
    (sti @ChatPagination, STUnion, "CP", [], Choice "self" [("last", "count=" <> Param "count"), ("after", "after=" <> Param "chatItemId" <> " count=" <> Param "count"), ("before", "before=" <> Param "chatItemId" <> " count=" <> Param "count"), ("around", "around=" <> Param "chatItemId" <> " count=" <> Param "count")] ("initial=" <> Param "count"), ""),
    (sti @ConnectionStats, STRecord, "", [], "", ""),
    (sti @GroupSndStatus, STUnion, "GSS", [], "", ""),
    (sti @MemberDeliveryStatus, STRecord, "", [], "", ""),
    -- (sti @MemberReaction, STRecord, "", [], "", ""),
    (sti @MsgContentTag, STEnum' (dropPfxSfx "MC" "_"), "", ["MCUnknown_"], "", ""),
    (sti @NavigationInfo, STRecord, "", [], "", ""),
    -- PTAfter / PTBefore are hidden — bots only need "tail last N chats".
    -- The wire format is parsed by paginationByTimeP in
    -- src/Simplex/Chat/Library/Commands.hs.
    (sti @PaginationByTime, STUnion1, "PT", ["PTAfter", "PTBefore"], "count=" <> Param "count", ""),
    (sti @RcvQueueInfo, STRecord, "", [], "", ""),
    (sti @RcvSwitchStatus, STEnum' (consSnake "RS"), "", [], "", ""),
    -- (sti @SendRef, STRecord, "", [], "", ""),
    (sti @SndQueueInfo, STRecord, "", [], "", ""),
    (sti @SndSwitchStatus, STEnum' (consSnake "SS"), "", [], "", "")
  ]

data SimplePreference = SimplePreference {allow :: FeatureAllowed} deriving (Generic)

data RoleGroupPreference = RoleGroupPreference {enable :: GroupFeatureEnabled, role :: Maybe GroupMemberRole} deriving (Generic)

deriving instance Generic (Chat c)
deriving instance Generic (ChatItem c d)
deriving instance Generic (CIFile d)
deriving instance Generic (CIMeta c d)
deriving instance Generic (CIQuote d)
deriving instance Generic (CIReaction c d)
deriving instance Generic (ContactUserPref p)
deriving instance Generic (ContactUserPreference p)
deriving instance Generic (CreatedConnLink m)
deriving instance Generic AddRelayResult
deriving instance Generic AddressSettings
deriving instance Generic AgentCryptoError
deriving instance Generic AgentErrorType
deriving instance Generic AgentServiceError
deriving instance Generic AutoAccept
deriving instance Generic BadgeProof
deriving instance Generic BadgeRedeemError
deriving instance Generic BlockingInfo
deriving instance Generic BlockingReason
deriving instance Generic BlockToken
deriving instance Generic BrokerErrorType
deriving instance Generic BusinessChatInfo
deriving instance Generic BusinessChatType
deriving instance Generic BadgeStatus
deriving instance Generic BadgeType
deriving instance Generic ChainAddress
deriving instance Generic ChainCurrency
deriving instance Generic ChatBotCommand
deriving instance Generic ChatDeleteMode
deriving instance Generic ChatError
deriving instance Generic ChatErrorType
deriving instance Generic ChatFeature
deriving instance Generic ChatItemDeletion
deriving instance Generic ChatLayout
deriving instance Generic ChatPeerType
deriving instance Generic ChatRef
deriving instance Generic ChatSettings
deriving instance Generic ChatStats
deriving instance Generic ChatType
deriving instance Generic ChatWallpaper
deriving instance Generic ChatWallpaperScale
deriving instance Generic CICallStatus
deriving instance Generic CIDeleteMode
deriving instance Generic CIForwardedFrom
deriving instance Generic CIGroupInvitation
deriving instance Generic CIGroupInvitationStatus
deriving instance Generic CIMention
deriving instance Generic CIMentionMember
deriving instance Generic CIReactionCount
deriving instance Generic CITimed
deriving instance Generic ClientNotice
deriving instance Generic CtrlAppInfo
deriving instance Generic Color
deriving instance Generic CommandError
deriving instance Generic CommandErrorType
deriving instance Generic CommentsGroupPreference
deriving instance Generic ComposedMessage
deriving instance Generic ConditionsAcceptance
deriving instance Generic Connection
deriving instance Generic ConnectionEntity
deriving instance Generic ConnectionErrorType
deriving instance Generic ConnectionMode
deriving instance Generic ConnectionPlan
deriving instance Generic ConnStatus
deriving instance Generic ConnType
deriving instance Generic Contact
deriving instance Generic ContactAddressPlan
deriving instance Generic ContactShortLinkData
deriving instance Generic ContactStatus
deriving instance Generic ContactUserPreferences
deriving instance Generic CryptoFile
deriving instance Generic CryptoFileArgs
deriving instance Generic DomainVerification
deriving instance Generic DroppedMsg
deriving instance Generic E2EInfo
deriving instance Generic ErrorType
deriving instance Generic FeatureAllowed
deriving instance Generic FileDescr
deriving instance Generic FileError
deriving instance Generic FileErrorType
deriving instance Generic FileInvitation
deriving instance Generic FileProhibited
deriving instance Generic FileProtocol
deriving instance Generic FileStatus
deriving instance Generic FileTransferMeta
deriving instance Generic FileType
deriving instance Generic Format
deriving instance Generic FormattedText
deriving instance Generic FullGroupPreferences
deriving instance Generic FullPreferences
deriving instance Generic Group
deriving instance Generic GroupChatScope
deriving instance Generic GroupChatScopeInfo
deriving instance Generic GroupFeature
deriving instance Generic GroupFeatureEnabled
deriving instance Generic GroupInfo
deriving instance Generic GroupLink
deriving instance Generic GroupLinkOwner
deriving instance Generic GroupLinkPlan
deriving instance Generic GroupMember
deriving instance Generic GroupMemberAdmission
deriving instance Generic GroupMemberCategory
deriving instance Generic GroupMemberRef
deriving instance Generic GroupMemberRole
deriving instance Generic GroupMemberSettings
deriving instance Generic GroupMemberStatus
deriving instance Generic GroupOwnerContact
deriving instance Generic GroupPreference
deriving instance Generic GroupPreferences
deriving instance Generic GroupProfile
deriving instance Generic GroupRelay
deriving instance Generic GroupShortLinkData
deriving instance Generic GroupShortLinkInfo
deriving instance Generic GroupType
deriving instance Generic GroupSummary
deriving instance Generic GroupSupportChat
deriving instance Generic HandshakeError
deriving instance Generic HostMode
deriving instance Generic InlineFileMode
deriving instance Generic InvitationLinkPlan
deriving instance Generic InvitedBy
deriving instance Generic JSONBadge
deriving instance Generic JSONChatInfo
deriving instance Generic JSONCIContent
deriving instance Generic JSONCIDeleted
deriving instance Generic JSONCIDirection
deriving instance Generic JSONCIFileStatus
deriving instance Generic JSONCIStatus
deriving instance Generic KeepAliveOpts
deriving instance Generic LinkContent
deriving instance Generic LinkNotice
deriving instance Generic LinkOwnerSig
deriving instance Generic LinkPreview
deriving instance Generic ListEntry
deriving instance Generic BadgeInfo
deriving instance Generic LocalProfile
deriving instance Generic MarkdownBlock
deriving instance Generic MemberCriteria
deriving instance Generic MsgChatLink
deriving instance Generic MsgContent
deriving instance Generic MsgDecryptError
deriving instance Generic MsgDirection
deriving instance Generic MsgErrorType
deriving instance Generic MsgFilter
deriving instance Generic MsgReaction
deriving instance Generic MsgReceiptStatus
deriving instance Generic MsgSigStatus
deriving instance Generic MsgVerified
deriving instance Generic NameChange
deriving instance Generic NameErrorType
deriving instance Generic NamePrice
deriving instance Generic NameWarning
deriving instance Generic NetworkConfig
deriving instance Generic NetworkError
deriving instance Generic NetworkTimeout
deriving instance Generic NewUser
deriving instance Generic NoteFolder
deriving instance Generic OperatorTag
deriving instance Generic OwnerVerification
deriving instance Generic PendingContactConnection
deriving instance Generic PlanResolveMode
deriving instance Generic PrefEnabled
deriving instance Generic Preferences
deriving instance Generic PreparedContact
deriving instance Generic GroupDirectInvitation
deriving instance Generic PreparedGroup
deriving instance Generic Profile
deriving instance Generic ProxyClientError
deriving instance Generic ProxyError
deriving instance Generic PublicGroupAccess
deriving instance Generic PublicGroupData
deriving instance Generic PublicGroupProfile
deriving instance Generic QueueStatus
deriving instance Generic RatchetSyncState
deriving instance Generic RCErrorType
deriving instance Generic RcvConnEvent
deriving instance Generic RcvDirectEvent
deriving instance Generic RcvFileDescr
deriving instance Generic RcvFileStatus
deriving instance Generic RcvFileTransfer
deriving instance Generic RcvGroupEvent
deriving instance Generic RcvMsgError
deriving instance Generic RelayCapabilities
deriving instance Generic RelayConnectionResult
deriving instance Generic RelayProfile
deriving instance Generic RelayStatus
deriving instance Generic RemoteCtrlInfo
deriving instance Generic RemoteCtrlSessionState
deriving instance Generic RemoteCtrlStopReason
deriving instance Generic ReportReason
deriving instance Generic SecurityCode
deriving instance Generic SegmentRange
deriving instance Generic (ServerOperator' 'DBStored)
deriving instance Generic ServerRoles
deriving instance Generic ServerRolesOverride
deriving instance Generic SimplexDomain
deriving instance Generic SimplexDomainClaim
deriving instance Generic SimplexDomainError
deriving instance Generic SimplexDomainProof
deriving instance Generic SimplexLinkType
deriving instance Generic SimplexNameInfo
deriving instance Generic SimplexNameType
deriving instance Generic SimplexTLD
deriving instance Generic SMPAgentError
deriving instance Generic SMPProxyFallback
deriving instance Generic SMPProxyMode
deriving instance Generic SMPWebPortServers
deriving instance Generic SndCIStatusProgress
deriving instance Generic SndConnEvent
deriving instance Generic SndError
deriving instance Generic SndFileTransfer
deriving instance Generic SndGroupEvent
deriving instance Generic SocksMode
deriving instance Generic SrvError
deriving instance Generic StoreError
deriving instance Generic StoreServiceErrorCode
deriving instance Generic SubscriptionStatus
deriving instance Generic SupportGroupPreference
deriving instance Generic SwitchPhase
deriving instance Generic TableAlign
deriving instance Generic TimedMessagesGroupPreference
deriving instance Generic TimedMessagesPreference
deriving instance Generic TransportError
deriving instance Generic TransportSessionMode
deriving instance Generic UIColorMode
deriving instance Generic UIColors
deriving instance Generic UIThemeEntityOverride
deriving instance Generic UIThemeEntityOverrides
deriving instance Generic UnknownCurrency
deriving instance Generic UpdatedMessage
deriving instance Generic User
deriving instance Generic (UserChatRelay' 'DBStored)
deriving instance Generic UserContact
deriving instance Generic UserContactLink
deriving instance Generic UserContactRequest
deriving instance Generic UserInfo
deriving instance Generic UserOperatorServers
deriving instance Generic UserProfileUpdateSummary
deriving instance Generic UserPwdHash
deriving instance Generic (UserServer' 'DBStored p)
deriving instance Generic XFTPErrorType
deriving instance Generic XFTPRcvFile
deriving instance Generic XFTPSndFile

-- deriving instance Generic DatabaseError
deriving instance Generic ChatItemInfo
deriving instance Generic ChatItemVersion
deriving instance Generic ChatListQuery
-- deriving instance Generic ChatName
deriving instance Generic ChatPagination
deriving instance Generic ConnectionStats
-- deriving instance Generic Group
deriving instance Generic GroupSndStatus
deriving instance Generic MemberDeliveryStatus
-- deriving instance Generic MemberReaction
deriving instance Generic MsgContentTag
deriving instance Generic NavigationInfo
deriving instance Generic PaginationByTime
deriving instance Generic RcvQueueInfo
deriving instance Generic RcvSwitchStatus
-- deriving instance Generic SendRef
deriving instance Generic SndQueueInfo
deriving instance Generic SndSwitchStatus
