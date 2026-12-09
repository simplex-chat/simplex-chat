{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilyDependencies #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# OPTIONS_GHC -fno-warn-ambiguous-fields #-}

{-# HLINT ignore "Use newtype instead of data" #-}

module Simplex.Chat.Types.Preferences where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON (..), Object, ToJSON (..), Value (..), decodeStrictText)
import qualified Data.Aeson.Encoding as JE
import qualified Data.Aeson.KeyMap as JM
import qualified Data.Aeson.TH as J
import qualified Data.Aeson.Types as JT
import qualified Data.Attoparsec.ByteString.Char8 as A
import qualified Data.ByteString.Char8 as B
import Data.Maybe (fromMaybe, isJust)
import Data.Scientific (base10Exponent)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Records.Compat
import Simplex.Chat.Options.DB (FromField (..), ToField (..))
import Simplex.Chat.Types.Shared
import Simplex.Messaging.Agent.Store.DB (blobFieldDecoder, fromTextField_)
import Simplex.Messaging.Encoding.String
import Simplex.Messaging.Parsers (defaultJSON, dropPrefix, enumJSON, sumTypeJSON, taggedObjectJSON)
import Simplex.Messaging.Util (encodeJSON, safeDecodeUtf8, (<$?>))

data ChatFeature
  = CFTimedMessages
  | CFFullDelete
  | CFReactions
  | CFVoice
  | CFFiles
  | CFCalls
  | CFSessions
  deriving (Show)

data SChatFeature (f :: ChatFeature) where
  SCFTimedMessages :: SChatFeature 'CFTimedMessages
  SCFFullDelete :: SChatFeature 'CFFullDelete
  SCFReactions :: SChatFeature 'CFReactions
  SCFVoice :: SChatFeature 'CFVoice
  SCFFiles :: SChatFeature 'CFFiles
  SCFCalls :: SChatFeature 'CFCalls
  SCFSessions :: SChatFeature 'CFSessions

deriving instance Show (SChatFeature f)

data AChatFeature = forall f. FeatureI f => ACF (SChatFeature f)

deriving instance Show AChatFeature

chatFeatureNameText :: ChatFeature -> Text
chatFeatureNameText = \case
  CFTimedMessages -> "Disappearing messages"
  CFFullDelete -> "Full deletion"
  CFReactions -> "Message reactions"
  CFVoice -> "Voice messages"
  CFFiles -> "Files and media"
  CFCalls -> "Audio/video calls"
  CFSessions -> "Chat sessions"

chatFeatureNameText' :: SChatFeature f -> Text
chatFeatureNameText' = chatFeatureNameText . chatFeature

allChatFeatures :: [AChatFeature]
allChatFeatures =
  [ ACF SCFTimedMessages,
    ACF SCFFullDelete,
    ACF SCFReactions,
    ACF SCFVoice,
    -- ACF SCFFiles, -- not showing in the UI
    ACF SCFCalls
    -- ACF SCFSessions -- not showing in the UI
  ]

chatPrefSel :: SChatFeature f -> Preferences -> Maybe (FeaturePreference f)
chatPrefSel f Preferences {timedMessages, fullDelete, reactions, voice, files, calls, sessions} = case f of
  SCFTimedMessages -> timedMessages
  SCFFullDelete -> fullDelete
  SCFReactions -> reactions
  SCFVoice -> voice
  SCFFiles -> files
  SCFCalls -> calls
  SCFSessions -> sessions

chatFeature :: SChatFeature f -> ChatFeature
chatFeature = \case
  SCFTimedMessages -> CFTimedMessages
  SCFFullDelete -> CFFullDelete
  SCFReactions -> CFReactions
  SCFVoice -> CFVoice
  SCFFiles -> CFFiles
  SCFCalls -> CFCalls
  SCFSessions -> CFSessions

class PreferenceI p where
  getPreference :: SChatFeature f -> p -> FeaturePreference f

instance PreferenceI Preferences where
  getPreference f prefs = fromMaybe (getPreference f defaultChatPrefs) (chatPrefSel f prefs)

instance PreferenceI (Maybe Preferences) where
  getPreference f prefs = fromMaybe (getPreference f defaultChatPrefs) (chatPrefSel f =<< prefs)

instance PreferenceI FullPreferences where
  getPreference f FullPreferences {timedMessages, fullDelete, reactions, voice, files, calls, sessions} = case f of
    SCFTimedMessages -> timedMessages
    SCFFullDelete -> fullDelete
    SCFReactions -> reactions
    SCFVoice -> voice
    SCFFiles -> files
    SCFCalls -> calls
    SCFSessions -> sessions
  {-# INLINE getPreference #-}

setPreference :: forall f. FeatureI f => SChatFeature f -> Maybe FeatureAllowed -> Maybe Preferences -> Preferences
setPreference f allow_ prefs_ = setPreference_ f pref $ fromMaybe emptyChatPrefs prefs_
  where
    pref = setAllow <$> allow_
    setAllow :: FeatureAllowed -> FeaturePreference f
    setAllow = setField @"allow" (getPreference f prefs_)

setPreference' :: SChatFeature f -> Maybe (FeaturePreference f) -> Maybe Preferences -> Preferences
setPreference' f pref_ prefs_ = setPreference_ f pref_ $ fromMaybe emptyChatPrefs prefs_

setPreference_ :: SChatFeature f -> Maybe (FeaturePreference f) -> Preferences -> Preferences
setPreference_ f pref_ prefs =
  case f of
    SCFTimedMessages -> prefs {timedMessages = pref_}
    SCFFullDelete -> prefs {fullDelete = pref_}
    SCFReactions -> prefs {reactions = pref_}
    SCFVoice -> prefs {voice = pref_}
    SCFFiles -> prefs {files = pref_}
    SCFCalls -> prefs {calls = pref_}
    SCFSessions -> prefs {sessions = pref_}

newtype NoJSON a = NoJSON {unNoJSON :: Maybe a}
  deriving (Eq, Show)

instance ToJSON (NoJSON a) where
  toJSON _ = Null
  toEncoding _ = JE.null_
  omitField _ = True

instance FromJSON (NoJSON a) where
  parseJSON _ = pure $ NoJSON Nothing
  omittedField = Just $ NoJSON Nothing

type PrefsJSON = NoJSON Object

keepPrefsJSON :: (ToJSON p, HasField "_json" p PrefsJSON) => Value -> p -> p
keepPrefsJSON v ps = setField @"_json" ps . NoJSON $ case v of
  Object o | v /= toJSON ps && all boundedJSON o -> Just o
  _ -> Nothing

boundedProperties :: Object -> Object
boundedProperties = JM.filter boundedJSON

boundedJSON :: Value -> Bool
boundedJSON = bounded maxJSONDepth
  where
    bounded depth = \case
      Object o -> depth > 0 && all (bounded $ depth - 1) o
      Array a -> depth > 0 && all (bounded $ depth - 1) a
      Number n -> base10Exponent n <= maxJSONExponent
      _ -> True

maxJSONDepth :: Int
maxJSONDepth = 32

maxJSONExponent :: Int
maxJSONExponent = 18

decodePrefs :: (Value -> JT.Parser p) -> Text -> Maybe p
decodePrefs prefsP t = JT.parseMaybe prefsP =<< decodeStrictText t

prefsFromRow_ :: (Value -> JT.Parser p) -> Maybe Text -> Maybe Text -> Maybe p
prefsFromRow_ prefsP encodedPrefs receivedPrefs = (decode =<< receivedPrefs) <|> (decode =<< encodedPrefs)
  where
    decode = decodePrefs prefsP

prefsToRow :: HasField "_json" p PrefsJSON => Maybe p -> (Maybe p, Maybe Text)
prefsToRow ps = (ps, encodeJSON . Object <$> (unNoJSON . getField @"_json" =<< ps))

-- collection of optional chat preferences for the user and the contact
data Preferences = Preferences
  { timedMessages :: Maybe TimedMessagesPreference,
    fullDelete :: Maybe FullDeletePreference,
    reactions :: Maybe ReactionsPreference,
    voice :: Maybe VoicePreference,
    files :: Maybe FilesPreference,
    calls :: Maybe CallsPreference,
    sessions :: Maybe SessionsPreference,
    commands :: Maybe [ChatBotCommand],
    _json :: PrefsJSON
  }
  deriving (Eq, Show)

class HasCommands p where commands_ :: p -> Maybe [ChatBotCommand]

instance HasCommands Preferences where commands_ Preferences {commands} = commands

instance HasField "_json" Preferences PrefsJSON where
  hasField p@Preferences {_json} = (\j -> p {_json = j}, _json)

data GroupFeature
  = GFTimedMessages
  | GFDirectMessages
  | GFFullDelete
  | GFReactions
  | GFVoice
  | GFFiles
  | GFSimplexLinks
  | GFReports
  | GFHistory
  | GFSupport
  | GFSessions
  | GFComments
  | GFSignMessages
  | GFMsgPriority
  | GFEditing
  deriving (Show)

data SGroupFeature (f :: GroupFeature) where
  SGFTimedMessages :: SGroupFeature 'GFTimedMessages
  SGFDirectMessages :: SGroupFeature 'GFDirectMessages
  SGFFullDelete :: SGroupFeature 'GFFullDelete
  SGFReactions :: SGroupFeature 'GFReactions
  SGFVoice :: SGroupFeature 'GFVoice
  SGFFiles :: SGroupFeature 'GFFiles
  SGFSimplexLinks :: SGroupFeature 'GFSimplexLinks
  SGFReports :: SGroupFeature 'GFReports
  SGFHistory :: SGroupFeature 'GFHistory
  SGFSupport :: SGroupFeature 'GFSupport
  SGFSessions :: SGroupFeature 'GFSessions
  SGFComments :: SGroupFeature 'GFComments
  SGFSignMessages :: SGroupFeature 'GFSignMessages
  SGFMsgPriority :: SGroupFeature 'GFMsgPriority
  SGFEditing :: SGroupFeature 'GFEditing

deriving instance Show (SGroupFeature f)

data AGroupFeature = forall f. GroupFeatureI f => AGF (SGroupFeature f)

data AGroupFeatureNoRole = forall f. GroupFeatureNoRoleI f => AGFNR (SGroupFeature f)

data AGroupFeatureRole = forall f. GroupFeatureRoleI f => AGFR (SGroupFeature f)

deriving instance Show AGroupFeature

deriving instance Show AGroupFeatureNoRole

deriving instance Show AGroupFeatureRole

groupFeatureNameText :: GroupFeature -> Text
groupFeatureNameText = \case
  GFTimedMessages -> "Disappearing messages"
  GFDirectMessages -> "Direct messages"
  GFFullDelete -> "Full deletion"
  GFReactions -> "Message reactions"
  GFVoice -> "Voice messages"
  GFFiles -> "Files and media"
  GFSimplexLinks -> "SimpleX links"
  GFReports -> "Member reports"
  GFHistory -> "Recent history"
  GFSupport -> "Chat with admins"
  GFSessions -> "Chat sessions"
  GFComments -> "Comments"
  GFSignMessages -> "Sign messages"
  GFMsgPriority -> "Message priority"
  GFEditing -> "Message editing"

groupFeatureNameText' :: SGroupFeature f -> Text
groupFeatureNameText' = groupFeatureNameText . toGroupFeature

groupFeatureAllowed' :: GroupFeatureNoRoleI f => SGroupFeature f -> FullGroupPreferences -> Bool
groupFeatureAllowed' feature prefs =
  getField @"enable" (getGroupPreference feature prefs) == FEOn

groupFeatureMemberAllowed' :: GroupFeatureRoleI f => SGroupFeature f -> GroupMemberRole -> FullGroupPreferences -> Bool
groupFeatureMemberAllowed' feature role prefs =
  let pref = getGroupPreference feature prefs
   in getField @"enable" pref == FEOn && maybe True (role >=) (getField @"role" pref)

-- Sessions and comments are channel-only features not shown in any client yet,
-- so they are omitted from generated feature items entirely.
allGroupFeatures :: [AGroupFeature]
allGroupFeatures =
  [ AGF SGFTimedMessages,
    AGF SGFDirectMessages,
    AGF SGFFullDelete,
    AGF SGFReactions,
    AGF SGFVoice,
    AGF SGFFiles,
    AGF SGFSimplexLinks,
    AGF SGFReports,
    AGF SGFHistory,
    AGF SGFSupport,
    AGF SGFSignMessages
  ]

-- Channels (public groups) show a subset of group features. Direct messages, voice,
-- files, SimpleX links and member reports are group-only and excluded in channels.
channelGroupFeatures :: [AGroupFeature]
channelGroupFeatures = filter (\(AGF f) -> groupFeatureInChannel (toGroupFeature f)) allGroupFeatures

groupFeatureInChannel :: GroupFeature -> Bool
groupFeatureInChannel = \case
  GFTimedMessages -> True
  GFDirectMessages -> False
  GFFullDelete -> True
  GFReactions -> True
  GFVoice -> False
  GFFiles -> False
  GFSimplexLinks -> False
  GFReports -> False
  GFHistory -> True
  GFSupport -> True
  GFSessions -> False
  GFComments -> False
  GFSignMessages -> True
  GFMsgPriority -> True
  GFEditing -> True

-- Regular groups show a subset of group features. Signing is channel-only for now
-- (keys are not shared between members in regular groups), so it is excluded.
regularGroupFeatures :: [AGroupFeature]
regularGroupFeatures = filter (\(AGF f) -> groupFeatureInRegularGroup (toGroupFeature f)) allGroupFeatures

groupFeatureInRegularGroup :: GroupFeature -> Bool
groupFeatureInRegularGroup = \case
  GFTimedMessages -> True
  GFDirectMessages -> True
  GFFullDelete -> True
  GFReactions -> True
  GFVoice -> True
  GFFiles -> True
  GFSimplexLinks -> True
  GFReports -> True
  GFHistory -> True
  GFSupport -> True
  GFSessions -> False
  GFComments -> False
  GFSignMessages -> False
  GFMsgPriority -> True
  GFEditing -> True

groupPrefSel :: SGroupFeature f -> GroupPreferences -> Maybe (GroupFeaturePreference f)
groupPrefSel f GroupPreferences {timedMessages, directMessages, fullDelete, reactions, voice, files, simplexLinks, reports, history, support, sessions, comments, signMessages, msgPriority, editing} = case f of
  SGFTimedMessages -> timedMessages
  SGFDirectMessages -> directMessages
  SGFFullDelete -> fullDelete
  SGFReactions -> reactions
  SGFVoice -> voice
  SGFFiles -> files
  SGFSimplexLinks -> simplexLinks
  SGFReports -> reports
  SGFHistory -> history
  SGFSupport -> support
  SGFSessions -> sessions
  SGFComments -> comments
  SGFSignMessages -> signMessages
  SGFMsgPriority -> msgPriority
  SGFEditing -> editing

toGroupFeature :: SGroupFeature f -> GroupFeature
toGroupFeature = \case
  SGFTimedMessages -> GFTimedMessages
  SGFDirectMessages -> GFDirectMessages
  SGFFullDelete -> GFFullDelete
  SGFReactions -> GFReactions
  SGFVoice -> GFVoice
  SGFFiles -> GFFiles
  SGFSimplexLinks -> GFSimplexLinks
  SGFReports -> GFReports
  SGFHistory -> GFHistory
  SGFSupport -> GFSupport
  SGFSessions -> GFSessions
  SGFComments -> GFComments
  SGFSignMessages -> GFSignMessages
  SGFMsgPriority -> GFMsgPriority
  SGFEditing -> GFEditing

class GroupPreferenceI p where
  getGroupPreference :: SGroupFeature f -> p -> GroupFeaturePreference f

instance GroupPreferenceI GroupPreferences where
  getGroupPreference pt prefs = fromMaybe (getGroupPreference pt defaultGroupPrefs) (groupPrefSel pt prefs)

instance GroupPreferenceI (Maybe GroupPreferences) where
  getGroupPreference pt prefs = fromMaybe (getGroupPreference pt defaultGroupPrefs) (groupPrefSel pt =<< prefs)

instance GroupPreferenceI FullGroupPreferences where
  getGroupPreference f FullGroupPreferences {timedMessages, directMessages, fullDelete, reactions, voice, files, simplexLinks, reports, history, support, sessions, comments, signMessages, msgPriority, editing} = case f of
    SGFTimedMessages -> timedMessages
    SGFDirectMessages -> directMessages
    SGFFullDelete -> fullDelete
    SGFReactions -> reactions
    SGFVoice -> voice
    SGFFiles -> files
    SGFSimplexLinks -> simplexLinks
    SGFReports -> reports
    SGFHistory -> history
    SGFSupport -> support
    SGFSessions -> sessions
    SGFComments -> comments
    SGFSignMessages -> signMessages
    SGFMsgPriority -> msgPriority
    SGFEditing -> editing
  {-# INLINE getGroupPreference #-}

-- collection of optional group preferences
data GroupPreferences = GroupPreferences
  { timedMessages :: Maybe TimedMessagesGroupPreference,
    directMessages :: Maybe DirectMessagesGroupPreference,
    fullDelete :: Maybe FullDeleteGroupPreference,
    reactions :: Maybe ReactionsGroupPreference,
    voice :: Maybe VoiceGroupPreference,
    files :: Maybe FilesGroupPreference,
    simplexLinks :: Maybe SimplexLinksGroupPreference,
    reports :: Maybe ReportsGroupPreference,
    history :: Maybe HistoryGroupPreference,
    support :: Maybe SupportGroupPreference,
    sessions :: Maybe SessionsGroupPreference,
    comments :: Maybe CommentsGroupPreference,
    signMessages :: Maybe SignMessagesGroupPreference,
    msgPriority :: Maybe MsgPriorityGroupPreference,
    editing :: Maybe EditingGroupPreference,
    commands :: Maybe [ChatBotCommand],
    _json :: PrefsJSON
  }
  deriving (Eq, Show)

instance HasCommands GroupPreferences where commands_ GroupPreferences {commands} = commands

instance HasField "_json" GroupPreferences PrefsJSON where
  hasField p@GroupPreferences {_json} = (\j -> p {_json = j}, _json)

data ChatBotCommand
  = CBCCommand
      { keyword :: Text, -- "order"
        label :: Text, -- Information about order
        params :: Maybe Text -- "<order number>", command is sent on selection if params is absent
      }
  | CBCMenu
      { label :: Text, -- Orders
        commands :: [ChatBotCommand]
      }
  deriving (Eq, Show)

limitMenuDepth :: Int -> ChatBotCommand -> ChatBotCommand
limitMenuDepth depth = \case
  CBCMenu {label, commands}
    | depth > 1 -> CBCMenu {label, commands = map (limitMenuDepth $ depth - 1) commands}
    | otherwise -> CBCMenu {label, commands = [c | c@CBCCommand {} <- commands]}
  cmd -> cmd

maxMenuDepth :: Int
maxMenuDepth = 8

setGroupPreference :: forall f. GroupFeatureNoRoleI f => SGroupFeature f -> GroupFeatureEnabled -> Maybe GroupPreferences -> GroupPreferences
setGroupPreference f enable prefs_ = setGroupPreference_ f pref prefs
  where
    prefs = mergeGroupPreferences prefs_
    pref :: GroupFeaturePreference f
    pref = setField @"enable" (getGroupPreference f prefs) enable

setGroupPreferenceRole :: forall f. GroupFeatureRoleI f => SGroupFeature f -> GroupFeatureEnabled -> Maybe GroupMemberRole -> Maybe GroupPreferences -> GroupPreferences
setGroupPreferenceRole f enable role prefs_ = setGroupPreference_ f pref prefs
  where
    prefs = mergeGroupPreferences prefs_
    pref :: GroupFeaturePreference f
    pref = setField @"role" (setField @"enable" (getGroupPreference f prefs) enable) role

setGroupPreference' :: SGroupFeature f -> GroupFeaturePreference f -> Maybe GroupPreferences -> GroupPreferences
setGroupPreference' f pref prefs_ = setGroupPreference_ f pref prefs
  where
    prefs = mergeGroupPreferences prefs_

setGroupPreference_ :: SGroupFeature f -> GroupFeaturePreference f -> FullGroupPreferences -> GroupPreferences
setGroupPreference_ f pref prefs =
  toGroupPreferences $ case f of
    SGFTimedMessages -> prefs {timedMessages = pref}
    SGFDirectMessages -> prefs {directMessages = pref}
    SGFFullDelete -> prefs {fullDelete = pref}
    SGFReactions -> prefs {reactions = pref}
    SGFVoice -> prefs {voice = pref}
    SGFFiles -> prefs {files = pref}
    SGFSimplexLinks -> prefs {simplexLinks = pref}
    SGFReports -> prefs {reports = pref}
    SGFHistory -> prefs {history = pref}
    SGFSupport -> prefs {support = pref}
    SGFSessions -> prefs {sessions = pref}
    SGFComments -> prefs {comments = pref}
    SGFSignMessages -> prefs {signMessages = pref}
    SGFMsgPriority -> prefs {msgPriority = pref}
    SGFEditing -> prefs {editing = pref}

keepHiddenGroupPrefs :: Maybe GroupPreferences -> GroupPreferences -> GroupPreferences
keepHiddenGroupPrefs prefs_ prefs@GroupPreferences {sessions, comments, editing}
  | prefs' == prefs = prefs
  -- the received JSON no longer matches the preferences
  | otherwise = setField @"_json" prefs' (NoJSON Nothing)
  where
    prefs' = (prefs :: GroupPreferences) {sessions = sessions <|> keep SGFSessions, comments = comments <|> keep SGFComments, editing = editing <|> keep SGFEditing}
    keep :: SGroupFeature f -> Maybe (GroupFeaturePreference f)
    keep f = groupPrefSel f =<< prefs_

setGroupTimedMessagesPreference :: TimedMessagesGroupPreference -> Maybe GroupPreferences -> GroupPreferences
setGroupTimedMessagesPreference pref prefs_ =
  toGroupPreferences $ prefs {timedMessages = pref}
  where
    prefs = mergeGroupPreferences prefs_

-- full collection of chat preferences defined in the app - it is used to ensure we include all preferences and to simplify processing
-- if some of the preferences are not defined in Preferences, defaults from defaultChatPrefs are used here.
data FullPreferences = FullPreferences
  { timedMessages :: TimedMessagesPreference,
    fullDelete :: FullDeletePreference,
    reactions :: ReactionsPreference,
    voice :: VoicePreference,
    files :: FilesPreference,
    calls :: CallsPreference,
    sessions :: SessionsPreference,
    commands :: ListDef ChatBotCommand
  }
  deriving (Eq, Show)

newtype ListDef a = ListDef [a]
  deriving (Eq, Show)
  deriving newtype (ToJSON)

instance FromJSON a => FromJSON (ListDef a) where
  parseJSON v = ListDef <$> parseJSON v
  omittedField = Just (ListDef [])

-- full collection of group preferences defined in the app - it is used to ensure we include all preferences and to simplify processing
-- if some of the preferences are not defined in GroupPreferences, defaults from defaultGroupPrefs are used here.
data FullGroupPreferences = FullGroupPreferences
  { timedMessages :: TimedMessagesGroupPreference,
    directMessages :: DirectMessagesGroupPreference,
    fullDelete :: FullDeleteGroupPreference,
    reactions :: ReactionsGroupPreference,
    voice :: VoiceGroupPreference,
    files :: FilesGroupPreference,
    simplexLinks :: SimplexLinksGroupPreference,
    reports :: ReportsGroupPreference,
    history :: HistoryGroupPreference,
    support :: SupportGroupPreference,
    sessions :: SessionsGroupPreference,
    comments :: CommentsGroupPreference,
    signMessages :: SignMessagesGroupPreference,
    msgPriority :: MsgPriorityGroupPreference,
    editing :: EditingGroupPreference,
    commands :: ListDef ChatBotCommand
  }
  deriving (Eq, Show)

-- merged preferences of user for a given contact - they differentiate between specific preferences for the contact and global user preferences
data ContactUserPreferences = ContactUserPreferences
  { timedMessages :: ContactUserPreference TimedMessagesPreference,
    fullDelete :: ContactUserPreference FullDeletePreference,
    reactions :: ContactUserPreference ReactionsPreference,
    voice :: ContactUserPreference VoicePreference,
    files :: ContactUserPreference FilesPreference,
    calls :: ContactUserPreference CallsPreference,
    sessions :: ContactUserPreference SessionsPreference,
    commands :: Maybe [ChatBotCommand]
  }
  deriving (Eq, Show)

data ContactUserPreference p = ContactUserPreference
  { enabled :: PrefEnabled,
    userPreference :: ContactUserPref p,
    contactPreference :: p
  }
  deriving (Eq, Show)

data ContactUserPref p = CUPContact {preference :: p} | CUPUser {preference :: p}
  deriving (Eq, Show)

toChatPrefs :: FullPreferences -> Preferences
toChatPrefs FullPreferences {timedMessages, fullDelete, reactions, voice, files, calls, sessions, commands = ListDef cmds} =
  Preferences
    { timedMessages = Just timedMessages,
      fullDelete = Just fullDelete,
      reactions = Just reactions,
      voice = Just voice,
      files = Just files,
      calls = Just calls,
      sessions = Just sessions,
      commands = Just cmds,
      _json = NoJSON Nothing
    }

defaultChatPrefs :: FullPreferences
defaultChatPrefs =
  FullPreferences
    { timedMessages = TimedMessagesPreference {allow = FAYes, ttl = Nothing},
      fullDelete = FullDeletePreference {allow = FANo},
      reactions = ReactionsPreference {allow = FAYes},
      voice = VoicePreference {allow = FAYes},
      files = FilesPreference {allow = FAAlways},
      calls = CallsPreference {allow = FAYes},
      sessions = SessionsPreference {allow = FANo},
      commands = ListDef []
    }

emptyChatPrefs :: Preferences
emptyChatPrefs = Preferences Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing (NoJSON Nothing)

defaultGroupPrefs :: FullGroupPreferences
defaultGroupPrefs =
  FullGroupPreferences
    { timedMessages = TimedMessagesGroupPreference {enable = FEOff, ttl = Just 86400},
      directMessages = DirectMessagesGroupPreference {enable = FEOff, role = Nothing},
      fullDelete = FullDeleteGroupPreference {enable = FEOff, role = Nothing},
      reactions = ReactionsGroupPreference {enable = FEOn},
      voice = VoiceGroupPreference {enable = FEOn, role = Nothing},
      files = FilesGroupPreference {enable = FEOn, role = Nothing},
      simplexLinks = SimplexLinksGroupPreference {enable = FEOn, role = Nothing},
      reports = ReportsGroupPreference {enable = FEOn},
      history = HistoryGroupPreference {enable = FEOff},
      support = SupportGroupPreference {enable = FEOn},
      sessions = SessionsGroupPreference {enable = FEOff, role = Nothing},
      comments = CommentsGroupPreference {enable = FEOff, duration = Nothing},
      signMessages = SignMessagesGroupPreference {enable = FEOff},
      msgPriority = MsgPriorityGroupPreference {enable = FEOn, role = Just GRAdmin},
      editing = EditingGroupPreference {enable = FEOff, role = Nothing, duration = Nothing},
      commands = ListDef []
    }

emptyGroupPrefs :: GroupPreferences
emptyGroupPrefs = GroupPreferences Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing (NoJSON Nothing)

businessGroupPrefs :: Preferences -> GroupPreferences
businessGroupPrefs Preferences {timedMessages, fullDelete, reactions, voice, files, sessions, commands} =
  defaultBusinessGroupPrefs
    { timedMessages = Just TimedMessagesGroupPreference {enable = maybe FEOff enableFeature timedMessages, ttl = maybe Nothing prefParam timedMessages},
      fullDelete = Just FullDeleteGroupPreference {enable = maybe FEOff enableFeature fullDelete, role = Nothing},
      reactions = Just ReactionsGroupPreference {enable = maybe FEOn enableFeature reactions},
      voice = Just VoiceGroupPreference {enable = maybe FEOff enableFeature voice, role = Nothing},
      files = Just FilesGroupPreference {enable = maybe FEOn enableFeature files, role = Nothing},
      sessions = Just SessionsGroupPreference {enable = maybe FEOff enableFeature sessions, role = Nothing},
      commands
    }
  where
    enableFeature :: FeatureI f => FeaturePreference f -> GroupFeatureEnabled
    enableFeature p = case getField @"allow" p of
      FANo -> FEOff
      _ -> FEOn

defaultBusinessGroupPrefs :: GroupPreferences
defaultBusinessGroupPrefs =
  GroupPreferences
    { timedMessages = Just $ TimedMessagesGroupPreference FEOff Nothing,
      directMessages = Just $ DirectMessagesGroupPreference FEOff Nothing,
      fullDelete = Just $ FullDeleteGroupPreference FEOn (Just GRModerator),
      reactions = Just $ ReactionsGroupPreference FEOn,
      voice = Just $ VoiceGroupPreference FEOff Nothing,
      files = Just $ FilesGroupPreference FEOn Nothing,
      simplexLinks = Just $ SimplexLinksGroupPreference FEOn Nothing,
      reports = Just $ ReportsGroupPreference FEOff,
      history = Just $ HistoryGroupPreference FEOn,
      support = Just $ SupportGroupPreference FEOn,
      sessions = Just $ SessionsGroupPreference FEOn Nothing,
      comments = Just $ CommentsGroupPreference FEOff Nothing,
      signMessages = Just $ SignMessagesGroupPreference FEOff,
      msgPriority = Nothing,
      editing = Nothing,
      commands = Nothing,
      _json = NoJSON Nothing
    }

data TimedMessagesPreference = TimedMessagesPreference
  { allow :: FeatureAllowed,
    ttl :: Maybe Int
  }
  deriving (Eq, Show)

data FullDeletePreference = FullDeletePreference {allow :: FeatureAllowed}
  deriving (Eq, Show)

data ReactionsPreference = ReactionsPreference {allow :: FeatureAllowed}
  deriving (Eq, Show)

data VoicePreference = VoicePreference {allow :: FeatureAllowed}
  deriving (Eq, Show)

data FilesPreference = FilesPreference {allow :: FeatureAllowed}
  deriving (Eq, Show)

data CallsPreference = CallsPreference {allow :: FeatureAllowed}
  deriving (Eq, Show)

data SessionsPreference = SessionsPreference {allow :: FeatureAllowed}
  deriving (Eq, Show)

class (Eq (FeaturePreference f), HasField "allow" (FeaturePreference f) FeatureAllowed) => FeatureI f where
  type FeaturePreference (f :: ChatFeature) = p | p -> f
  sFeature :: SChatFeature f
  prefParam :: FeaturePreference f -> Maybe Int

instance HasField "allow" TimedMessagesPreference FeatureAllowed where
  hasField p@TimedMessagesPreference {allow} = (\a -> p {allow = a}, allow)

instance HasField "allow" FullDeletePreference FeatureAllowed where
  hasField p@FullDeletePreference {allow} = (\a -> p {allow = a}, allow)

instance HasField "allow" ReactionsPreference FeatureAllowed where
  hasField p@ReactionsPreference {allow} = (\a -> p {allow = a}, allow)

instance HasField "allow" VoicePreference FeatureAllowed where
  hasField p@VoicePreference {allow} = (\a -> p {allow = a}, allow)

instance HasField "allow" FilesPreference FeatureAllowed where
  hasField p@FilesPreference {allow} = (\a -> p {allow = a}, allow)

instance HasField "allow" CallsPreference FeatureAllowed where
  hasField p@CallsPreference {allow} = (\a -> p {allow = a}, allow)

instance HasField "allow" SessionsPreference FeatureAllowed where
  hasField p@SessionsPreference {allow} = (\a -> p {allow = a}, allow)

instance FeatureI 'CFTimedMessages where
  type FeaturePreference 'CFTimedMessages = TimedMessagesPreference
  sFeature = SCFTimedMessages
  prefParam TimedMessagesPreference {ttl} = ttl

instance FeatureI 'CFFullDelete where
  type FeaturePreference 'CFFullDelete = FullDeletePreference
  sFeature = SCFFullDelete
  prefParam _ = Nothing

instance FeatureI 'CFReactions where
  type FeaturePreference 'CFReactions = ReactionsPreference
  sFeature = SCFReactions
  prefParam _ = Nothing

instance FeatureI 'CFVoice where
  type FeaturePreference 'CFVoice = VoicePreference
  sFeature = SCFVoice
  prefParam _ = Nothing

instance FeatureI 'CFFiles where
  type FeaturePreference 'CFFiles = FilesPreference
  sFeature = SCFFiles
  prefParam _ = Nothing

instance FeatureI 'CFCalls where
  type FeaturePreference 'CFCalls = CallsPreference
  sFeature = SCFCalls
  prefParam _ = Nothing

instance FeatureI 'CFSessions where
  type FeaturePreference 'CFSessions = SessionsPreference
  sFeature = SCFSessions
  prefParam _ = Nothing

data GroupPreference = GroupPreference
  {enable :: GroupFeatureEnabled}
  deriving (Eq, Show)

data TimedMessagesGroupPreference = TimedMessagesGroupPreference
  { enable :: GroupFeatureEnabled,
    ttl :: Maybe Int
  }
  deriving (Eq, Show)

data DirectMessagesGroupPreference = DirectMessagesGroupPreference
  {enable :: GroupFeatureEnabled, role :: Maybe GroupMemberRole}
  deriving (Eq, Show)

data FullDeleteGroupPreference = FullDeleteGroupPreference
  {enable :: GroupFeatureEnabled, role :: Maybe GroupMemberRole}
  deriving (Eq, Show)

data ReactionsGroupPreference = ReactionsGroupPreference
  {enable :: GroupFeatureEnabled}
  deriving (Eq, Show)

data VoiceGroupPreference = VoiceGroupPreference
  {enable :: GroupFeatureEnabled, role :: Maybe GroupMemberRole}
  deriving (Eq, Show)

data FilesGroupPreference = FilesGroupPreference
  {enable :: GroupFeatureEnabled, role :: Maybe GroupMemberRole}
  deriving (Eq, Show)

data SimplexLinksGroupPreference = SimplexLinksGroupPreference
  {enable :: GroupFeatureEnabled, role :: Maybe GroupMemberRole}
  deriving (Eq, Show)

data ReportsGroupPreference = ReportsGroupPreference
  {enable :: GroupFeatureEnabled}
  deriving (Eq, Show)

data SignMessagesGroupPreference = SignMessagesGroupPreference
  {enable :: GroupFeatureEnabled}
  deriving (Eq, Show)

data HistoryGroupPreference = HistoryGroupPreference
  {enable :: GroupFeatureEnabled}
  deriving (Eq, Show)

data SupportGroupPreference = SupportGroupPreference
  {enable :: GroupFeatureEnabled}
  deriving (Eq, Show)

data SessionsGroupPreference = SessionsGroupPreference
  {enable :: GroupFeatureEnabled, role :: Maybe GroupMemberRole}
  deriving (Eq, Show)

data MsgPriorityGroupPreference = MsgPriorityGroupPreference
  {enable :: GroupFeatureEnabled, role :: Maybe GroupMemberRole}
  deriving (Eq, Show)

-- Message editing and deletion. `duration` is time in seconds from the message time within which members can edit
-- and delete their messages; `Nothing` or a value below 1 means 86400, as when the preference is absent.
-- With `enable` on, members with `role` or above (any member when `role` is `Nothing`) edit and delete without a time limit.
data EditingGroupPreference = EditingGroupPreference
  {enable :: GroupFeatureEnabled, role :: Maybe GroupMemberRole, duration :: Maybe Int}
  deriving (Eq, Show)

-- Channel comments. ``duration` is time in seconds since post creation
-- after which a channel post stops accepting new comments; `Nothing` means accept comments indefinitely.
data CommentsGroupPreference = CommentsGroupPreference
  { enable :: GroupFeatureEnabled,
    duration :: Maybe Int
  }
  deriving (Eq, Show)

class (Eq (GroupFeaturePreference f), HasField "enable" (GroupFeaturePreference f) GroupFeatureEnabled) => GroupFeatureI f where
  type GroupFeaturePreference (f :: GroupFeature) = p | p -> f
  sGroupFeature :: SGroupFeature f
  groupPrefParam :: GroupFeaturePreference f -> Maybe Int
  groupPrefRole :: GroupFeaturePreference f -> Maybe GroupMemberRole

class GroupFeatureI f => GroupFeatureNoRoleI f

class (GroupFeatureI f, HasField "role" (GroupFeaturePreference f) (Maybe GroupMemberRole)) => GroupFeatureRoleI f

instance HasField "enable" GroupPreference GroupFeatureEnabled where
  hasField p@GroupPreference {enable} = (\e -> p {enable = e}, enable)

instance HasField "enable" TimedMessagesGroupPreference GroupFeatureEnabled where
  hasField p@TimedMessagesGroupPreference {enable} = (\e -> p {enable = e}, enable)

instance HasField "enable" DirectMessagesGroupPreference GroupFeatureEnabled where
  hasField p@DirectMessagesGroupPreference {enable} = (\e -> p {enable = e}, enable)

instance HasField "enable" ReactionsGroupPreference GroupFeatureEnabled where
  hasField p@ReactionsGroupPreference {enable} = (\e -> p {enable = e}, enable)

instance HasField "enable" FullDeleteGroupPreference GroupFeatureEnabled where
  hasField p@FullDeleteGroupPreference {enable} = (\e -> p {enable = e}, enable)

instance HasField "enable" VoiceGroupPreference GroupFeatureEnabled where
  hasField p@VoiceGroupPreference {enable} = (\e -> p {enable = e}, enable)

instance HasField "enable" FilesGroupPreference GroupFeatureEnabled where
  hasField p@FilesGroupPreference {enable} = (\e -> p {enable = e}, enable)

instance HasField "enable" SimplexLinksGroupPreference GroupFeatureEnabled where
  hasField p@SimplexLinksGroupPreference {enable} = (\e -> p {enable = e}, enable)

instance HasField "enable" ReportsGroupPreference GroupFeatureEnabled where
  hasField p@ReportsGroupPreference {enable} = (\e -> p {enable = e}, enable)

instance HasField "enable" SignMessagesGroupPreference GroupFeatureEnabled where
  hasField p@SignMessagesGroupPreference {enable} = (\e -> p {enable = e}, enable)

instance HasField "enable" HistoryGroupPreference GroupFeatureEnabled where
  hasField p@HistoryGroupPreference {enable} = (\e -> p {enable = e}, enable)

instance HasField "enable" SupportGroupPreference GroupFeatureEnabled where
  hasField p@SupportGroupPreference {enable} = (\e -> p {enable = e}, enable)

instance HasField "enable" SessionsGroupPreference GroupFeatureEnabled where
  hasField p@SessionsGroupPreference {enable} = (\e -> p {enable = e}, enable)

instance HasField "enable" CommentsGroupPreference GroupFeatureEnabled where
  hasField p@CommentsGroupPreference {enable} = (\e -> p {enable = e}, enable)

instance HasField "enable" MsgPriorityGroupPreference GroupFeatureEnabled where
  hasField p@MsgPriorityGroupPreference {enable} = (\e -> p {enable = e}, enable)

instance HasField "enable" EditingGroupPreference GroupFeatureEnabled where
  hasField p@EditingGroupPreference {enable} = (\e -> p {enable = e}, enable)

instance GroupFeatureI 'GFTimedMessages where
  type GroupFeaturePreference 'GFTimedMessages = TimedMessagesGroupPreference
  sGroupFeature = SGFTimedMessages
  groupPrefParam TimedMessagesGroupPreference {ttl} = ttl
  groupPrefRole _ = Nothing

instance GroupFeatureI 'GFDirectMessages where
  type GroupFeaturePreference 'GFDirectMessages = DirectMessagesGroupPreference
  sGroupFeature = SGFDirectMessages
  groupPrefParam _ = Nothing
  groupPrefRole DirectMessagesGroupPreference {role} = role

instance GroupFeatureI 'GFFullDelete where
  type GroupFeaturePreference 'GFFullDelete = FullDeleteGroupPreference
  sGroupFeature = SGFFullDelete
  groupPrefParam _ = Nothing
  groupPrefRole FullDeleteGroupPreference {role} = role

instance GroupFeatureI 'GFReactions where
  type GroupFeaturePreference 'GFReactions = ReactionsGroupPreference
  sGroupFeature = SGFReactions
  groupPrefParam _ = Nothing
  groupPrefRole _ = Nothing

instance GroupFeatureI 'GFVoice where
  type GroupFeaturePreference 'GFVoice = VoiceGroupPreference
  sGroupFeature = SGFVoice
  groupPrefParam _ = Nothing
  groupPrefRole VoiceGroupPreference {role} = role

instance GroupFeatureI 'GFFiles where
  type GroupFeaturePreference 'GFFiles = FilesGroupPreference
  sGroupFeature = SGFFiles
  groupPrefParam _ = Nothing
  groupPrefRole FilesGroupPreference {role} = role

instance GroupFeatureI 'GFSimplexLinks where
  type GroupFeaturePreference 'GFSimplexLinks = SimplexLinksGroupPreference
  sGroupFeature = SGFSimplexLinks
  groupPrefParam _ = Nothing
  groupPrefRole SimplexLinksGroupPreference {role} = role

instance GroupFeatureI 'GFReports where
  type GroupFeaturePreference 'GFReports = ReportsGroupPreference
  sGroupFeature = SGFReports
  groupPrefParam _ = Nothing
  groupPrefRole _ = Nothing

instance GroupFeatureI 'GFSignMessages where
  type GroupFeaturePreference 'GFSignMessages = SignMessagesGroupPreference
  sGroupFeature = SGFSignMessages
  groupPrefParam _ = Nothing
  groupPrefRole _ = Nothing

instance GroupFeatureI 'GFHistory where
  type GroupFeaturePreference 'GFHistory = HistoryGroupPreference
  sGroupFeature = SGFHistory
  groupPrefParam _ = Nothing
  groupPrefRole _ = Nothing

instance GroupFeatureI 'GFSupport where
  type GroupFeaturePreference 'GFSupport = SupportGroupPreference
  sGroupFeature = SGFSupport
  groupPrefParam _ = Nothing
  groupPrefRole _ = Nothing

instance GroupFeatureI 'GFSessions where
  type GroupFeaturePreference 'GFSessions = SessionsGroupPreference
  sGroupFeature = SGFSessions
  groupPrefParam _ = Nothing
  groupPrefRole SessionsGroupPreference {role} = role

instance GroupFeatureI 'GFComments where
  type GroupFeaturePreference 'GFComments = CommentsGroupPreference
  sGroupFeature = SGFComments
  groupPrefParam CommentsGroupPreference {duration} = duration
  groupPrefRole _ = Nothing

instance GroupFeatureI 'GFMsgPriority where
  type GroupFeaturePreference 'GFMsgPriority = MsgPriorityGroupPreference
  sGroupFeature = SGFMsgPriority
  groupPrefParam _ = Nothing
  groupPrefRole MsgPriorityGroupPreference {role} = role

instance GroupFeatureI 'GFEditing where
  type GroupFeaturePreference 'GFEditing = EditingGroupPreference
  sGroupFeature = SGFEditing
  groupPrefParam EditingGroupPreference {duration} = duration
  groupPrefRole EditingGroupPreference {role} = role

instance GroupFeatureNoRoleI 'GFTimedMessages

instance GroupFeatureNoRoleI 'GFFullDelete

instance GroupFeatureNoRoleI 'GFReactions

instance GroupFeatureNoRoleI 'GFReports

instance GroupFeatureNoRoleI 'GFSignMessages

instance GroupFeatureNoRoleI 'GFHistory

instance GroupFeatureNoRoleI 'GFSupport

instance GroupFeatureNoRoleI 'GFComments

instance HasField "role" DirectMessagesGroupPreference (Maybe GroupMemberRole) where
  hasField p@DirectMessagesGroupPreference {role} = (\r -> p {role = r}, role)

instance HasField "role" FullDeleteGroupPreference (Maybe GroupMemberRole) where
  hasField p@FullDeleteGroupPreference {role} = (\r -> p {role = r}, role)

instance HasField "role" VoiceGroupPreference (Maybe GroupMemberRole) where
  hasField p@VoiceGroupPreference {role} = (\r -> p {role = r}, role)

instance HasField "role" FilesGroupPreference (Maybe GroupMemberRole) where
  hasField p@FilesGroupPreference {role} = (\r -> p {role = r}, role)

instance HasField "role" SimplexLinksGroupPreference (Maybe GroupMemberRole) where
  hasField p@SimplexLinksGroupPreference {role} = (\r -> p {role = r}, role)

instance HasField "role" SessionsGroupPreference (Maybe GroupMemberRole) where
  hasField p@SessionsGroupPreference {role} = (\r -> p {role = r}, role)

instance HasField "role" MsgPriorityGroupPreference (Maybe GroupMemberRole) where
  hasField p@MsgPriorityGroupPreference {role} = (\r -> p {role = r}, role)

instance HasField "role" EditingGroupPreference (Maybe GroupMemberRole) where
  hasField p@EditingGroupPreference {role} = (\r -> p {role = r}, role)

instance GroupFeatureRoleI 'GFDirectMessages

instance GroupFeatureRoleI 'GFFullDelete

instance GroupFeatureRoleI 'GFVoice

instance GroupFeatureRoleI 'GFFiles

instance GroupFeatureRoleI 'GFSimplexLinks

instance GroupFeatureRoleI 'GFSessions

instance GroupFeatureRoleI 'GFMsgPriority

instance GroupFeatureRoleI 'GFEditing

groupPrefStateText :: HasField "enable" p GroupFeatureEnabled => GroupFeature -> p -> Maybe Int -> Maybe GroupMemberRole -> Text
groupPrefStateText feature pref param role =
  let enabled = getField @"enable" pref
      paramText = if enabled == FEOn then groupParamText_ feature param else ""
      roleText = maybe "" (\r -> " for " <> textEncode r <> "s") role
   in groupFeatureNameText feature <> ": " <> safeDecodeUtf8 (strEncode enabled) <> paramText <> roleText

groupParamText_ :: GroupFeature -> Maybe Int -> Text
groupParamText_ feature param = case feature of
  GFTimedMessages -> maybe "" (\p -> " (" <> timedTTLText p <> ")") param
  GFComments -> maybe "" (\p -> " (close after " <> timedTTLText p <> ")") param
  _ -> ""

groupPreferenceText :: forall f. GroupFeatureI f => GroupFeaturePreference f -> Text
groupPreferenceText pref =
  let feature = toGroupFeature $ sGroupFeature @f
   in groupPrefStateText feature pref (groupPrefParam pref) (groupPrefRole pref)

timedTTLText :: Int -> Text
timedTTLText 0 = "0 sec"
timedTTLText ttl = do
  let (m', s) = ttl `quotRem` 60
      (h', m) = m' `quotRem` 60
      (d', h) = h' `quotRem` 24
      (mm, d) = d' `quotRem` 30
  T.pack . unwords $
    [mms mm | mm /= 0] <> [ds d | d /= 0] <> [hs h | h /= 0] <> [ms m | m /= 0] <> [ss s | s /= 0]
  where
    ss s = show s <> " sec"
    ms m = show m <> " min"
    hs 1 = "1 hour"
    hs h = show h <> " hours"
    ds 1 = "1 day"
    ds 7 = "1 week"
    ds 14 = "2 weeks"
    ds d = show d <> " days"
    mms 1 = "1 month"
    mms mm = show mm <> " months"

toGroupPreference :: GroupFeatureI f => GroupFeaturePreference f -> GroupPreference
toGroupPreference p = GroupPreference {enable = getField @"enable" p}

data FeatureAllowed
  = FAAlways -- allow unconditionally
  | FAYes -- allow, if peer allows it
  | FANo -- do not allow
  deriving (Eq, Show)

instance FromField FeatureAllowed where fromField = blobFieldDecoder strDecode

instance ToField FeatureAllowed where toField = toField . strEncode

instance StrEncoding FeatureAllowed where
  strEncode = \case
    FAAlways -> "always"
    FAYes -> "yes"
    FANo -> "no"
  strDecode = \case
    "always" -> Right FAAlways
    "yes" -> Right FAYes
    "no" -> Right FANo
    r -> Left $ "bad FeatureAllowed " <> B.unpack r
  strP = strDecode <$?> A.takeByteString

instance FromJSON FeatureAllowed where
  parseJSON = strParseJSON "FeatureAllowed"

instance ToJSON FeatureAllowed where
  toJSON = strToJSON
  toEncoding = strToJEncoding

data GroupFeatureEnabled = FEOn | FEOff
  deriving (Eq, Show)

instance FromField GroupFeatureEnabled where fromField = blobFieldDecoder strDecode

instance ToField GroupFeatureEnabled where toField = toField . strEncode

instance StrEncoding GroupFeatureEnabled where
  strEncode = \case
    FEOn -> "on"
    FEOff -> "off"
  strDecode = \case
    "on" -> Right FEOn
    "off" -> Right FEOff
    r -> Left $ "bad GroupFeatureEnabled " <> B.unpack r
  strP = strDecode <$?> A.takeTill (== ' ')

instance FromJSON GroupFeatureEnabled where
  parseJSON = strParseJSON "GroupFeatureEnabled"

instance ToJSON GroupFeatureEnabled where
  toJSON = strToJSON
  toEncoding = strToJEncoding

groupFeatureState :: GroupFeatureI f => GroupFeaturePreference f -> (GroupFeatureEnabled, Maybe Int, Maybe GroupMemberRole)
groupFeatureState p =
  let enable = getField @"enable" p
      (param, role)
        | enable == FEOn = (groupPrefParam p, groupPrefRole p)
        | otherwise = (Nothing, Nothing)
   in (enable, param, role)

mergePreferences :: Maybe Preferences -> Maybe Preferences -> Bool -> FullPreferences
mergePreferences contactPrefs userPreferences canFallbackToUserTTL =
  FullPreferences
    { timedMessages = if canFallbackToUserTTL then pref SCFTimedMessages else timedPrefNoTTLFallback,
      fullDelete = pref SCFFullDelete,
      reactions = pref SCFReactions,
      voice = pref SCFVoice,
      files = pref SCFFiles,
      calls = pref SCFCalls,
      sessions = pref SCFSessions,
      commands = ListDef $ fromMaybe [] $ (contactPrefs >>= commands_) <|> (userPreferences >>= commands_)
    }
  where
    timedPrefNoTTLFallback :: TimedMessagesPreference
    timedPrefNoTTLFallback =
      let allow = getField @"allow" $ pref SCFTimedMessages
          -- this is to avoid fallback to user level timed messages TTL even if there is no contact level override
          -- (specifically to avoid sending user level TTL to contacts without override on profile updates,
          -- to make it "consistently not work" for all contacts, as we're using override mechanism to track TTL
          -- for new and updated contacts, even though it's not really user's override)
          ttlOverride = contactPrefs >>= chatPrefSel SCFTimedMessages >>= (\TimedMessagesPreference {ttl} -> ttl)
       in TimedMessagesPreference {allow, ttl = ttlOverride}
    pref :: SChatFeature f -> FeaturePreference f
    pref f =
      let sel = chatPrefSel f
       in fromMaybe (getPreference f defaultChatPrefs) $ (contactPrefs >>= sel) <|> (userPreferences >>= sel)

fullPreferences' :: Maybe Preferences -> FullPreferences
fullPreferences' userPreferences =
  FullPreferences
    { timedMessages = pref SCFTimedMessages,
      fullDelete = pref SCFFullDelete,
      reactions = pref SCFReactions,
      voice = pref SCFVoice,
      files = pref SCFFiles,
      calls = pref SCFCalls,
      sessions = pref SCFSessions,
      commands = ListDef $ fromMaybe [] $ userPreferences >>= commands_
    }
  where
    pref :: SChatFeature f -> FeaturePreference f
    pref f =
      let sel = chatPrefSel f
       in fromMaybe (getPreference f defaultChatPrefs) $ (userPreferences >>= sel)

mergeGroupPreferences :: Maybe GroupPreferences -> FullGroupPreferences
mergeGroupPreferences groupPreferences =
  FullGroupPreferences
    { timedMessages = pref SGFTimedMessages,
      directMessages = pref SGFDirectMessages,
      fullDelete = pref SGFFullDelete,
      reactions = pref SGFReactions,
      voice = pref SGFVoice,
      files = pref SGFFiles,
      simplexLinks = pref SGFSimplexLinks,
      reports = pref SGFReports,
      history = pref SGFHistory,
      support = pref SGFSupport,
      sessions = pref SGFSessions,
      comments = pref SGFComments,
      signMessages = pref SGFSignMessages,
      msgPriority = pref SGFMsgPriority,
      editing = pref SGFEditing,
      commands = ListDef $ fromMaybe [] $ groupPreferences >>= commands_
    }
  where
    pref :: SGroupFeature f -> GroupFeaturePreference f
    pref pt = fromMaybe (getGroupPreference pt defaultGroupPrefs) (groupPreferences >>= groupPrefSel pt)

toGroupPreferences :: FullGroupPreferences -> GroupPreferences
toGroupPreferences groupPreferences@FullGroupPreferences {commands = ListDef cmds} =
  GroupPreferences
    { timedMessages = pref SGFTimedMessages,
      directMessages = pref SGFDirectMessages,
      fullDelete = pref SGFFullDelete,
      reactions = pref SGFReactions,
      voice = pref SGFVoice,
      files = pref SGFFiles,
      simplexLinks = pref SGFSimplexLinks,
      reports = pref SGFReports,
      history = pref SGFHistory,
      support = pref SGFSupport,
      sessions = pref SGFSessions,
      comments = pref SGFComments,
      signMessages = pref SGFSignMessages,
      msgPriority = pref SGFMsgPriority,
      editing = pref SGFEditing,
      commands = Just cmds,
      _json = NoJSON Nothing
    }
  where
    pref :: SGroupFeature f -> Maybe (GroupFeaturePreference f)
    pref f = Just $ getGroupPreference f groupPreferences

data PrefEnabled = PrefEnabled {forUser :: Bool, forContact :: Bool}
  deriving (Eq, Show)

prefEnabled :: FeatureI f => Bool -> FeaturePreference f -> FeaturePreference f -> PrefEnabled
prefEnabled asymmetric user contact = case (getField @"allow" user, getField @"allow" contact) of
  (FAAlways, FANo) -> PrefEnabled {forUser = False, forContact = asymmetric}
  (FANo, FAAlways) -> PrefEnabled {forUser = asymmetric, forContact = False}
  (_, FANo) -> PrefEnabled False False
  (FANo, _) -> PrefEnabled False False
  _ -> PrefEnabled True True

prefStateText :: ChatFeature -> FeatureAllowed -> Maybe Int -> Text
prefStateText feature allowed param = case allowed of
  FANo -> "cancelled " <> chatFeatureNameText feature
  _ -> "offered " <> chatFeatureNameText feature <> paramText_ feature param

featureStateText :: ChatFeature -> PrefEnabled -> Maybe Int -> Text
featureStateText feature enabled param =
  chatFeatureNameText feature <> ": " <> prefEnabledToText feature enabled param <> case enabled of
    PrefEnabled {forUser = True} -> paramText_ feature param
    _ -> ""

paramText_ :: ChatFeature -> Maybe Int -> Text
paramText_ feature param = case feature of
  CFTimedMessages -> maybe "" (\p -> " (" <> timedTTLText p <> ")") param
  _ -> ""

prefEnabledToText :: ChatFeature -> PrefEnabled -> Maybe Int -> Text
prefEnabledToText f enabled param = case enabled of
  PrefEnabled True True -> enabledStr
  PrefEnabled False False -> "off"
  PrefEnabled {forUser = True, forContact = False} -> enabledStr <> " for you"
  PrefEnabled {forUser = False, forContact = True} -> enabledStr <> " for contact"
  where
    enabledStr = case f of
      CFTimedMessages -> if isJust param then "enabled" else "allowed"
      _ -> "enabled"

preferenceText :: forall f. FeatureI f => FeaturePreference f -> Text
preferenceText p =
  let feature = chatFeature $ sFeature @f
      allowed = getField @"allow" p
      paramText = if allowed == FAAlways || allowed == FAYes then paramText_ feature (prefParam p) else ""
   in safeDecodeUtf8 (strEncode allowed) <> paramText

featureState :: FeatureI f => ContactUserPreference (FeaturePreference f) -> (PrefEnabled, Maybe Int)
featureState ContactUserPreference {enabled, userPreference} =
  let param = if forUser enabled then prefParam $ preference userPreference else Nothing
   in (enabled, param)

preferenceState :: FeatureI f => FeaturePreference f -> (FeatureAllowed, Maybe Int)
preferenceState pref =
  let allow = getField @"allow" pref
      param = if allow == FAAlways || allow == FAYes then prefParam pref else Nothing
   in (allow, param)

getContactUserPreference :: SChatFeature f -> ContactUserPreferences -> ContactUserPreference (FeaturePreference f)
getContactUserPreference f ContactUserPreferences {timedMessages, fullDelete, reactions, voice, files, calls, sessions} = case f of
  SCFTimedMessages -> timedMessages
  SCFFullDelete -> fullDelete
  SCFReactions -> reactions
  SCFVoice -> voice
  SCFFiles -> files
  SCFCalls -> calls
  SCFSessions -> sessions

$(J.deriveJSON (enumJSON $ dropPrefix "CF") ''ChatFeature)

$(J.deriveJSON (enumJSON $ dropPrefix "GF") ''GroupFeature)

$(J.deriveJSON defaultJSON ''TimedMessagesPreference)

$(J.deriveJSON defaultJSON ''FullDeletePreference)

$(J.deriveJSON defaultJSON ''ReactionsPreference)

$(J.deriveJSON defaultJSON ''VoicePreference)

$(J.deriveToJSON defaultJSON ''FilesPreference)

instance FromJSON FilesPreference where
  parseJSON v = $(J.mkParseJSON defaultJSON ''FilesPreference) v
  omittedField = Just FilesPreference {allow = FAAlways}

$(J.deriveJSON defaultJSON ''CallsPreference)

$(J.deriveToJSON defaultJSON ''SessionsPreference)

instance FromJSON SessionsPreference where
  parseJSON v = $(J.mkParseJSON defaultJSON ''SessionsPreference) v
  omittedField = Just SessionsPreference {allow = FANo}

$(J.deriveToJSON (taggedObjectJSON $ dropPrefix "CBC") ''ChatBotCommand)

instance FromJSON ChatBotCommand where
  parseJSON v = limitMenuDepth maxMenuDepth <$> $(J.mkParseJSON (taggedObjectJSON $ dropPrefix "CBC") ''ChatBotCommand) v

$(J.deriveToJSON defaultJSON ''Preferences)

chatPrefsP :: Value -> JT.Parser Preferences
chatPrefsP = $(J.mkParseJSON defaultJSON ''Preferences)

instance FromJSON Preferences where
  parseJSON v = keepPrefsJSON v <$> chatPrefsP v

chatPrefsFromRow :: Maybe Text -> Maybe Text -> Maybe Preferences
chatPrefsFromRow = prefsFromRow_ chatPrefsP

instance ToField Preferences where
  toField = toField . encodeJSON

instance FromField Preferences where
  fromField = fromTextField_ $ decodePrefs chatPrefsP

$(J.deriveJSON defaultJSON ''GroupPreference)

$(J.deriveJSON defaultJSON ''TimedMessagesGroupPreference)

$(J.deriveJSON defaultJSON ''DirectMessagesGroupPreference)

$(J.deriveJSON defaultJSON ''ReactionsGroupPreference)

$(J.deriveJSON defaultJSON ''FullDeleteGroupPreference)

$(J.deriveJSON defaultJSON ''VoiceGroupPreference)

$(J.deriveJSON defaultJSON ''FilesGroupPreference)

$(J.deriveJSON defaultJSON ''SimplexLinksGroupPreference)

$(J.deriveJSON defaultJSON ''ReportsGroupPreference)

$(J.deriveToJSON defaultJSON ''SignMessagesGroupPreference)

instance FromJSON SignMessagesGroupPreference where
  parseJSON v = $(J.mkParseJSON defaultJSON ''SignMessagesGroupPreference) v
  omittedField = Just SignMessagesGroupPreference {enable = FEOff}

$(J.deriveJSON defaultJSON ''HistoryGroupPreference)

$(J.deriveToJSON defaultJSON ''SupportGroupPreference)

instance FromJSON SupportGroupPreference where
  parseJSON v = $(J.mkParseJSON defaultJSON ''SupportGroupPreference) v
  omittedField = Just SupportGroupPreference {enable = FEOn}

$(J.deriveJSON defaultJSON ''SessionsGroupPreference)

$(J.deriveToJSON defaultJSON ''MsgPriorityGroupPreference)

instance FromJSON MsgPriorityGroupPreference where
  parseJSON v = $(J.mkParseJSON defaultJSON ''MsgPriorityGroupPreference) v
  omittedField = Just MsgPriorityGroupPreference {enable = FEOn, role = Just GRAdmin}

$(J.deriveToJSON defaultJSON ''EditingGroupPreference)

instance FromJSON EditingGroupPreference where
  parseJSON v = $(J.mkParseJSON defaultJSON ''EditingGroupPreference) v
  omittedField = Just EditingGroupPreference {enable = FEOff, role = Nothing, duration = Nothing}

$(J.deriveToJSON defaultJSON ''CommentsGroupPreference)

instance FromJSON CommentsGroupPreference where
  parseJSON v = $(J.mkParseJSON defaultJSON ''CommentsGroupPreference) v
  omittedField = Just CommentsGroupPreference {enable = FEOff, duration = Nothing}

$(J.deriveToJSON defaultJSON ''GroupPreferences)

groupPrefsP :: Value -> JT.Parser GroupPreferences
groupPrefsP = $(J.mkParseJSON defaultJSON ''GroupPreferences)

instance FromJSON GroupPreferences where
  parseJSON v = keepPrefsJSON v <$> groupPrefsP v

groupPrefsFromRow :: Maybe Text -> Maybe Text -> Maybe GroupPreferences
groupPrefsFromRow = prefsFromRow_ groupPrefsP

instance ToField GroupPreferences where
  toField = toField . encodeJSON

instance FromField GroupPreferences where
  fromField = fromTextField_ $ decodePrefs groupPrefsP

$(J.deriveJSON defaultJSON ''FullPreferences)

$(J.deriveJSON defaultJSON ''FullGroupPreferences)

$(J.deriveJSON defaultJSON ''PrefEnabled)

instance FromJSON p => FromJSON (ContactUserPref p) where
  parseJSON = $(J.mkParseJSON (sumTypeJSON $ dropPrefix "CUP") ''ContactUserPref)

instance ToJSON p => ToJSON (ContactUserPref p) where
  toJSON = $(J.mkToJSON (sumTypeJSON $ dropPrefix "CUP") ''ContactUserPref)
  toEncoding = $(J.mkToEncoding (sumTypeJSON $ dropPrefix "CUP") ''ContactUserPref)

instance FromJSON p => FromJSON (ContactUserPreference p) where
  parseJSON = $(J.mkParseJSON defaultJSON ''ContactUserPreference)

instance ToJSON p => ToJSON (ContactUserPreference p) where
  toJSON = $(J.mkToJSON defaultJSON ''ContactUserPreference)
  toEncoding = $(J.mkToEncoding defaultJSON ''ContactUserPreference)

$(J.deriveJSON defaultJSON ''ContactUserPreferences)
