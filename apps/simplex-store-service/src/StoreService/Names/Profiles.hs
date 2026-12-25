{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The chat core reads a link of an unknown server through an SMP proxy, so the service opens no connection to a link's host.
-- The host rule refuses internal addresses as a backstop to that; the chat core resolves a name again when it connects.
module StoreService.Names.Profiles
  ( Profiles,
    ProfileLimits (..),
    ProfileFetcher,
    HostResolver,
    LinkData (..),
    ChatKind (..),
    LinkProfile (..),
    linkProfileOf,
    ProfileRead (..),
    Preview (..),
    Entity (..),
    HostCheck (..),
    Deadline,
    defaultProfileLimits,
    newProfiles,
    monotonicSeconds,
    deadlineIn,
    withSlot,
    chatProfile,
    systemResolver,
    checkHosts,
    shortLinkHosts,
    linkEntity,
    linkPreview,
  )
where

import Control.Concurrent (forkIOWithUnmask)
import Control.Concurrent.STM
import Control.Exception (SomeException, bracket, mask_, try)
import Control.Logger.Simple (logWarn)
import Control.Monad (unless)
import Control.Monad.Reader (runReaderT)
import qualified Data.Aeson.TH as JQ
import Data.Bits (shiftL, shiftR, (.|.))
import Data.Bool (bool)
import Data.ByteString (ByteString)
import Data.Char (toLower)
import Data.List (dropWhileEnd, isSuffixOf)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as L
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Int (Int64)
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word64, Word8)
import GHC.Clock (getMonotonicTimeNSec)
import Network.Socket (AddrInfo (..), HostName, SocketType (..), defaultHints, getAddrInfo)
import Simplex.Chat.Controller (ChatController, ChatError (..), ChatErrorType (..))
import Simplex.Chat.Library.Internal (getShortLinkConnReq')
import Simplex.Chat.Protocol (ContactShortLinkData (..), GroupShortLinkData (..), PublicGroupData (..), shortLinkContactData, shortLinkGroupData)
import Simplex.Chat.Types (ChatPeerType (..), GroupProfile (..), ImageData (..), Profile (..), User)
import Simplex.Messaging.Agent.Client (temporaryOrHostError)
import Simplex.Messaging.Agent.Protocol (ConnShortLink (..), ConnectionMode (..), simplexShortLink)
import Simplex.Messaging.Client (data NRMInteractive)
import Simplex.Messaging.Encoding.String (buildBytes, strEncode)
import Simplex.Messaging.Parsers (defaultJSON, dropPrefix, enumJSON, taggedObjectJSON)
import Simplex.Messaging.Protocol (ProtocolServer (..))
import Simplex.Messaging.TMap (TMap)
import qualified Simplex.Messaging.TMap as TM
import Simplex.Messaging.Transport.Client (TransportHost (..))
import Simplex.Messaging.Util (tryAllErrors', tshow)
import StoreService.Names.Registration (LinkKind (..))
import StoreService.Web.Http (sockHost)
import System.Timeout (timeout)

data ProfileLimits = ProfileLimits
  { searchFetchSlots :: Int,
    previewFetchSlots :: Int,
    -- | Host name lookups in flight across the service, each holding a thread until the resolver answers.
    hostLookupSlots :: Int,
    -- | of hostLookupSlots, those previews may hold, so lookups left hanging by previews cannot starve search
    previewLookupSlots :: Int,
    -- | Microseconds for one fetch, the wait for its slot and its host check included.
    fetchTimeout :: Int,
    cacheSeconds :: Word64,
    maxCachedProfiles :: Int,
    refusedHostSeconds :: Word64,
    maxRefusedHosts :: Int
  }

defaultProfileLimits :: ProfileLimits
defaultProfileLimits =
  ProfileLimits
    { searchFetchSlots = 4,
      previewFetchSlots = 2,
      hostLookupSlots = 8,
      previewLookupSlots = 2,
      fetchTimeout = 3000000,
      cacheSeconds = 600,
      maxCachedProfiles = 2048,
      refusedHostSeconds = 60,
      maxRefusedHosts = 2048
    }

-- | Nothing when the link data does not decode.
type ProfileFetcher = LinkKind -> ConnShortLink 'CMContact -> IO (Either ChatError (Maybe LinkData))

-- | The addresses a name resolves to; none or an exception when it does not resolve.
type HostResolver = HostName -> IO [TransportHost]

data Profiles = Profiles
  { limits :: ProfileLimits,
    clock :: IO Word64,
    fetchLink :: ProfileFetcher,
    resolveHost :: HostResolver,
    searchSlots :: TVar Int,
    previewSlots :: TVar Int,
    lookupSlots :: TVar Int,
    previewLookups :: TVar Int,
    cache :: TMap ByteString (Word64, LinkProfile),
    refusedHosts :: TMap HostName (Word64, ()),
    runningLookups :: TMap HostName (Deadline, TMVar Bool)
  }

newProfiles :: ProfileLimits -> IO Word64 -> ProfileFetcher -> HostResolver -> IO Profiles
newProfiles limits@ProfileLimits {searchFetchSlots, previewFetchSlots, hostLookupSlots, previewLookupSlots} clock fetchLink resolveHost = do
  searchSlots <- newTVarIO searchFetchSlots
  previewSlots <- newTVarIO previewFetchSlots
  lookupSlots <- newTVarIO hostLookupSlots
  previewLookups <- newTVarIO previewLookupSlots
  cache <- TM.emptyIO
  refusedHosts <- TM.emptyIO
  runningLookups <- TM.emptyIO
  pure Profiles {limits, clock, fetchLink, resolveHost, searchSlots, previewSlots, lookupSlots, previewLookups, cache, refusedHosts, runningLookups}

monotonicSeconds :: IO Word64
monotonicSeconds = (`div` 1000000000) <$> getMonotonicTimeNSec
{-# INLINE monotonicSeconds #-}

-- | A time on the monotonic clock, in nanoseconds.
newtype Deadline = Deadline Word64
  deriving (Eq, Ord)

nanosPerMicro :: Word64
nanosPerMicro = 1000

deadlineIn :: Int -> IO Deadline
deadlineIn micros = Deadline . (+ fromIntegral micros * nanosPerMicro) <$> getMonotonicTimeNSec

remainingMicros :: Deadline -> IO Int
remainingMicros (Deadline d) = (\now -> if now >= d then 0 else fromIntegral $ (d - now) `div` nanosPerMicro) <$> getMonotonicTimeNSec

-- | Nothing once the deadline passes without the transaction completing.
waitUntil :: Deadline -> STM a -> IO (Maybe a)
waitUntil deadline act = do
  expired <- registerDelay =<< remainingMicros deadline
  atomically $ (Just <$> act) `orElse` (Nothing <$ (readTVar expired >>= check))

takeSlot :: TVar Int -> STM ()
takeSlot slots = readTVar slots >>= \n -> check (n > 0) >> writeTVar slots (n - 1)

releaseSlot :: TVar Int -> STM ()
releaseSlot slots = modifyTVar' slots (+ 1)
{-# INLINE releaseSlot #-}

-- | Nothing when no slot frees before the deadline, or the action does not end by it.
withSlot :: Deadline -> TVar Int -> IO a -> IO (Maybe a)
withSlot deadline slots act =
  bracket (waitUntil deadline $ takeSlot slots) (mapM_ $ \() -> atomically $ releaseSlot slots) $ \case
    Nothing -> pure Nothing
    Just () -> remainingMicros deadline >>= (`timeout` act)

freshEntry :: Word64 -> Maybe (Word64, v) -> Maybe v
freshEntry now = \case
  Just (expiry, v) | expiry > now -> Just v
  _ -> Nothing

-- | A full map first drops its expired entries, then the entry that expires soonest.
insertBounded :: Ord k => Int -> Word64 -> k -> (Word64, v) -> Map k (Word64, v) -> Map k (Word64, v)
insertBounded maxSize now k entry m = Map.insert k entry room
  where
    room
      | Map.size m < maxSize || Map.member k m = m
      | otherwise =
          let live = Map.filter ((> now) . fst) m
           in if Map.size live < maxSize then live else maybe live (`Map.delete` live) (soonestExpiry live)
    soonestExpiry = fmap fst . Map.foldrWithKey (\k' (e, _) acc -> if maybe True ((e <) . snd) acc then Just (k', e) else acc) Nothing

data LinkData = LDContact {contact :: ContactShortLinkData} | LDChannel {channel :: GroupShortLinkData}
  deriving (Eq, Show)

data ChatKind = CKContact | CKBusiness | CKBot | CKChannel
  deriving (Eq, Show)

data LinkProfile = LinkProfile {kind :: ChatKind, displayName :: Text, fullName :: Text, image :: Maybe Text, subscribers :: Maybe Int64}
  deriving (Eq, Show)

data ProfileRead = ProfileOk {linkProfile :: LinkProfile} | ProfileUnread | ProfileUnavailable
  deriving (Eq, Show)

data Preview = Preview {kind :: LinkKind, profile :: ProfileRead}
  deriving (Eq, Show)

data Entity = Entity {preview :: Preview, link :: ConnShortLink 'CMContact, deepLink :: ConnShortLink 'CMContact}
  deriving (Eq, Show)

$(JQ.deriveToJSON (enumJSON $ dropPrefix "CK") ''ChatKind)

$(JQ.deriveToJSON defaultJSON ''LinkProfile)

$(JQ.deriveToJSON (taggedObjectJSON $ dropPrefix "Profile") ''ProfileRead)

$(JQ.deriveToJSON defaultJSON ''Preview)

$(JQ.deriveToJSON defaultJSON ''Entity)

-- | A search answer's entity, within the search bound. Every server host of the link must pass the host rule.
-- The deep link is the link's @simplex:/@ form, with its server.
linkEntity :: Profiles -> LinkKind -> ConnShortLink 'CMContact -> IO Entity
linkEntity ps@Profiles {searchSlots} t link = do
  r <- boundedProfile ps searchSlots [] t link
  pure Entity {preview = Preview t r, link, deepLink = simplexShortLink link}

-- | A link preview, within the preview bound.
linkPreview :: Profiles -> LinkKind -> ConnShortLink 'CMContact -> IO Preview
linkPreview ps@Profiles {previewSlots, previewLookups} t sl = Preview t <$> boundedProfile ps previewSlots [previewLookups] t sl
{-# INLINE linkPreview #-}

-- | Each host lookup also takes a slot of every pool given, beside the shared one.
boundedProfile :: Profiles -> TVar Int -> [TVar Int] -> LinkKind -> ConnShortLink 'CMContact -> IO ProfileRead
boundedProfile ps@Profiles {limits = ProfileLimits {fetchTimeout, cacheSeconds, maxCachedProfiles}, clock, fetchLink, cache} slots lookupPools t sl =
  cached >>= \case
    Just p -> pure $ ProfileOk p
    Nothing -> do
      deadline <- deadlineIn fetchTimeout
      checkHostsIn ps lookupPools deadline (shortLinkHosts sl) >>= \case
        HostRefused -> pure ProfileUnavailable
        HostUnanswered -> pure ProfileUnread
        HostPublic -> fromMaybe ProfileUnread <$> withSlot deadline slots (fetchLink t sl >>= profileRead)
  where
    key = buildBytes . strEncode $ simplexShortLink sl
    cached = clock >>= \now -> freshEntry now <$> TM.lookupIO key cache
    remember p = do
      now <- clock
      p <$ atomically (modifyTVar' cache $ insertBounded maxCachedProfiles now key (now + cacheSeconds, p))
    profileRead = \case
      Right (Just d) -> ProfileOk <$> remember (linkProfileOf d)
      Right Nothing -> pure ProfileUnavailable
      Left e -> unreadable e <$ logWarn ("names: a link's data could not be read: " <> tshow e)
    unreadable = \case
      ChatError CEInvalidConnReq -> ProfileUnavailable
      ChatErrorAgent {agentError} | not (temporaryOrHostError agentError) -> ProfileUnavailable
      _ -> ProfileUnread

linkProfileOf :: LinkData -> LinkProfile
linkProfileOf = \case
  LDContact ContactShortLinkData {profile = Profile {displayName, fullName, image, peerType}, business} ->
    LinkProfile {kind = contactKind business peerType, displayName, fullName, image = imageURI =<< image, subscribers = Nothing}
  LDChannel GroupShortLinkData {groupProfile = GroupProfile {displayName, fullName, image}, publicGroupData} ->
    LinkProfile {kind = CKChannel, displayName, fullName, image = imageURI =<< image, subscribers = (\PublicGroupData {publicMemberCount} -> publicMemberCount) <$> publicGroupData}
  where
    contactKind business peerType
      | business || peerType == Just CPTBusiness = CKBusiness
      | peerType == Just CPTBot = CKBot
      | otherwise = CKContact
    imageURI (ImageData uri)
      | "data:image/" `T.isPrefixOf` uri = Just uri
      | otherwise = Nothing

shortLinkHosts :: ConnShortLink 'CMContact -> NonEmpty TransportHost
shortLinkHosts (CSLContact _ _ ProtocolServer {host} _) = host
{-# INLINE shortLinkHosts #-}

-- | Reads the link data without connecting.
chatProfile :: ChatController -> User -> ProfileFetcher
chatProfile cc user t sl = runReaderT (tryAllErrors' $ linkData <$> getShortLinkConnReq' NRMInteractive user sl) cc
  where
    linkData (_, _, _, sLinkData_) = case t of
      LKContact -> LDContact <$> (shortLinkContactData =<< sLinkData_)
      LKChannel -> LDChannel <$> (shortLinkGroupData =<< sLinkData_)

data HostCheck = HostPublic | HostRefused | HostUnanswered
  deriving (Eq, Show)

-- | Refused when any host is or resolves to an address outside the public internet, or finds no lookup slot
-- before the deadline; unanswered when a lookup does not answer by the deadline. An onion host, or a name that
-- does not resolve here, is allowed, as the proxy reaches it.
checkHosts :: Profiles -> Deadline -> NonEmpty TransportHost -> IO HostCheck
checkHosts ps = checkHostsIn ps []
{-# INLINE checkHosts #-}

checkHostsIn :: Profiles -> [TVar Int] -> Deadline -> NonEmpty TransportHost -> IO HostCheck
checkHostsIn ps pools deadline = checkAll . L.toList
  where
    checkAll = \case
      [] -> pure HostPublic
      host : hosts ->
        checkHost host >>= \case
          HostPublic -> checkAll hosts
          result -> pure result
    checkHost = \case
      THOnionHost _ -> pure HostPublic
      THDomainName name
        | onionName name -> pure HostPublic
        | otherwise -> lookupHost ps pools deadline name
      host -> pure $ if publicAddress host then HostPublic else HostRefused
    onionName name = ".onion" `isSuffixOf` dropWhileEnd (== '.') (map toLower name)

-- | getAddrInfo is a foreign call that a timeout cannot interrupt, so each lookup runs in its own thread,
-- which holds its lookup slot until the resolver answers, also after the caller has given up.
lookupHost :: Profiles -> [TVar Int] -> Deadline -> HostName -> IO HostCheck
lookupHost Profiles {limits = ProfileLimits {fetchTimeout, refusedHostSeconds, maxRefusedHosts}, clock, resolveHost, lookupSlots, refusedHosts, runningLookups} pools deadline name = do
  now <- clock
  cachedRefusal <- isJust . freshEntry now <$> TM.lookupIO name refusedHosts
  if cachedRefusal
    then pure HostRefused
    else do
      lookup' <- (,) <$> deadlineIn fetchTimeout <*> newEmptyTMVarIO
      running <- mask_ $ waitUntil deadline (runningOrStarted lookup') >>= mapM (started lookup')
      case running of
        Nothing -> pure HostRefused
        Just (lookupDeadline, answer) -> maybe HostUnanswered (bool HostRefused HostPublic) <$> waitUntil (min deadline lookupDeadline) (readTMVar answer)
  where
    runningOrStarted lookup' =
      TM.lookup name runningLookups >>= \case
        Just running -> pure $ Just running
        Nothing -> Nothing <$ (mapM_ takeSlot slots >> TM.insert name lookup' runningLookups)
    started lookup'@(_, answer) = maybe (lookup' <$ forkIOWithUnmask (\unmask -> try (unmask $ resolveHost name) >>= finish answer)) pure
    finish answer resolved = do
      let public = either (\(_ :: SomeException) -> True) (all publicAddress) resolved
      now <- clock
      atomically $ do
        unless public $ modifyTVar' refusedHosts $ insertBounded maxRefusedHosts now name (now + refusedHostSeconds, ())
        TM.delete name runningLookups
        putTMVar answer public
        mapM_ releaseSlot slots
    slots = lookupSlots : pools

publicAddress :: TransportHost -> Bool
publicAddress = \case
  THIPv4 a -> publicIPv4 (ipv4Word a)
  THIPv6 a -> publicIPv6 a
  _ -> False

-- | Unspecified ("this network"), private, CGNAT, loopback, link-local, benchmarking, multicast and reserved with broadcast.
refusedIPv4 :: [(Word32, Int)]
refusedIPv4 =
  [ (ipv4Word (0, 0, 0, 0), 8),
    (ipv4Word (10, 0, 0, 0), 8),
    (ipv4Word (100, 64, 0, 0), 10),
    (ipv4Word (127, 0, 0, 0), 8),
    (ipv4Word (169, 254, 0, 0), 16),
    (ipv4Word (172, 16, 0, 0), 12),
    (ipv4Word (192, 168, 0, 0), 16),
    (ipv4Word (198, 18, 0, 0), 15),
    (ipv4Word (224, 0, 0, 0), 4),
    (ipv4Word (240, 0, 0, 0), 4)
  ]

-- | Unique-local, link-local, site-local and multicast, as prefixes of the address's first 32 bits.
refusedIPv6 :: [(Word32, Int)]
refusedIPv6 = [(0xfc000000, 7), (0xfe800000, 10), (0xfec00000, 10), (0xff000000, 8)]

-- | The third 32-bit word of an IPv4-mapped IPv6 address, @::ffff:a.b.c.d@.
ipv4MappedWord :: Word32
ipv4MappedWord = 0xffff

-- | The first 32-bit word of the NAT64 prefix @64:ff9b::/96@.
nat64Word :: Word32
nat64Word = 0x0064ff9b

publicIPv4 :: Word32 -> Bool
publicIPv4 a = not $ any (inPrefix a) refusedIPv4
{-# INLINE publicIPv4 #-}

-- | An address that carries an IPv4 address in its last 32 bits is judged by it: IPv4-mapped, IPv4-compatible (with @::@ and @::1@) and NAT64.
publicIPv6 :: (Word32, Word32, Word32, Word32) -> Bool
publicIPv6 (w0, w1, w2, w3)
  | w0 == 0 && w1 == 0 && (w2 == ipv4MappedWord || w2 == 0) = publicIPv4 w3
  | w0 == nat64Word && w1 == 0 && w2 == 0 = publicIPv4 w3
  | otherwise = not $ any (inPrefix w0) refusedIPv6

inPrefix :: Word32 -> (Word32, Int) -> Bool
inPrefix a (net, len) = a `shiftR` (32 - len) == net `shiftR` (32 - len)

ipv4Word :: (Word8, Word8, Word8, Word8) -> Word32
ipv4Word (a, b, c, d) = fromIntegral a `shiftL` 24 .|. fromIntegral b `shiftL` 16 .|. fromIntegral c `shiftL` 8 .|. fromIntegral d

systemResolver :: HostResolver
systemResolver name = mapMaybe (sockHost . addrAddress) <$> getAddrInfo (Just defaultHints {addrSocketType = Stream}) (Just name) Nothing
{-# INLINE systemResolver #-}
