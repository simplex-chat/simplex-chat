{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}

module StoreService.Web.Names.Search (searchHandler, signHandler, previewHandler, termsHandler, recordLinks) where

import Control.Concurrent.Async (async, mapConcurrently, wait)
import Control.Logger.Simple (logWarn)
import Control.Monad (join)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Data.Aeson ((.:))
import qualified Data.Aeson as J
import qualified Data.Aeson.TH as JQ
import qualified Data.Aeson.Types as JT
import Data.List (find)
import Data.Maybe (catMaybes, isJust, mapMaybe)
import Data.Text (Text)
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Data.Time.Clock (UTCTime)
import qualified Data.Text as T
import Data.Word (Word64)
import Network.HTTP.Types (status200)
import Network.Wai (Request, Response, ResponseReceived, queryString)
import Simplex.Chat.Badges.Code (NameLength, nameLength)
import Simplex.Messaging.Agent.Protocol (ConnShortLink, ConnectionMode (..))
import Simplex.Messaging.Agent.Store.Common (DBStore, withTransaction)
import Simplex.Messaging.Encoding.String (strDecode)
import Simplex.Messaging.Eth.Address (Address)
import Simplex.Messaging.Names.Record (USDCents)
import Simplex.Messaging.Parsers (defaultJSON, dropPrefix, parseAll, taggedObjectJSON)
import Simplex.Messaging.SimplexName (LabelHash (..))
import Simplex.Messaging.SystemTime (SystemSeconds)
import Simplex.Messaging.Util (eitherToMaybe, tshow)
import StoreService.Config (NamesConfig (..), boundedDecimal)
import StoreService.Names.Chain (Hex32 (..))
import StoreService.Names.Community (Community, TermsLink, communityOf, readableTerms, termsLink, yearsFor)
import StoreService.Names.Contracts
import StoreService.Names.Profiles (Entity, Profiles, linkEntity, linkPreview)
import StoreService.Names.Records (EditsLeft, nameEditsLeft)
import Simplex.Chat.Names.Registration (CommunityName, LinkKind (..), nameLink)
import StoreService.Names.Signatures (parseChecksumAddress)
import StoreService.Names.Store (labelHolder)
import StoreService.Names.View (NameRefusal (NRBadRequest, NRInternal, NRInvalidLink, NRInvalidName, NRNameCheckUnavailable, NRNotFound, NRProviderUnavailable, NRRateLimited, NRTermsUnavailable), ToSign (..), readToSign)
import StoreService.Web.Http (HttpEnv, Respond, jsonResponse, maxBodyBytes, readBoundedBody, searchSlot)
import StoreService.Web.Names.Orders (refusalResponse)
import System.Timeout (timeout)

data SearchAnswer = SearchAnswer {found :: NameFound, community :: Maybe Community}

data NameFound
  = NFAvailable {price :: USDCents, years :: Int, terms :: Maybe TermsLink}
  | NFTaken
  | NFReserved
  | NFRegistered {owner :: Address, resolver :: Address, expiresAt :: SystemSeconds, gracePeriod :: Integer, entities :: [Entity], records :: ResolverRecords}

data ResolverRecords
  = RROwn {contact :: Text, channel :: Text, nonce :: Word64, edits :: EditsLeft}
  | RROther

data TermsText = TermsText {link :: Text, text :: Text}

$(JQ.deriveToJSON (taggedObjectJSON $ dropPrefix "RR") ''ResolverRecords)

$(JQ.deriveToJSON (taggedObjectJSON $ dropPrefix "NF") ''NameFound)

$(JQ.deriveToJSON defaultJSON ''SearchAnswer)

$(JQ.deriveToJSON defaultJSON ''TermsText)

-- | The chain reads of one search share one deadline, so a node that answers slowly fails the search once.
-- Only they hold a search slot: the profile reads after them have their own bound.
searchHandler :: NamesConfig -> HttpEnv -> DBStore -> Contracts -> Profiles -> IO UTCTime -> Text -> Request -> Respond -> IO ResponseReceived
searchHandler cfg@NamesConfig {nYears} http st ct ps clock hashText req respond = case LabelHash . unHex32 <$> strDecode (encodeUtf8 hashText) of
  Left _ -> respond $ refusalResponse NRBadRequest
  Right lh -> case queryLength req of
    Nothing -> respond $ refusalResponse NRInvalidName
    Just len -> do
      held <- isJust <$> withTransaction st (`labelHolder` lh)
      searchSlot http (timeout (ctDeadline ct) (runExceptT $ found lh len held)) >>= \case
        Nothing -> respond $ refusalResponse $ NRRateLimited 1
        Just (Just (Right (f, community))) -> respond =<< searchAnswer cfg st ps clock lh community f
        Just (Just (Left e)) -> unavailable $ tshow e
        Just Nothing -> unavailable "timed out"
  where
    found lh len held = do
      (status, community) <- ExceptT $ together $ (,) <$> concurrent (nameStatus ct lh) <*> concurrent (communityName ct lh)
      let years = yearsFor community nYears
          available price readable = Left NFAvailable {price, years, terms = termsLink <$> readable}
      (,community) <$> case status of
        NSAvailable
          | held -> pure $ Left NFTaken
          | otherwise -> ExceptT $ together $ available <$> concurrent (chainPriceCents ct len years) <*> concurrent (readableNow community)
        NSReserved -> pure $ Left NFReserved
        NSRegistered name -> Right . (name,) <$> ExceptT (nameRecords ct lh name)
    readableNow community = termsLinks ct >>= traverse (\links -> eitherToMaybe <$> (wait =<< async (readableTerms ct $ kindTerms community links)))
    unavailable :: Text -> IO ResponseReceived
    unavailable why = logWarn ("GET /api/name: a chain read failed: " <> why) >> respond (refusalResponse NRProviderUnavailable)

signHandler :: Contracts -> Text -> Request -> Respond -> IO ResponseReceived
signHandler ct hashText req respond = case (LabelHash . unHex32 <$> strDecode (encodeUtf8 hashText), queryOwner) of
  (Right lh, Just owner) ->
    readToSign ct "a signing read" owner lh >>= \case
      toSign@TSRead {} -> respond $ jsonResponse status200 toSign
      TSUnread -> respond $ refusalResponse NRNameCheckUnavailable
      TSUnknown {} -> respond $ refusalResponse NRInternal
  _ -> respond $ refusalResponse NRBadRequest
  where
    queryOwner = join (lookup "owner" $ queryString req) >>= eitherToMaybe . parseChecksumAddress . decodeLatin1

-- | Nothing unless @length@ is a decimal integer in the label's bounds.
queryLength :: Request -> Maybe NameLength
queryLength req = join (lookup "length" $ queryString req) >>= eitherToMaybe . parseAll (boundedDecimal 0 maxBound) >>= nameLength
{-# INLINE queryLength #-}

searchAnswer :: NamesConfig -> DBStore -> Profiles -> IO UTCTime -> LabelHash -> CommunityName -> Either NameFound (RegisteredName, Maybe NameRecords) -> IO Response
searchAnswer cfg@NamesConfig {nRecordEditsPerYear} st ps clock lh community f = do
  found <- either pure registered f
  pure $ jsonResponse status200 SearchAnswer {found, community = communityOf cfg lh community}
  where
    registered (RegisteredName {rnOwner, rnResolver, rnExpiresAt, rnGracePeriod}, records_) = do
      entities <- maybe (pure []) (recordEntities ps) records_
      -- only a name on the default resolver is edited here
      records <- case records_ of
        Just NameRecords {rdContact, rdChannel, rdNonce} -> (\edits -> RROwn {contact = rdContact, channel = rdChannel, nonce = rdNonce, edits}) <$> editsLeft
        Nothing -> pure RROther
      pure NFRegistered {owner = rnOwner, resolver = rnResolver, expiresAt = rnExpiresAt, gracePeriod = rnGracePeriod, entities, records}
    editsLeft = clock >>= \now -> withTransaction st $ \db -> nameEditsLeft db nRecordEditsPerYear lh now

-- | Contact entities first. A record may hold several links joined as the app joins them; a value that is not
-- a short link of its record's kind makes no entity, and neither does a link past the first few of its kind.
recordEntities :: Profiles -> NameRecords -> IO [Entity]
recordEntities ps NameRecords {rdContact, rdChannel} =
  mapConcurrently (uncurry $ linkEntity ps) $ recordLinks LKContact rdContact <> recordLinks LKChannel rdChannel

recordLinks :: LinkKind -> Text -> [(LinkKind, ConnShortLink 'CMContact)]
recordLinks kind = take maxEntitiesPerKey . filter ((kind ==) . fst) . mapMaybe (nameLink . T.strip) . T.splitOn linkSeparator
{-# INLINE recordLinks #-}

linkSeparator :: Text
linkSeparator = ";"

-- | The links of a record beyond these are not fetched, so a record cannot grow a search's fetches and answer.
maxEntitiesPerKey :: Int
maxEntitiesPerKey = 5

-- | A link whose profile cannot be read is still a valid link: only its kind decides.
previewHandler :: Profiles -> Request -> Respond -> IO ResponseReceived
previewHandler ps req respond =
  readBoundedBody maxBodyBytes req >>= \case
    Just body | Just (J.Object o) <- J.decode body -> case JT.parseEither (.: "link") o of
      Right link | Just (kind, sl) <- nameLink link -> respond . jsonResponse status200 . J.toJSON =<< linkPreview ps kind sl
      _ -> respond $ refusalResponse $ NRInvalidLink Nothing
    _ -> respond $ refusalResponse NRBadRequest

-- | The text of either current set of terms, by its hash, with its link; any other hash answers not_found.
termsHandler :: Contracts -> Text -> Request -> Respond -> IO ResponseReceived
termsHandler ct hashText _ respond = case strDecode $ encodeUtf8 hashText of
  Left _ -> respond $ refusalResponse NRBadRequest
  Right h ->
    termsLinks ct >>= \case
      Left e -> logWarn ("GET /api/terms: a chain read failed: " <> tshow e) >> respond (refusalResponse NRProviderUnavailable)
      Right (general, community) -> case find ((h ==) . tmHash) $ catMaybes [general, community] of
        Nothing -> respond $ refusalResponse NRNotFound
        Just t@Terms {tmLink} ->
          termsText ct t >>= \case
            Right text -> respond $ jsonResponse status200 TermsText {link = tmLink, text}
            Left (TRWait seconds) -> respond $ refusalResponse $ NRTermsUnavailable $ Just seconds
