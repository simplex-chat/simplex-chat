{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module StoreService.Sanctions
  ( Sanctions (..),
    SanctionsList (..),
    ListedHash (..),
    ListedAddress (..),
    Screening (..),
    parseSanctions,
    newSanctions,
    screenOwner,
    sanctionsPass,
    runSanctionsReads,
  )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar, readTVarIO, writeTVar)
import qualified Control.Exception as E
import Control.Logger.Simple (logError, logWarn)
import Control.Monad (forM_, forever)
import qualified Data.ByteArray.Encoding as BAE
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import qualified Data.Text.IO as TIO
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)
import Simplex.Messaging.Eth.Address (Address, unAddress)
import Simplex.Messaging.Util (catchOwn', tshow)
import System.Directory (getModificationTime)

data ListedHash
  = LHEvm ByteString
  | LHBtc ByteString
  deriving (Eq, Ord, Show)

data ListedAddress = ListedAddress {laAddress :: Text, laEntries :: Text}
  deriving (Eq, Show)

data SanctionsList = SanctionsList
  { slSources :: [(Text, UTCTime)],
    slHashes :: Map ListedHash [ListedAddress]
  }
  deriving (Eq, Show)

data Sanctions = Sanctions
  { sFile :: FilePath,
    sList :: TVar SanctionsList,
    sFileTime :: TVar (Maybe UTCTime),
    sAlerted :: TVar (Set Text)
  }

data Screening = Screened (Maybe UTCTime) | Listed [ListedAddress]
  deriving (Eq, Show)

data ListLine = LLSource Text UTCTime | LLAddress ListedHash ListedAddress | LLBlank

parseSanctions :: Text -> Either String SanctionsList
parseSanctions = fmap collect . mapM listLine . zip [1 :: Int ..] . T.lines
  where
    collect ls =
      SanctionsList
        { slSources = [(source, at) | LLSource source at <- ls],
          slHashes = M.fromListWith (flip (<>)) [(h, [a]) | LLAddress h a <- ls]
        }
    listLine (n, l)
      | T.null (T.strip l) = Right LLBlank
      | otherwise = either (\e -> Left $ "line " <> show n <> ": " <> e) Right $ case T.splitOn "\t" l of
          [h, laAddress, laEntries] -> (\lh -> LLAddress lh ListedAddress {laAddress, laEntries}) <$> listedHash h
          _ -> case T.words l of
            ["#", source, at, _] -> maybe (Left "a source line without an ISO 8601 time") (Right . LLSource source) $ iso8601ParseM (T.unpack at)
            _ -> Left "neither a source line nor a hash, an address and its entries"
    listedHash t = case T.breakOn ":" t of
      ("evm", h) -> LHEvm <$> hexOf (== 20) (T.drop 1 h)
      ("btc", h) -> LHBtc <$> hexOf (\n -> n >= 2 && n <= 40) (T.drop 1 h)
      _ -> Left "a hash other than evm: or btc:"
    hexOf valid h = case BAE.convertFromBase BAE.Base16 (encodeUtf8 h) of
      Right (b :: ByteString) | valid (B.length b) -> Right b
      _ -> Left "a hash of another length or not hex"

newSanctions :: Maybe FilePath -> IO (Maybe Sanctions)
newSanctions = mapM $ \sFile -> do
  s <- (\sList sFileTime sAlerted -> Sanctions {sFile, sList, sFileTime, sAlerted}) <$> newTVarIO (SanctionsList [] M.empty) <*> newTVarIO Nothing <*> newTVarIO S.empty
  readChanged s >>= mapM_ logWarn
  pure s

screenOwner :: Maybe Sanctions -> Address -> IO Screening
screenOwner sanctions owner = case sanctions of
  Nothing -> pure $ Screened Nothing
  Just Sanctions {sList} -> do
    SanctionsList {slSources, slHashes} <- readTVarIO sList
    pure $ case M.lookup (LHEvm $ unAddress owner) slHashes of
      Just listed -> Listed listed
      Nothing -> Screened $ if null slSources then Nothing else Just $ minimum $ map snd slSources
{-# INLINE screenOwner #-}

sanctionsPass :: Sanctions -> (Text -> IO ()) -> IO ()
sanctionsPass s@Sanctions {sFile, sList, sAlerted} report = do
  unread <- readChanged s
  now <- getCurrentTime
  SanctionsList {slSources} <- readTVarIO sList
  let old = [T.concat ["sanctions: the ", source, " list was read at ", T.pack (iso8601Show at), ", more than 2 days ago; sales continue"] | (source, at) <- slSources, diffUTCTime now at > maxListAge]
      none = ["sanctions: no list is read from " <> T.pack sFile <> ", so no wallet is screened; sales continue" | null slSources]
      problems = maybe id (:) unread $ old <> none
  new <- atomically $ do
    seen <- readTVar sAlerted
    writeTVar sAlerted $ S.fromList problems
    pure $ filter (`S.notMember` seen) problems
  forM_ new $ \alert -> logWarn alert >> report alert

runSanctionsReads :: Sanctions -> (Text -> IO ()) -> IO ()
runSanctionsReads s report = forever $ (sanctionsPass s report `catchOwn'` \e -> logError ("sanctions: the pass failed; the next pass will run: " <> tshow e)) >> threadDelay passInterval

readChanged :: Sanctions -> IO (Maybe Text)
readChanged Sanctions {sFile, sList, sFileTime} =
  E.try (getModificationTime sFile) >>= \case
    Left (e :: E.IOException) -> pure $ Just $ "sanctions: " <> file <> " cannot be read, so the last list read is kept: " <> tshow e
    Right modified ->
      readTVarIO sFileTime >>= \case
        Just seen | seen == modified -> pure Nothing
        _ ->
          E.try (TIO.readFile sFile) >>= \case
            Left (e :: E.IOException) -> pure $ Just $ "sanctions: " <> file <> " cannot be read, so the last list read is kept: " <> tshow e
            Right text -> case parseSanctions text of
              Left e -> pure $ Just $ "sanctions: " <> file <> " is malformed, so the last list read is kept: " <> T.pack e
              Right l -> Nothing <$ atomically (writeTVar sList l >> writeTVar sFileTime (Just modified))
  where
    file = T.pack sFile

maxListAge :: NominalDiffTime
maxListAge = 2 * 86400

passInterval :: Int
passInterval = 300 * 1000000
