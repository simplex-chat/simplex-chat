{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}

module Simplex.Core.UI.Model
  ( UIController,
    UIM,
    newUIController,
    runUI,
    RootType (..),
    rootTypeId,
    typeSubsTotal,
    rootTypeCount,
    countedSubsTotal,
    countedUserIds,
    writeSubsTotal,
    c_chat_model_open,
    c_chat_model_close,
    c_chat_model_put_subs_total,
  )
where

import Control.Concurrent.STM (retry)
import Control.Logger.Simple (logError)
import Control.Monad (forever, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask, lift)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Word (Word32)
import Foreign.C.Types (CInt (..))
import Language.Haskell.TH.Syntax (ForeignSrcLang (LangC), addDependentFile, addForeignFilePath)
import Simplex.Core.Interface.Types
import Simplex.Messaging.Agent.Client (SMPServerSubs (..))
import Simplex.Messaging.Agent.Protocol (UserId)
import Simplex.Messaging.Agent.RetryInterval (RetryInterval (..), withRetryInterval)
import Simplex.Messaging.TMap (TMap)
import qualified Simplex.Messaging.TMap as TM
import Simplex.Messaging.Util (tshow, unlessM)
import UnliftIO (MonadUnliftIO, async, race_, uninterruptibleCancel)
import UnliftIO.Concurrent (threadDelay)
import qualified UnliftIO.Exception as E
import UnliftIO.STM

$( do
     addForeignFilePath LangC "src/core-ui/Simplex/Core/UI/Model/chat_model.c"
     mapM_ addDependentFile ["src/core-ui/Simplex/Core/UI/Model/chat_model.c", "src/core-ui/Simplex/Core/UI/Model/chat_model.h"]
     pure []
 )

data UIController = UIController
  { zones :: TMap Zone (TVar ZoneState),
    shownZone :: TVar Zone
  }

data ZoneState = ZoneState
  { users :: ZoneUsers,
    userSubs :: Maybe (Map UserId SubsTotal)
  }

data ZoneUsers
  = ZUStarting (InitialData -> InitialData)
  | ZUKnown InitialData

type UIM m = ReaderT UIController m

instance CoreEvents UIController where
  onActiveUser ui zone activeUserId = changeUsers ui zone $ \d -> d {activeUserId}
  onUserHidden ui zone userId hidden = changeUsers ui zone $ \d@InitialData {hiddenUsers} -> d {hiddenUsers = M.insert userId hidden hiddenUsers}
  onUserDeleted ui zone userId = changeUsers ui zone $ \d@InitialData {hiddenUsers} -> d {hiddenUsers = M.delete userId hiddenUsers}
  onZoneStarted UIController {zones} zone = unlessM (TM.member zone zones) $ TM.insertM zone (newTVar newZone) zones
  onZoneEnded UIController {zones} zone = TM.delete zone zones
  onShownZone UIController {shownZone} = writeTVar shownZone

newUIController :: IO UIController
newUIController = do
  zones <- newTVarIO . M.singleton Nothing =<< newTVarIO newZone
  shownZone <- newTVarIO Nothing
  pure UIController {zones, shownZone}

newZone :: ZoneState
newZone = ZoneState {users = ZUStarting id, userSubs = Nothing}

changeUsers :: UIController -> Zone -> (InitialData -> InitialData) -> STM ()
changeUsers UIController {zones} zone change = TM.lookup zone zones >>= mapM_ (\v -> modifyTVar' v $ \s@ZoneState {users} -> s {users = changed users})
  where
    changed = \case
      ZUStarting changes -> ZUStarting (change . changes)
      ZUKnown d -> ZUKnown (change d)

runUI :: CoreApi m => UIM m ()
runUI = E.bracket (liftIO $ c_chat_model_open rootTypeCount) closeStore $ \case
  0 -> race_ runZones writeShownTotals
  -1 -> logError "chat model is open by another controller"
  r -> logError $ "chat model has another count of types: " <> tshow r
  where
    closeStore r = when (r == 0) $ liftIO c_chat_model_close

runZones :: CoreApi m => UIM m ()
runZones = do
  UIController {zones} <- ask
  loops <- newTVarIO M.empty
  let cancelLoops = mapM_ (uninterruptibleCancel . snd)
      updateLoops = E.mask $ \restore -> do
        (ended, started) <- restore . atomically $ do
          zs <- readTVar zones
          ls <- readTVar loops
          let ended = M.filterWithKey (\zone (v, _) -> M.lookup zone zs /= Just v) ls
              started = zs `M.difference` (ls `M.difference` ended)
          when (M.null ended && M.null started) retry
          pure (ended, started)
        cancelLoops ended
        ls' <- M.traverseWithKey (\zone v -> (v,) <$> async (restore $ runZone zone v)) started
        atomically $ modifyTVar' loops $ \ls -> ls' <> (ls `M.difference` ended)
  forever updateLoops `E.finally` (readTVarIO loops >>= cancelLoops)

runZone :: CoreApi m => Zone -> TVar ZoneState -> UIM m ()
runZone zone v = do
  d <- retried . lift $ initialData zone
  atomically $ modifyTVar' v $ \s@ZoneState {users} -> s {users = knownUsers d users}
  forever $ do
    known <- fromMaybe M.empty . userSubs <$> readTVarIO v
    totals <- retried . lift $ userSubsTotals zone known
    atomically $ modifyTVar' v $ \s -> s {userSubs = Just totals}
    threadDelay 100000
  where
    knownUsers d = \case
      ZUStarting changes -> ZUKnown (changes d)
      ZUKnown _ -> ZUKnown d

retried :: MonadUnliftIO m => m a -> m a
retried action = withRetryInterval requestRetryInterval $ \_ loop ->
  E.tryAny action >>= \case
    Right r -> pure r
    Left e -> logError ("chat model request failed: " <> tshow e) >> loop

requestRetryInterval :: RetryInterval
requestRetryInterval = RetryInterval {initialInterval = 1000000, increaseAfter = 0, maxInterval = 32000000}

writeShownTotals :: MonadUnliftIO m => UIM m ()
writeShownTotals = do
  UIController {zones, shownZone} <- ask
  let shownTotals last_ = do
        zone <- readTVar shownZone
        TM.lookup zone zones >>= maybe retry readTVar >>= \case
          ZoneState {users = ZUKnown d, userSubs = Just totals} -> do
            let shown = (zone, countedSubsTotal d totals)
            when (Just shown == last_) retry
            pure shown
          _ -> retry
      writeNext last_ = do
        shown@(zone, total) <- atomically $ shownTotals last_
        liftIO $ writeSubsTotal 0 zone total
        expired <- registerDelay 100000
        atomically $ (readTVar expired >>= checkSTM) `orElse` (readTVar shownZone >>= checkSTM . (/= zone))
        writeNext (Just shown)
  writeNext Nothing `E.catch` \(e :: E.SomeException) -> logError ("chat model writer stopped: " <> tshow e)

countedSubsTotal :: InitialData -> Map UserId SubsTotal -> SubsTotal
countedSubsTotal InitialData {activeUserId, hiddenUsers} totals =
  M.foldl' addSubsTotal (SubsTotal (SMPServerSubs 0 0) False) $ M.restrictKeys totals $ countedUserIds activeUserId hiddenUsers
  where
    addSubsTotal (SubsTotal (SMPServerSubs a p) s) (SubsTotal (SMPServerSubs a' p') s') = SubsTotal (SMPServerSubs (a + a') (p + p')) (s || s')

countedUserIds :: Maybe UserId -> Map UserId Bool -> Set UserId
countedUserIds activeId = maybe id S.insert activeId . M.keysSet . M.filter not

writeSubsTotal :: Int64 -> Zone -> SubsTotal -> IO ()
writeSubsTotal eid zone SubsTotal {subs = SMPServerSubs {ssActive, ssPending}, hasSession} = tryPut 1000
  where
    tryPut pause = do
      r <- c_chat_model_put_subs_total eid (fromIntegral ssActive) (fromIntegral ssPending) (if hasSession then 1 else 0) (fromMaybe 0 zone)
      when (r < 0) $ E.throwIO $ userError $ "chat_model_put_subs_total returned " <> show r
      when (r == 0) $ threadDelay pause >> tryPut (min 16000 $ 2 * pause)

data RootType = RTSubsTotal
  deriving (Eq, Show, Enum, Bounded)

rootTypeId :: RootType -> Word32
rootTypeId = \case
  RTSubsTotal -> typeSubsTotal

foreign import capi "chat_model.h value CHAT_MODEL_TYPE_SUBS_TOTAL" typeSubsTotal :: Word32

foreign import capi "chat_model.h value CHAT_MODEL_TYPE_COUNT" rootTypeCount :: Word32

foreign import ccall unsafe "chat_model_open" c_chat_model_open :: Word32 -> IO CInt

foreign import ccall unsafe "chat_model_close" c_chat_model_close :: IO ()

foreign import capi safe "chat_model.h chat_model_put_subs_total" c_chat_model_put_subs_total :: Int64 -> Int64 -> Int64 -> CInt -> Int64 -> IO CInt
