{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module ModelTests where

import ChatClient (TestCC (..), testChat2, testChat3)
import ChatTests.DBUtils (TestParams)
import ChatTests.Utils (aliceProfile, bobProfile, c_chat_model_pass_begin, c_chat_model_pass_end, c_chat_model_unobserve, cathProfile, connectUsers, it, modelObserve, modelPass, modelSubsTotal, modelZonedPass, peekSubsTotal, shouldEventuallyReturn, startWithModel, withModelStore, writeApiFixture, (##>), (<##), (<###))
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, concurrently_, poll, wait, withAsync)
import Control.Concurrent.STM (TVar, atomically, check, modifyTVar', newTVarIO, readTVar, readTVarIO, retry, stateTVar, writeTVar)
import Control.Exception (bracket_, throwIO)
import Control.Monad (forM, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask, runReaderT)
import Data.Aeson ((.=))
import qualified Data.Aeson as J
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Unsafe as BU
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing)
import qualified Data.Set as S
import Data.Text.Encoding (decodeLatin1)
import Data.Word (Word32, Word8)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek, peekByteOff)
import Simplex.Chat.Controller (ChatController (..), CoreUI (..), ownInitialData, ownSubsTotals)
import Simplex.Chat.Model (startModel, stopModel)
import Simplex.Core.Interface.Types (CoreApi (..), CoreEvents (..), InitialData (..), SubsTotal (..), Zone)
import Simplex.Core.UI.Model
import Simplex.Messaging.Agent.Client (SMPServerSubs (..))
import Simplex.Messaging.Agent.Protocol (UserId)
import Test.Hspec hiding (it)
import qualified Test.Hspec as Hspec

modelTests :: Spec
modelTests = do
  Hspec.it "counts the active user and the users without a view password" $ do
    let hidden = M.fromList [(1, False), (2, True), (3, False), (4, True)]
    countedUserIds (Just 2) hidden `shouldBe` S.fromList [1, 2, 3]
    countedUserIds (Just 1) hidden `shouldBe` S.fromList [1, 3]
    countedUserIds Nothing hidden `shouldBe` S.fromList [1, 3]
  describe "put" $
    Hspec.it "writes the totals with zero padding, drops an equal write, waits while the cell is read, and writes the zone" testPutSubsTotal
  describe "app fixtures" $
    Hspec.it "subscription totals recorded for the apps" testSubsTotalFixture
  describe "core-ui" $ do
    Hspec.it "applies a zone's events that arrive before its initial data after it" testEventsBeforeInitialData
    Hspec.it "writes the shown zone's totals from its state at a switch, requesting each zone's initial data once" testShownZoneSwitch
    Hspec.it "repeats a failed request after a pause" testRequestRetried
    Hspec.it "ends a zone's loop at the zone's end, and requests its initial data again when it starts again" testZoneRestart

modelChatTests :: SpecWith TestParams
modelChatTests = around_ withModelStore $ describe "writer" $ do
  it "updates the totals when subscriptions change" testModelSubsTotal
  it "runs one writer in a process" testOneWriter
  it "ends after a batch fails, and a restart runs it again" testWriterError
  it "runs one model after two starts at once, and none after the stop" testConcurrentStart

testModelSubsTotal :: HasCallStack => TestParams -> IO ()
testModelSubsTotal =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    startWithModel alice
    connectUsers alice bob
    t <- agentSubsTotal alice
    ssActive (subs t) `shouldBe` 1
    modelSubsTotal `shouldEventuallyReturn` Just (Nothing, t)
    alice ##> "/d bob"
    alice <## "bob: contact is deleted"
    bob <## "alice (Alice) deleted contact with you"
    (fmap (ssActive . subs . snd) <$> modelSubsTotal) `shouldEventuallyReturn` Just 0

testOneWriter :: HasCallStack => TestParams -> IO ()
testOneWriter =
  testChat3 aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    startWithModel alice
    t <- agentSubsTotal alice
    modelSubsTotal `shouldEventuallyReturn` Just (Nothing, t)
    c_chat_model_open rootTypeCount `shouldReturn` (-1)
    startWithModel bob
    modelRunning bob `shouldEventuallyReturn` False
    connectUsers alice bob
    connectUsers bob cath
    alice ##> "/_stop"
    alice <## "chat stopped"
    bob ##> "/_stop"
    bob <## "chat stopped"
    bob ##> "/_start main=on model=on"
    bob <### ["chat started", "subscribed 2 connections on server localhost"]
    t' <- agentSubsTotal bob
    ssActive (subs t') `shouldBe` 2
    modelSubsTotal `shouldEventuallyReturn` Just (Nothing, t')
    modelRunning bob `shouldReturn` True

testWriterError :: HasCallStack => TestParams -> IO ()
testWriterError =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    startWithModel alice
    t <- agentSubsTotal alice
    modelSubsTotal `shouldEventuallyReturn` Just (Nothing, t)
    c_chat_model_close
    connectUsers alice bob
    modelRunning alice `shouldEventuallyReturn` False
    modelStarted alice `shouldReturn` True
    alice ##> "/_stop"
    alice <## "chat stopped"
    alice ##> "/_start main=on model=on"
    alice <### ["chat started", "subscribed 1 connections on server localhost"]
    t' <- agentSubsTotal alice
    ssActive (subs t') `shouldBe` 1
    modelSubsTotal `shouldEventuallyReturn` Just (Nothing, t')

testConcurrentStart :: HasCallStack => TestParams -> IO ()
testConcurrentStart =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    let cc = chatController alice
    connectUsers alice bob
    concurrently_ (runReaderT startModel cc) (runReaderT startModel cc)
    t <- agentSubsTotal alice
    modelSubsTotal `shouldEventuallyReturn` Just (Nothing, t)
    modelRunning alice `shouldReturn` True
    stopModel cc
    modelStarted alice `shouldReturn` False
    c_chat_model_open rootTypeCount `shouldReturn` 0
    c_chat_model_close

agentSubsTotal :: TestCC -> IO SubsTotal
agentSubsTotal TestCC {chatController = cc} = atomically $ countedSubsTotal <$> ownInitialData cc <*> ownSubsTotals cc

modelStarted :: TestCC -> IO Bool
modelStarted TestCC {chatController = ChatController {coreUI}} = isJust <$> readTVarIO coreUI

modelRunning :: TestCC -> IO Bool
modelRunning TestCC {chatController = ChatController {coreUI}} =
  readTVarIO coreUI >>= \case
    Just CoreUI {uiRunner} -> isNothing <$> poll uiRunner
    Nothing -> pure False

passOpen :: IO [Word32]
passOpen = alloca $ \readsPtr -> alloca $ \countPtr -> do
  _ <- c_chat_model_pass_begin readsPtr countPtr
  n <- peek countPtr
  rp <- peek readsPtr
  mapM (\i -> peekByteOff (castPtr rp :: Ptr Word8) (24 * i)) [0 .. fromIntegral n - 1]

testPutSubsTotal :: IO ()
testPutSubsTotal = withOpenStore $ do
  let t = SubsTotal (SMPServerSubs 3 1) True
  writeSubsTotal 0 Nothing t
  (0, [(_, Just b)]) <- modelObserve typeSubsTotal
  B.length b `shouldBe` 24
  B.drop 17 b `shouldBe` B.replicate 7 0
  BU.unsafeUseAsCString b (peekSubsTotal . castPtr) `shouldReturn` t
  writeSubsTotal 0 Nothing t
  modelPass `shouldReturn` (0, [])
  writeSubsTotal 0 Nothing t {hasSession = False}
  passOpen `shouldReturn` [typeSubsTotal]
  c_chat_model_put_subs_total 0 3 1 1 0 `shouldReturn` 0
  retrying <- async $ writeSubsTotal 0 Nothing t
  threadDelay 200000
  poll retrying >>= (`shouldSatisfy` isNothing)
  c_chat_model_pass_end 1
  wait retrying
  (0, [(_, Just b')]) <- modelPass
  BU.unsafeUseAsCString b' (peekSubsTotal . castPtr) `shouldReturn` t
  writeSubsTotal 0 (Just 7) t
  modelZonedPass `shouldReturn` (0, [(typeSubsTotal, 7, Just b')])
  c_chat_model_unobserve typeSubsTotal 0 `shouldReturn` 0

testSubsTotalFixture :: IO ()
testSubsTotalFixture = withOpenStore $ do
  let values = [SubsTotal (SMPServerSubs 3 1) True, SubsTotal (SMPServerSubs 5 0) True, SubsTotal (SMPServerSubs 0 2) False]
  modelObserve typeSubsTotal `shouldReturn` (0, [(typeSubsTotal, Nothing)])
  blocks <- forM values $ \t -> do
    writeSubsTotal 0 Nothing t
    (0, [(_, Just b)]) <- modelPass
    pure b
  mapM (\b -> BU.unsafeUseAsCString b (peekSubsTotal . castPtr)) blocks `shouldReturn` values
  c_chat_model_unobserve typeSubsTotal 0 `shouldReturn` 0
  writeApiFixture "model/subs-total" [] $
    [ "values" .= [J.object ["json" .= J.object ["subs" .= subs, "hasSession" .= hasSession], "block" .= base64 b] | (SubsTotal {subs, hasSession}, b) <- zip values blocks]
    ]
  where
    base64 = decodeLatin1 . B64.encode

testEventsBeforeInitialData :: IO ()
testEventsBeforeInitialData = withModelStore $ do
  ui <- newUIController
  core <- newFakeCore
  withAsync (runReaderT (runReaderT runUI ui) core) $ \_ -> do
    atomically $ do
      onUserHidden ui Nothing 2 True
      onActiveUser ui Nothing (Just 1)
    answerZone core Nothing (InitialData (Just 2) (M.fromList [(1, False), (2, False)])) (M.fromList [(1, total 3), (2, total 5)])
    modelSubsTotal `shouldEventuallyReturn` Just (Nothing, total 3)

testShownZoneSwitch :: IO ()
testShownZoneSwitch = withModelStore $ do
  ui <- newUIController
  core@FakeCore {initialRequests} <- newFakeCore
  let users = InitialData (Just 1) (M.fromList [(1, False)])
  answerZone core Nothing users (M.fromList [(1, total 3)])
  answerZone core (Just 7) users (M.fromList [(1, total 5)])
  withAsync (runReaderT (runReaderT runUI ui) core) $ \_ -> do
    modelSubsTotal `shouldEventuallyReturn` Just (Nothing, total 3)
    atomically $ onZoneStarted ui (Just 7) >> onShownZone ui (Just 7)
    modelSubsTotal `shouldEventuallyReturn` Just (Just 7, total 5)
    atomically $ onShownZone ui Nothing
    modelSubsTotal `shouldEventuallyReturn` Just (Nothing, total 3)
    atomically $ onShownZone ui (Just 7)
    modelSubsTotal `shouldEventuallyReturn` Just (Just 7, total 5)
    readTVarIO initialRequests `shouldReturn` M.fromList [(Nothing, 1), (Just 7, 1)]

testRequestRetried :: IO ()
testRequestRetried = withModelStore $ do
  ui <- newUIController
  core@FakeCore {failures, initialRequests} <- newFakeCore
  atomically $ writeTVar failures 1
  answerZone core Nothing (InitialData (Just 1) (M.fromList [(1, False)])) (M.fromList [(1, total 3)])
  withAsync (runReaderT (runReaderT runUI ui) core) $ \_ -> do
    modelSubsTotal `shouldEventuallyReturn` Just (Nothing, total 3)
    readTVarIO initialRequests `shouldReturn` M.fromList [(Nothing, 2)]

testZoneRestart :: IO ()
testZoneRestart = withModelStore $ do
  ui <- newUIController
  core@FakeCore {initialRequests, subsRequests} <- newFakeCore
  let users = InitialData (Just 1) (M.fromList [(1, False)])
  answerZone core Nothing users (M.fromList [(1, total 3)])
  answerZone core (Just 7) users (M.fromList [(1, total 5)])
  withAsync (runReaderT (runReaderT runUI ui) core) $ \_ -> do
    atomically $ onZoneStarted ui (Just 7) >> onShownZone ui (Just 7)
    modelSubsTotal `shouldEventuallyReturn` Just (Just 7, total 5)
    atomically $ onZoneEnded ui (Just 7) >> onShownZone ui Nothing
    modelSubsTotal `shouldEventuallyReturn` Just (Nothing, total 3)
    threadDelay 100000
    requested <- M.lookup (Just 7) <$> readTVarIO subsRequests
    answerZone core (Just 7) users (M.fromList [(1, total 6)])
    threadDelay 300000
    M.lookup (Just 7) <$> readTVarIO subsRequests `shouldReturn` requested
    atomically $ onZoneStarted ui (Just 7) >> onShownZone ui (Just 7)
    modelSubsTotal `shouldEventuallyReturn` Just (Just 7, total 6)
    readTVarIO initialRequests `shouldReturn` M.fromList [(Nothing, 1), (Just 7, 2)]

data FakeCore = FakeCore
  { answers :: TVar (Map Zone (InitialData, Map UserId SubsTotal)),
    failures :: TVar Int,
    initialRequests :: TVar (Map Zone Int),
    subsRequests :: TVar (Map Zone Int)
  }

instance CoreApi (ReaderT FakeCore IO) where
  initialData zone = do
    FakeCore {answers, failures, initialRequests} <- ask
    liftIO $ do
      failed <- atomically $ do
        modifyTVar' initialRequests $ M.insertWith (+) zone 1
        stateTVar failures $ \n -> (n > 0, max 0 $ n - 1)
      when failed $ throwIO $ userError "initial data failed"
      atomically $ M.lookup zone <$> readTVar answers >>= maybe retry (pure . fst)
  userSubsTotals zone known = do
    FakeCore {answers, subsRequests} <- ask
    liftIO . atomically $ do
      totals <- M.lookup zone <$> readTVar answers >>= maybe retry (pure . snd)
      check $ totals /= known
      totals <$ modifyTVar' subsRequests (M.insertWith (+) zone 1)

newFakeCore :: IO FakeCore
newFakeCore = FakeCore <$> newTVarIO M.empty <*> newTVarIO 0 <*> newTVarIO M.empty <*> newTVarIO M.empty

answerZone :: FakeCore -> Zone -> InitialData -> Map UserId SubsTotal -> IO ()
answerZone FakeCore {answers} zone d totals = atomically $ modifyTVar' answers $ M.insert zone (d, totals)

total :: Int -> SubsTotal
total n = SubsTotal (SMPServerSubs n 0) True

withOpenStore :: IO a -> IO a
withOpenStore = withModelStore . bracket_ (c_chat_model_open rootTypeCount `shouldReturn` 0) c_chat_model_close
