{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module ModelTests where

import ChatClient (TestCC (..), testChat2, testChat3)
import ChatTests.DBUtils (TestParams)
import ChatTests.Utils (aliceProfile, bobProfile, c_chat_model_pass_begin, c_chat_model_pass_end, c_chat_model_unobserve, cathProfile, connectUsers, it, modelObserve, modelPass, modelSubsTotal, modelZonedPass, peekSubsTotal, shouldEventuallyReturn, startWithModel, withModelStore, writeApiFixture, (##>), (<##), (<###))
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, asyncBound, poll, wait, withAsync)
import Control.Concurrent.STM (TVar, atomically, check, modifyTVar', newTVarIO, readTVar, readTVarIO, retry, stateTVar, writeTVar)
import Control.Exception (bracket_, throwIO)
import Control.Monad (foldM_, forM, forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask, runReaderT)
import Data.Aeson ((.=))
import qualified Data.Aeson as J
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.Functor (($>))
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Set as S
import Data.Text.Encoding (decodeLatin1)
import Data.Word (Word32, Word64, Word8)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca, allocaBytesAligned)
import Foreign.Marshal.Array (withArray)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (peek, peekByteOff, pokeByteOff)
import Simplex.Chat.Controller (ChatController (..), CoreUI (..), ownInitialData, ownSubsTotals)
import Simplex.Chat.Remote.Types (RemoteHostId)
import Simplex.Core.Interface.Types (CoreApi (..), CoreEvents (..), InitialData (..), SubsTotal (..), Zone)
import Simplex.Core.UI.Model
import Simplex.Messaging.Agent.Client (SMPServerSubs (..))
import Simplex.Messaging.Agent.Protocol (UserId)
import Test.Hspec hiding (it)
import qualified Test.Hspec as Hspec
#if defined(linux_HOST_OS)
import Foreign.C.Types (CSize (..))
import System.Posix.Types (CSsize (..))
#endif

modelTests :: Spec
modelTests = do
  Hspec.it "counts the active user and the users without a view password" $ do
    let hidden = M.fromList [(1, False), (2, True), (3, False), (4, True)]
    countedUserIds (Just 2) hidden `shouldBe` S.fromList [1, 2, 3]
    countedUserIds (Just 1) hidden `shouldBe` S.fromList [1, 3]
    countedUserIds Nothing hidden `shouldBe` S.fromList [1, 3]
  describe "cell" $ do
    Hspec.it "a write begins only while R is clear, and its end sets C and returns O" testWriteBeginEnd
    Hspec.it "a read of a cell being written waits, and a pass after the write decodes it" testReadDeferred
    Hspec.it "a batch stops at a busy cell: the cells before it are written, the rest are not" testBatchStopsAtBusyCell
    Hspec.it "a waiting read of a cell no view observes ends without decoding" testUnobserveDeferred
    Hspec.it "stopping rendering ends the waiting reads and keeps C, and no read waits until rendering resumes" testStopRendering
    Hspec.it "refuses a batch with a write of 0 bytes, over 32 KiB or of an unknown cell, before any write" testInvalidWrites
    Hspec.it "a view's observe reads the cell at once, whatever C is" testObserveReads
    Hspec.it "O is kept while any view observes, and a stop at a count of 0 is refused" testObserversCount
    Hspec.it "a view observes before the store opens" testObserveBeforeOpen
    Hspec.it "an equal write changes nothing, a delete reads as absent, and a write of another zone is read with its zone" testEqualWriteAndDelete
    Hspec.it "reads left undecoded keep C, and the next pass begins with them" testPassEndDecoded
    Hspec.it "a writer and the main thread never see a torn value" testConcurrentWriterAndReader
#if defined(linux_HOST_OS)
    Hspec.it "writes the eventfd only for a change of an observed cell" testWakeEventFd
#endif
  describe "put" $
    Hspec.it "writes the totals with zero padding, drops an equal write, retries a busy write with a doubling pause, and writes the zone" testPutSubsTotal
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
  it "writes the totals only when they change" testModelWritesOnChange
  it "runs one writer in a process" testOneWriter
  it "ends after a batch fails, and a restart runs it again" testWriterError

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

testModelWritesOnChange :: HasCallStack => TestParams -> IO ()
testModelWritesOnChange =
  testChat3 aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    startWithModel alice
    connectUsers alice bob
    t <- agentSubsTotal alice
    modelSubsTotal `shouldEventuallyReturn` Just (Nothing, t)
    n <- c_simplex_model_test_apply_count
    threadDelay 2000000
    c_simplex_model_test_apply_count `shouldReturn` n
    connectUsers alice cath
    ((> n) <$> c_simplex_model_test_apply_count) `shouldEventuallyReturn` True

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

agentSubsTotal :: TestCC -> IO SubsTotal
agentSubsTotal TestCC {chatController = cc} = atomically $ countedSubsTotal <$> ownInitialData cc <*> ownSubsTotals cc

modelStarted :: TestCC -> IO Bool
modelStarted TestCC {chatController = ChatController {coreUI}} = isJust <$> readTVarIO coreUI

modelRunning :: TestCC -> IO Bool
modelRunning TestCC {chatController = ChatController {coreUI}} =
  readTVarIO coreUI >>= \case
    Just CoreUI {uiRunner} -> isNothing <$> poll uiRunner
    Nothing -> pure False

stateW, stateR, stateC, stateO :: CInt
stateW = 1
stateR = 2
stateC = 4
stateO = 8

cellState :: Word32 -> IO CInt
cellState t = c_simplex_model_test_state t 0

put :: Word32 -> Int64 -> IO ()
put t n = applyWrites Nothing [MWPut t 0 (block n)] `shouldReturn` 1

readValues :: IO (CInt, [(Word32, Maybe Int64)])
readValues = valuesOf <$> modelPass

observeValues :: Word32 -> IO (CInt, [(Word32, Maybe Int64)])
observeValues t = valuesOf <$> modelObserve t

valuesOf :: (CInt, [(Word32, Maybe B.ByteString)]) -> (CInt, [(Word32, Maybe Int64)])
valuesOf (r, rs) = (r, [(t, fst . blockValues <$> b) | (t, b) <- rs])

zonedValues :: IO (CInt, [(Word32, Int64, Maybe Int64)])
zonedValues = (\(r, rs) -> (r, [(t, zone, fst . blockValues <$> b) | (t, zone, b) <- rs])) <$> modelZonedPass

passOpen :: IO [Word32]
passOpen = alloca $ \readsPtr -> alloca $ \countPtr -> do
  _ <- c_chat_model_pass_begin readsPtr countPtr
  n <- peek countPtr
  rp <- peek readsPtr
  mapM (\i -> peekByteOff (castPtr rp :: Ptr Word8) (24 * i)) [0 .. fromIntegral n - 1]

testWriteBeginEnd :: IO ()
testWriteBeginEnd = withOpenStore 1 $ do
  cellState 0 `shouldReturn` 0
  c_simplex_model_test_write_begin 0 0 `shouldReturn` 1
  cellState 0 `shouldReturn` stateW
  c_simplex_model_test_write_end 0 0 `shouldReturn` 0
  cellState 0 `shouldReturn` stateC
  observeValues 0 `shouldReturn` (0, [(0, Nothing)])
  cellState 0 `shouldReturn` stateO
  c_simplex_model_test_write_begin 0 0 `shouldReturn` 1
  c_simplex_model_test_write_end 0 0 `shouldReturn` 1
  cellState 0 `shouldReturn` (stateC + stateO)
  passOpen `shouldReturn` [0]
  cellState 0 `shouldReturn` (stateR + stateC + stateO)
  c_simplex_model_test_write_begin 0 0 `shouldReturn` 0
  c_chat_model_pass_end 1
  cellState 0 `shouldReturn` stateO

testReadDeferred :: IO ()
testReadDeferred = withOpenStore 1 $ do
  put 0 1
  observeValues 0 `shouldReturn` (0, [(0, Just 1)])
  c_simplex_model_test_write_begin 0 0 `shouldReturn` 1
  c_simplex_model_test_write_end 0 0 `shouldReturn` 1
  c_simplex_model_test_write_begin 0 0 `shouldReturn` 1
  readValues `shouldReturn` (1, [])
  cellState 0 `shouldReturn` (stateW + stateR + stateC + stateO)
  readValues `shouldReturn` (1, [])
  c_simplex_model_test_write_end 0 0 `shouldReturn` 1
  cellState 0 `shouldReturn` (stateR + stateC + stateO)
  c_simplex_model_test_write_begin 0 0 `shouldReturn` 0
  readValues `shouldReturn` (0, [(0, Just 1)])
  cellState 0 `shouldReturn` stateO

testBatchStopsAtBusyCell :: IO ()
testBatchStopsAtBusyCell = withOpenStore 3 $ do
  forM_ [0, 1, 2] $ \t -> put t 1
  forM_ [0, 1, 2] $ \t -> observeValues t `shouldReturn` (0, [(t, Just 1)])
  put 1 2
  passOpen `shouldReturn` [1]
  applyWrites Nothing [MWPut t 0 (block 3) | t <- [0, 1, 2]] `shouldReturn` 1
  c_chat_model_pass_end 1
  readValues `shouldReturn` (0, [(0, Just 3)])
  applyWrites Nothing [MWPut t 0 (block 3) | t <- [1, 2]] `shouldReturn` 2
  readValues `shouldReturn` (0, [(1, Just 3), (2, Just 3)])

testUnobserveDeferred :: IO ()
testUnobserveDeferred = withOpenStore 1 $ do
  put 0 1
  observeValues 0 `shouldReturn` (0, [(0, Just 1)])
  c_simplex_model_test_write_begin 0 0 `shouldReturn` 1
  observeValues 0 `shouldReturn` (1, [])
  c_chat_model_unobserve 0 0 `shouldReturn` 0
  c_chat_model_unobserve 0 0 `shouldReturn` 0
  cellState 0 `shouldReturn` (stateW + stateR)
  readValues `shouldReturn` (1, [])
  c_simplex_model_test_write_end 0 0 `shouldReturn` 0
  cellState 0 `shouldReturn` (stateR + stateC)
  readValues `shouldReturn` (0, [])
  cellState 0 `shouldReturn` stateC

testStopRendering :: IO ()
testStopRendering = withOpenStore 2 $ do
  forM_ [0, 1] $ \t -> do
    put t 1
    observeValues t `shouldReturn` (0, [(t, Just 1)])
    c_simplex_model_test_write_begin t 0 `shouldReturn` 1
    observeValues t `shouldReturn` (1, [])
  c_simplex_model_test_write_end 1 0 `shouldReturn` 1
  c_chat_model_set_rendering 0
  cellState 0 `shouldReturn` (stateW + stateO)
  cellState 1 `shouldReturn` (stateC + stateO)
  c_simplex_model_test_write_begin 1 0 `shouldReturn` 1
  readValues `shouldReturn` (0, [])
  cellState 1 `shouldReturn` (stateW + stateC + stateO)
  c_simplex_model_test_write_end 1 0 `shouldReturn` 1
  c_simplex_model_test_write_end 0 0 `shouldReturn` 1
  c_chat_model_set_rendering 1
  readValues `shouldReturn` (0, [(0, Just 1), (1, Just 1)])
  c_simplex_model_test_write_begin 0 0 `shouldReturn` 1
  c_simplex_model_test_write_end 0 0 `shouldReturn` 1
  c_simplex_model_test_write_begin 0 0 `shouldReturn` 1
  readValues `shouldReturn` (1, [])

testInvalidWrites :: IO ()
testInvalidWrites = withOpenStore 1 $ do
  let refused ws = applyWrites Nothing ws `shouldThrow` (== userError "chat_model_apply returned -1")
  refused [MWPut 0 0 B.empty]
  refused [MWPut 0 0 (B.replicate 32769 1)]
  refused [MWPut 0 1 (block 1)]
  refused [MWPut 1 0 (block 1)]
  refused [MWPut 0 0 (block 1), MWDelete 0 1]
  cellState 0 `shouldReturn` 0
  applyWrites Nothing [MWPut 0 0 (B.replicate 32768 1)] `shouldReturn` 1
  cellState 0 `shouldReturn` stateC

testObserveReads :: IO ()
testObserveReads = withOpenStore 1 $ do
  put 0 1
  observeValues 0 `shouldReturn` (0, [(0, Just 1)])
  readValues `shouldReturn` (0, [])
  observeValues 0 `shouldReturn` (0, [(0, Just 1)])
  c_chat_model_unobserve 0 0 `shouldReturn` 0
  c_chat_model_unobserve 0 0 `shouldReturn` 0
  cellState 0 `shouldReturn` 0
  observeValues 0 `shouldReturn` (0, [(0, Just 1)])
  cellState 0 `shouldReturn` stateO

testObserversCount :: IO ()
testObserversCount = withOpenStore 1 $ do
  observeValues 0 `shouldReturn` (0, [(0, Nothing)])
  observeValues 0 `shouldReturn` (0, [(0, Nothing)])
  c_chat_model_unobserve 0 0 `shouldReturn` 0
  cellState 0 `shouldReturn` stateO
  put 0 1
  readValues `shouldReturn` (0, [(0, Just 1)])
  c_chat_model_unobserve 0 0 `shouldReturn` 0
  cellState 0 `shouldReturn` 0
  put 0 2
  readValues `shouldReturn` (0, [])
  c_chat_model_unobserve 0 0 `shouldReturn` (-1)
  cellState 0 `shouldReturn` stateC
  observeValues 0 `shouldReturn` (0, [(0, Just 2)])
  observeValues 1 `shouldReturn` (-1, [])

testObserveBeforeOpen :: IO ()
testObserveBeforeOpen = withModelStore $ do
  let t = SubsTotal (SMPServerSubs 3 1) True
  c_chat_model_unobserve typeSubsTotal 0 `shouldReturn` (-1)
  modelObserve typeSubsTotal `shouldReturn` (0, [(typeSubsTotal, Nothing)])
  bracket_ (c_chat_model_open rootTypeCount `shouldReturn` 0) c_chat_model_close $ do
    writeSubsTotal 0 Nothing t
    cellState typeSubsTotal `shouldReturn` (stateC + stateO)
    (0, [(_, Just b)]) <- modelPass
    BU.unsafeUseAsCString b (peekSubsTotal . castPtr) `shouldReturn` t
    c_chat_model_unobserve typeSubsTotal 0 `shouldReturn` 0
    c_chat_model_unobserve typeSubsTotal 0 `shouldReturn` (-1)

testEqualWriteAndDelete :: IO ()
testEqualWriteAndDelete = withOpenStore 1 $ do
  put 0 1
  observeValues 0 `shouldReturn` (0, [(0, Just 1)])
  put 0 1
  cellState 0 `shouldReturn` stateO
  applyWrites Nothing [MWDelete 0 0] `shouldReturn` 1
  cellState 0 `shouldReturn` (stateC + stateO)
  readValues `shouldReturn` (0, [(0, Nothing)])
  applyWrites Nothing [MWDelete 0 0] `shouldReturn` 1
  cellState 0 `shouldReturn` stateO
  put 0 2
  readValues `shouldReturn` (0, [(0, Just 2)])
  applyWrites (Just 7) [MWPut 0 0 (block 2)] `shouldReturn` 1
  cellState 0 `shouldReturn` (stateC + stateO)
  zonedValues `shouldReturn` (0, [(0, 7, Just 2)])
  applyWrites (Just 7) [MWPut 0 0 (block 2)] `shouldReturn` 1
  cellState 0 `shouldReturn` stateO
  applyWrites (Just 7) [MWDelete 0 0] `shouldReturn` 1
  applyWrites Nothing [MWDelete 0 0] `shouldReturn` 1
  cellState 0 `shouldReturn` (stateC + stateO)
  zonedValues `shouldReturn` (0, [(0, 0, Nothing)])

testPassEndDecoded :: IO ()
testPassEndDecoded = withOpenStore 3 $ do
  forM_ [0, 1, 2] $ \t -> do
    put t 1
    observeValues t `shouldReturn` (0, [(t, Just 1)])
    put t 2
  passOpen `shouldReturn` [0, 1, 2]
  c_chat_model_pass_end 1
  mapM cellState [0, 1, 2] `shouldReturn` [stateO, stateC + stateO, stateC + stateO]
  put 0 3
  passOpen `shouldReturn` [1, 2, 0]
  c_chat_model_pass_end 3
  mapM cellState [0, 1, 2] `shouldReturn` [stateO, stateO, stateO]

testConcurrentWriterAndReader :: IO ()
testConcurrentWriterAndReader = withOpenStore 1 $ do
  c_simplex_model_test_write_delay 100
  lastValue <- newIORef 0
  deferred <- newIORef (0 :: Int)
  done <- newIORef False
  _ <- modelObserve 0
  writer <- async $ forM_ [1 .. 2000] $ \n ->
    let write =
          applyWrites Nothing [MWPut 0 0 (block n)] >>= \case
            1 -> pure ()
            _ -> threadDelay 100 >> write
     in write
  reader <- asyncBound $ withSeen $ \seen ->
    let loop = do
          _ <- waitWake seen
          (again, rs) <- modelPass
          when (again == 1) $ modifyIORef' deferred (+ 1)
          forM_ rs $ \(_, b) -> forM_ b $ \v -> do
            let (a, p) = blockValues v
            a `shouldBe` p
            prev <- readIORef lastValue
            a `shouldSatisfy` (>= prev)
            writeIORef lastValue a
          finished <- readIORef done
          unless finished loop
     in loop
  wait writer
  writeIORef done True
  c_chat_model_wait_cancel
  wait reader
  c_simplex_model_test_write_delay 0
  (_, rs) <- readValues
  forM_ rs $ \(_, v) -> forM_ v $ writeIORef lastValue
  readIORef lastValue `shouldReturn` 2000
  readIORef deferred >>= (`shouldSatisfy` (> 0))

#if defined(linux_HOST_OS)
testWakeEventFd :: IO ()
testWakeEventFd = withOpenStore 1 $ do
  fd <- c_chat_model_event_fd
  fd `shouldSatisfy` (>= 0)
  _ <- readCount fd
  put 0 1
  readCount fd `shouldReturn` Nothing
  observeValues 0 `shouldReturn` (0, [(0, Just 1)])
  readCount fd `shouldReturn` Nothing
  put 0 2
  readCount fd >>= (`shouldSatisfy` maybe False (>= 1))
  put 0 3
  readCount fd `shouldReturn` Nothing
  readValues `shouldReturn` (0, [(0, Just 3)])
  put 0 4
  readCount fd >>= (`shouldSatisfy` maybe False (>= 1))
  readValues `shouldReturn` (0, [(0, Just 4)])
  c_chat_model_unobserve 0 0 `shouldReturn` 0
  put 0 5
  readCount fd `shouldReturn` Nothing
  where
    readCount :: CInt -> IO (Maybe Word64)
    readCount fd = alloca $ \p -> do
      n <- c_read fd p 8
      if n == 8 then Just <$> peek p else pure Nothing

foreign import ccall unsafe "chat_model_event_fd" c_chat_model_event_fd :: IO CInt

foreign import ccall unsafe "read" c_read :: CInt -> Ptr Word64 -> CSize -> IO CSsize
#endif

testPutSubsTotal :: IO ()
testPutSubsTotal = withOpenStore rootTypeCount $ do
  let t = SubsTotal (SMPServerSubs 3 1) True
  writeSubsTotal 0 Nothing t
  (0, [(_, Just b)]) <- modelObserve typeSubsTotal
  B.length b `shouldBe` 24
  B.drop 17 b `shouldBe` B.replicate 7 0
  BU.unsafeUseAsCString b (peekSubsTotal . castPtr) `shouldReturn` t
  writeSubsTotal 0 Nothing t
  cellState typeSubsTotal `shouldReturn` stateO
  modelPass `shouldReturn` (0, [])
  writeSubsTotal 0 Nothing t {hasSession = False}
  passOpen `shouldReturn` [typeSubsTotal]
  c_chat_model_put_subs_total 0 3 1 1 0 `shouldReturn` 0
  n <- c_simplex_model_test_apply_count
  retrying <- async $ writeSubsTotal 0 Nothing t
  threadDelay 200000
  poll retrying >>= (`shouldSatisfy` isNothing)
  tries <- subtract n <$> c_simplex_model_test_apply_count
  tries `shouldSatisfy` (\k -> k >= 5 && k < 40)
  c_chat_model_pass_end 1
  wait retrying
  (0, [(_, Just b')]) <- modelPass
  BU.unsafeUseAsCString b' (peekSubsTotal . castPtr) `shouldReturn` t
  writeSubsTotal 0 (Just 7) t
  modelZonedPass `shouldReturn` (0, [(typeSubsTotal, 7, Just b')])

testSubsTotalFixture :: IO ()
testSubsTotalFixture = withOpenStore rootTypeCount $ do
  let values = [SubsTotal (SMPServerSubs 3 1) True, SubsTotal (SMPServerSubs 5 0) True, SubsTotal (SMPServerSubs 0 2) False]
  modelObserve typeSubsTotal `shouldReturn` (0, [(typeSubsTotal, Nothing)])
  blocks <- forM values $ \t -> do
    writeSubsTotal 0 Nothing t
    (0, [(_, Just b)]) <- modelPass
    pure b
  mapM (\b -> BU.unsafeUseAsCString b (peekSubsTotal . castPtr)) blocks `shouldReturn` values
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

withOpenStore :: Word32 -> IO a -> IO a
withOpenStore n = withModelStore . bracket_ (c_chat_model_open n `shouldReturn` 0) c_chat_model_close

data ModelWrite
  = MWPut Word32 Int64 B.ByteString
  | MWDelete Word32 Int64

applyWrites :: Maybe RemoteHostId -> [ModelWrite] -> IO Int
applyWrites rhId_ ws =
  allocaBytesAligned (24 * length ws) 8 $ \wp ->
    allocaBytesAligned (max 16 $ sum [B.length b | MWPut _ _ b <- ws]) 16 $ \bp -> do
      foldM_ (pokeWrite wp bp) 0 (zip [0 ..] ws)
      r <- c_chat_model_apply wp (fromIntegral $ length ws) bp (fromMaybe 0 rhId_)
      when (r < 0) $ throwIO $ userError $ "chat_model_apply returned " <> show r
      pure $ fromIntegral r
  where
    pokeWrite :: Ptr Word8 -> Ptr Word8 -> Int -> (Int, ModelWrite) -> IO Int
    pokeWrite wp bp off (i, w) = case w of
      MWPut t eid b -> do
        pokeEntry t 1 eid off (B.length b)
        BU.unsafeUseAsCString b $ \s -> copyBytes (bp `plusPtr` off) (castPtr s) (B.length b)
        pure $ off + B.length b
      MWDelete t eid -> pokeEntry t 2 eid 0 0 $> off
      where
        pokeEntry :: Word32 -> Word32 -> Int64 -> Int -> Int -> IO ()
        pokeEntry t op eid o n = do
          let p = wp `plusPtr` (24 * i) :: Ptr Word8
          pokeByteOff p 0 t
          pokeByteOff p 4 op
          pokeByteOff p 8 eid
          pokeByteOff p 16 (fromIntegral o :: Word32)
          pokeByteOff p 20 (fromIntegral n :: Word32)

foreign import ccall safe "chat_model_apply" c_chat_model_apply :: Ptr Word8 -> Word32 -> Ptr Word8 -> Int64 -> IO CInt

block :: Int64 -> B.ByteString
block n = BI.unsafeCreate 16 $ \p -> pokeByteOff p 0 n >> pokeByteOff p 8 n

blockValues :: B.ByteString -> (Int64, Int64)
blockValues b = BI.accursedUnutterablePerformIO $ BU.unsafeUseAsCString b $ \p -> (,) <$> peekByteOff p 0 <*> peekByteOff p 8

withSeen :: (Ptr Int64 -> IO a) -> IO a
withSeen = withArray [0, 0]

waitWake :: Ptr Int64 -> IO CInt
waitWake seen = c_chat_model_wait seen (seen `plusPtr` 8)

foreign import ccall unsafe "chat_model_set_rendering" c_chat_model_set_rendering :: CInt -> IO ()

foreign import ccall unsafe "simplex_model_test_state" c_simplex_model_test_state :: Word32 -> Int64 -> IO CInt

foreign import ccall unsafe "simplex_model_test_write_begin" c_simplex_model_test_write_begin :: Word32 -> Int64 -> IO CInt

foreign import ccall unsafe "simplex_model_test_write_end" c_simplex_model_test_write_end :: Word32 -> Int64 -> IO CInt

foreign import ccall unsafe "simplex_model_test_write_delay" c_simplex_model_test_write_delay :: Word32 -> IO ()

foreign import ccall unsafe "simplex_model_test_apply_count" c_simplex_model_test_apply_count :: IO Word64

foreign import ccall safe "chat_model_wait" c_chat_model_wait :: Ptr Int64 -> Ptr Int64 -> IO CInt

foreign import ccall unsafe "chat_model_wait_cancel" c_chat_model_wait_cancel :: IO ()
