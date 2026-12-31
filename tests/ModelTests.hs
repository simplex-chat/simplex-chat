{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

module ModelTests where

import ChatClient (TestCC (..), testChat2, testChat3)
import ChatTests.DBUtils (TestParams)
import ChatTests.Utils (aliceProfile, bobProfile, c_chat_model_front_block, c_chat_model_swap, c_simplex_model_test_lock_delay, cathProfile, connectUsers, it, modelSubsTotal, peekSubsTotal, shouldEventuallyReturn, startWithModel, withModelStore, writeApiFixture, (##>), (<##), (<###))
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, asyncBound, cancel, poll, wait)
import Control.Concurrent.STM (readTVarIO)
import Control.Exception (bracket_)
import Control.Monad (forM, forM_, unless, when)
import Control.Monad.Reader (runReaderT)
import Data.Aeson ((.=))
import qualified Data.Aeson as J
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing)
import Data.Text.Encoding (decodeLatin1)
import Data.Word (Word32, Word64)
import Foreign.C.Types (CChar, CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (withArray)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peek, peekByteOff, pokeByteOff)
import Simplex.Chat.Controller (ChatCommand (GetAgentSubsTotal), ChatController (..), ChatResponse (CRAgentSubsTotal), ModelWriters (..))
import Simplex.Chat.Library.Commands (execChatCommand')
import Simplex.Chat.Model
import Simplex.Chat.Model.Types
import Simplex.Messaging.Agent.Client (SMPServerSubs (..))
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
    countedUserIds (Just 2) hidden `shouldBe` [2, 1, 3]
    countedUserIds (Just 1) hidden `shouldBe` [1, 3]
    countedUserIds Nothing hidden `shouldBe` [1, 3]
  describe "store" $ do
    Hspec.it "swaps versions that both hold every change" testStoreSchedules
    Hspec.it "posts a wake after a refused swap while changes are not swapped" testStoreRefusedSwap
    Hspec.it "posts a wake after a swap refused during the writer's close" testStoreRefusedSwapAtClose
    Hspec.it "swaps while a writer applies batches back to back" testStoreConcurrent
#if defined(linux_HOST_OS)
    Hspec.it "writes the eventfd at each wake with changes" testStoreEventFd
#endif
  describe "put" $
    Hspec.it "writes the totals with zero padding, and an equal write changes nothing" testPutSubsTotal
  describe "app fixtures" $
    Hspec.it "subscription totals recorded for the apps" testSubsTotalFixture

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
    modelSubsTotal `shouldEventuallyReturn` Just t
    alice ##> "/d bob"
    alice <## "bob: contact is deleted"
    bob <## "alice (Alice) deleted contact with you"
    (fmap (ssActive . subs) <$> modelSubsTotal) `shouldEventuallyReturn` Just 0

testModelWritesOnChange :: HasCallStack => TestParams -> IO ()
testModelWritesOnChange =
  testChat3 aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    startWithModel alice
    connectUsers alice bob
    t <- agentSubsTotal alice
    modelSubsTotal `shouldEventuallyReturn` Just t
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
    modelSubsTotal `shouldEventuallyReturn` Just t
    c_chat_model_open rootTypeCount `shouldReturn` (-1)
    startWithModel bob
    writersStarted bob `shouldReturn` False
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
    modelSubsTotal `shouldEventuallyReturn` Just t'
    writersStarted bob `shouldReturn` True

testWriterError :: HasCallStack => TestParams -> IO ()
testWriterError =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    startWithModel alice
    t <- agentSubsTotal alice
    modelSubsTotal `shouldEventuallyReturn` Just t
    c_chat_model_close
    connectUsers alice bob
    writersRunning alice `shouldEventuallyReturn` False
    writersStarted alice `shouldReturn` True
    alice ##> "/_stop"
    alice <## "chat stopped"
    alice ##> "/_start main=on model=on"
    alice <### ["chat started", "subscribed 1 connections on server localhost"]
    t' <- agentSubsTotal alice
    ssActive (subs t') `shouldBe` 1
    modelSubsTotal `shouldEventuallyReturn` Just t'

agentSubsTotal :: TestCC -> IO SubsTotal
agentSubsTotal TestCC {chatController = cc} = do
  Right (CRAgentSubsTotal _ s sess) <- execChatCommand' (GetAgentSubsTotal 1) 0 `runReaderT` cc
  pure $ SubsTotal s sess

writersStarted :: TestCC -> IO Bool
writersStarted TestCC {chatController = ChatController {modelWriters}} = isJust <$> readTVarIO modelWriters

writersRunning :: TestCC -> IO Bool
writersRunning TestCC {chatController = ChatController {modelWriters}} =
  readTVarIO modelWriters >>= \case
    Just (ModelWriters ws) -> all isNothing <$> mapM poll ws
    Nothing -> pure False

testPutSubsTotal :: IO ()
testPutSubsTotal = withOpenStore $ do
  let t = SubsTotal (SMPServerSubs 3 1) True
  writeSubsTotal 5 t
  c_chat_model_swap `shouldReturn` 1
  Just b <- frontBlock 5
  B.length b `shouldBe` 24
  B.drop 17 b `shouldBe` B.replicate 7 0
  BU.unsafeUseAsCString b (peekSubsTotal . castPtr) `shouldReturn` t
  writeSubsTotal 5 t
  c_chat_model_swap `shouldReturn` 0

testSubsTotalFixture :: IO ()
testSubsTotalFixture = withOpenStore $ do
  let colliding = take 2 [i | i <- [1 ..], slotOf i == slotOf 0]
      values = zip (0 : colliding) [SubsTotal (SMPServerSubs 3 1) True, SubsTotal (SMPServerSubs 5 0) True, SubsTotal (SMPServerSubs 0 2) False]
  mapM_ (uncurry writeSubsTotal) values
  c_chat_model_swap `shouldReturn` 1
  Just blocks <- sequence <$> mapM (frontBlock . fst) values
  mapM (\b -> BU.unsafeUseAsCString b (peekSubsTotal . castPtr)) blocks `shouldReturn` map snd values
  chunks <- frontChunkBytes
  writeApiFixture "model/subs-total" [] $
    [ "values" .= [J.object ["id" .= i, "json" .= J.object ["subs" .= subs, "hasSession" .= hasSession], "block" .= base64 b] | ((i, SubsTotal {subs, hasSession}), b) <- zip values blocks],
      "chunks" .= [J.object ["size" .= B.length bytes, "bytes" .= base64 (fst $ B.spanEnd (== 0) bytes)] | bytes <- chunks]
    ]
  where
    slotOf :: Int64 -> Word64
    slotOf i = (fromIntegral i * 0x9E3779B97F4A7C15) `shiftR` 32 .&. 15
    base64 = decodeLatin1 . B64.encode

frontChunkBytes :: IO [B.ByteString]
frontChunkBytes = do
  front <- c_chat_model_front
  count <- c_chat_model_chunk_count front
  forM [0 .. count - 1] $ \n -> alloca $ \sizePtr -> alloca $ \idPtr -> do
    p <- c_chat_model_chunk front n sizePtr idPtr
    if p == nullPtr then pure B.empty else peek sizePtr >>= \size -> B.packCStringLen (p, fromIntegral size)

testStoreSchedules :: IO ()
testStoreSchedules = withOpenStore $ do
  front <- c_chat_model_front
  c_chat_model_swap `shouldReturn` 0
  c_chat_model_front `shouldReturn` front
  applyWrites [MWPut 0 i (block i) | i <- [0, 22, 27]]
  applyWrites [MWDelete 0 0]
  c_chat_model_swap `shouldReturn` 1
  mapM frontBlock [0, 22, 27] `shouldReturn` [Nothing, Just (block 22), Just (block 27)]
  forM_ [1, 2, 3] $ \i -> do
    applyWrites [MWPut 0 i (block i)]
    c_chat_model_swap `shouldReturn` 1
  mapM frontBlock [1, 2, 3] `shouldReturn` map (Just . block) [1, 2, 3]
  applyWrites [MWPut 0 4 (block 4)]
  c_chat_model_swap `shouldReturn` 1
  mapM frontBlock [1, 2, 3, 4] `shouldReturn` map (Just . block) [1, 2, 3, 4]
  notifiedKeys `shouldReturn` [(0, 4)]
  applyWrites [MWPut 0 5 (block 5)]
  notifiedKeys `shouldReturn` [(0, 4)]
  c_chat_model_swap `shouldReturn` 1
  applyWrites [MWDelete 0 1, MWPut 0 6 (block 6)]
  c_chat_model_swap `shouldReturn` 1
  frontBlock 1 `shouldReturn` Nothing
  frontBlock 6 `shouldReturn` Just (block 6)
  applyWrites [MWPut 0 6 (block 6)]
  c_chat_model_swap `shouldReturn` 0
  firstChunks <- frontChunks
  forM_ [40000, 48000, 56000, 64000] $ \size -> do
    applyWrites [MWPut 0 7 (bigBlock size)]
    c_chat_model_swap `shouldReturn` 1
    frontBlock 7 `shouldReturn` Just (bigBlock size)
  lastChunks <- frontChunks
  length lastChunks `shouldSatisfy` (<= length firstChunks + 2)
  filter (\i -> i /= 0 && i `notElem` map snd firstChunks) (map snd lastChunks) `shouldSatisfy` (not . null)
  applyWrites [MWPut 0 i (block i) | i <- [100 .. 119]]
  c_chat_model_swap `shouldReturn` 1
  applyWrites [MWDelete 0 i | i <- [100, 102 .. 118]]
  c_chat_model_swap `shouldReturn` 1
  mapM frontBlock [100 .. 119] `shouldReturn` [if even i then Nothing else Just (block i) | i <- [100 .. 119]]

testStoreRefusedSwap :: IO ()
testStoreRefusedSwap = withOpenStore $ withSeen $ \seen -> do
  applyWrites [MWPut 0 1 (block 1)]
  waitWake seen `shouldReturn` 1
  c_simplex_model_test_lock_delay 500000
  batch <- async $ applyWrites [MWPut 0 1 (block 1)]
  threadDelay 100000
  c_chat_model_swap `shouldReturn` (-1)
  wait batch
  c_simplex_model_test_lock_delay 0
  canceller <- async $ threadDelay 1000000 >> c_chat_model_wait_cancel
  waitWake seen `shouldReturn` 1
  cancel canceller
  c_chat_model_swap `shouldReturn` 1
  frontBlock 1 `shouldReturn` Just (block 1)

testStoreRefusedSwapAtClose :: IO ()
testStoreRefusedSwapAtClose = withModelStore $ withSeen $ \seen -> do
  c_chat_model_open rootTypeCount `shouldReturn` 0
  applyWrites [MWPut 0 1 (block 1)]
  waitWake seen `shouldReturn` 1
  c_simplex_model_test_lock_delay 500000
  closing <- async c_chat_model_close_safe
  threadDelay 100000
  c_chat_model_swap `shouldReturn` (-1)
  wait closing
  c_simplex_model_test_lock_delay 0
  canceller <- async $ threadDelay 1000000 >> c_chat_model_wait_cancel
  waitWake seen `shouldReturn` 1
  cancel canceller
  c_chat_model_swap `shouldReturn` 1
  frontBlock 1 `shouldReturn` Just (block 1)

testStoreConcurrent :: IO ()
testStoreConcurrent = withOpenStore $ do
  c_simplex_model_test_lock_delay 1000
  swaps <- newIORef (0 :: Int)
  lastValue <- newIORef 0
  done <- newIORef False
  writer <- async $ forM_ [1 .. 2000] $ \n -> applyWrites [MWPut 0 1 (block n)]
  reader <- asyncBound $ withSeen $ \seen ->
    let loop = do
          _ <- waitWake seen
          r <- c_chat_model_swap
          when (r == 1) $ do
            modifyIORef' swaps (+ 1)
            Just b <- frontBlock 1
            let (a, p) = blockValues b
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
  c_simplex_model_test_lock_delay 0
  _ <- c_chat_model_swap
  fmap (fst . blockValues) <$> frontBlock 1 `shouldReturn` Just 2000
  readIORef swaps >>= (`shouldSatisfy` (>= 500))

#if defined(linux_HOST_OS)
testStoreEventFd :: IO ()
testStoreEventFd = withOpenStore $ do
  fd <- c_chat_model_event_fd
  fd `shouldSatisfy` (>= 0)
  _ <- readCount fd
  applyWrites [MWPut 0 1 (block 1)]
  c_chat_model_swap `shouldReturn` 1
  readCount fd `shouldReturn` Nothing
  applyWrites [MWPut 0 1 (block 2)]
  readCount fd >>= (`shouldSatisfy` maybe False (>= 1))
  c_chat_model_swap `shouldReturn` 1
  applyWrites [MWPut 0 1 (block 2)]
  readCount fd `shouldReturn` Nothing
  where
    readCount :: CInt -> IO (Maybe Word64)
    readCount fd = alloca $ \p -> do
      n <- c_read fd p 8
      if n == 8 then Just <$> peek p else pure Nothing

foreign import ccall unsafe "chat_model_event_fd" c_chat_model_event_fd :: IO CInt

foreign import ccall unsafe "read" c_read :: CInt -> Ptr Word64 -> CSize -> IO CSsize
#endif

withOpenStore :: IO a -> IO a
withOpenStore = withModelStore . bracket_ (c_chat_model_open rootTypeCount `shouldReturn` 0) c_chat_model_close

block :: Int64 -> B.ByteString
block n = BI.unsafeCreate 16 $ \p -> pokeByteOff p 0 n >> pokeByteOff p 8 n

bigBlock :: Int -> B.ByteString
bigBlock size = B.replicate size (fromIntegral $ size `div` 1000)

blockValues :: B.ByteString -> (Int64, Int64)
blockValues b = BI.accursedUnutterablePerformIO $ BU.unsafeUseAsCString b $ \p -> (,) <$> peekByteOff p 0 <*> peekByteOff p 8

frontBlock :: Int64 -> IO (Maybe B.ByteString)
frontBlock eid = alloca $ \sizePtr -> do
  p <- c_chat_model_front_block 0 (fromIntegral eid) sizePtr
  if p == nullPtr then pure Nothing else Just <$> (peek sizePtr >>= \size -> B.packCStringLen (p, fromIntegral size))

frontChunks :: IO [(CInt, CInt)]
frontChunks = do
  front <- c_chat_model_front
  count <- c_chat_model_chunk_count front
  forM [0 .. count - 1] $ \n -> alloca $ \sizePtr -> alloca $ \idPtr -> do
    _ <- c_chat_model_chunk front n sizePtr idPtr
    (n,) <$> peek idPtr

notifiedKeys :: IO [(Word32, Int64)]
notifiedKeys = alloca $ \countPtr -> do
  p <- c_chat_model_notified countPtr
  count <- peek countPtr
  forM [0 .. fromIntegral count - 1] $ \i -> (,) <$> peekByteOff p (16 * i) <*> peekByteOff p (16 * i + 8)

withSeen :: (Ptr Int64 -> IO a) -> IO a
withSeen = withArray [0, 0]

waitWake :: Ptr Int64 -> IO CInt
waitWake seen = c_chat_model_wait seen (seen `plusPtr` 8)

foreign import ccall unsafe "chat_model_front" c_chat_model_front :: IO CInt

foreign import ccall unsafe "chat_model_chunk_count" c_chat_model_chunk_count :: CInt -> IO CInt

foreign import ccall unsafe "chat_model_chunk" c_chat_model_chunk :: CInt -> CInt -> Ptr CInt -> Ptr CInt -> IO (Ptr CChar)

foreign import ccall unsafe "chat_model_notified" c_chat_model_notified :: Ptr CInt -> IO (Ptr CChar)

foreign import ccall safe "chat_model_wait" c_chat_model_wait :: Ptr Int64 -> Ptr Int64 -> IO CInt

foreign import ccall unsafe "chat_model_wait_cancel" c_chat_model_wait_cancel :: IO ()

foreign import ccall safe "chat_model_close" c_chat_model_close_safe :: IO ()

foreign import ccall unsafe "simplex_model_test_apply_count" c_simplex_model_test_apply_count :: IO Word64
