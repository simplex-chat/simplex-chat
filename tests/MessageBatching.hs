{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module MessageBatching (batchingTests) where

import Crypto.Number.Serialize (os2ip)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.ByteString.Internal (c2w)
import Data.Either (partitionEithers, rights)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as L
import Data.String (IsString (..))
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock.System (SystemTime (..), systemToUTCTime)
import Simplex.Chat.Delivery
  ( DeliveryJobScope (DJSGroup, jobSpec),
    DeliveryJobSpec (DJDeliveryJob, includePending),
    MessageDeliveryTask (MessageDeliveryTask, brokerTs, fwdSender, jobScope, senderGMId, taskId, updateNotification, verifiedMsg),
    deliveryTaskId,
  )
import Simplex.Chat.Messages.Batch
import Simplex.Chat.Controller (ChatError (..), ChatErrorType (..))
import Simplex.Chat.Library.Internal (batchMsgFlags, silentMsgConts, withMsgConts)
import Simplex.Chat.Messages (SndMessage (..), attachMsgConts)
import Simplex.Chat.Protocol
  ( ACMEventTag (..),
    CMEventTag (XMsgCont_, XMsgNew_),
    ChatMessage (ChatMessage),
    ChatMsgEvent (XMsgNew),
    FwdSender (FwdChannel),
    GrpMsgForward (GrpMsgForward),
    MsgContent (MCText),
    SMsgEncoding (SJson),
    VerifiedMsg (VMUnsigned),
    fwdMemberName,
    maxBatchElementCount,
    maxEncodedMsgLength,
    mcSimple,
  )
import Simplex.Chat.Types (SharedMsgId (..), chatInitialVRange)
import Simplex.Messaging.Encoding (Large (..), smpEncodeList)
import Simplex.Messaging.Protocol (MsgFlags (..))
import Test.Hspec

batchingTests :: Spec
batchingTests = describe "message batching tests" $ do
  testBatchingCorrectness
  testBinaryBatchingCorrectness
  it "image x.msg.new and x.msg.file.descr should fit into single batch" testImageFitsSingleBatch
  it "splits a batch that exceeds the element count limit" testBatchElementCountLimit
  it "sends continuations right after their message, the last one with the notification" testBatchContinuations
  it "sends pending continuations after their message, only the last one with the notification" testPendingContinuations
  it "batches a large element alone when no element limit is given" testLargeElementWithoutLimit
  it "does not create a relay delivery body when every task is oversized" testRelayBatchAllLarge
  it "batches a task that fits raw but not as a framed singleton alone" testRelayBatchSingletonOverflow
  it "stops a relay delivery batch at the first task that does not fit" testRelayBatchKeepsOrder
  it "keeps a task over the raw limit that fits alone for the next batch" testRelayBatchOverRawFitsAlone
  it "batches a history element alone when it does not fit, and drops one over both limits" testHistoryBatchAlone
  it "shortens forwarded member names" testFwdMemberName

instance IsString SndMessage where
  fromString s = SndMessage {msgId, sharedMsgId = SharedMsgId "", msgBody = s', signedMsg_ = Nothing, msgConts = [], sentQuote = Nothing}
    where
      s' = encodeUtf8 $ T.pack s
      msgId = fromInteger $ os2ip s'


instance IsString ChatError where
  fromString s = ChatError $ CEInternalError ("large message " <> show msgId)
    where
      s' = encodeUtf8 $ T.pack s
      msgId = fromInteger (os2ip s') :: Int64

testBatchingCorrectness :: Spec
testBatchingCorrectness = describe "JSON batching correctness tests" $ do
  runBatcherTest BMJson 8 ["a"] [] ["a"]
  runBatcherTest BMJson 8 ["a", "b"] [] ["[a,b]"]
  runBatcherTest BMJson 8 ["a", "b", "c"] [] ["[a,b,c]"]
  runBatcherTest BMJson 8 ["a", "bb", "c"] [] ["[a,bb,c]"]
  runBatcherTest BMJson 8 ["a", "b", "c", "d"] [] ["a", "[b,c,d]"]
  runBatcherTest BMJson 8 ["a", "bb", "c", "d"] [] ["a", "[bb,c,d]"]
  runBatcherTest BMJson 8 ["a", "bb", "c", "de"] [] ["[a,bb]", "[c,de]"]
  runBatcherTest BMJson 8 ["a", "b", "c", "d", "e"] [] ["[a,b]", "[c,d,e]"]
  runBatcherTest BMJson 8 ["a", "b", "c", "d", "e", "f", "g", "h", "i", "j"] [] ["a", "[b,c,d]", "[e,f,g]", "[h,i,j]"]
  runBatcherTest BMJson 8 ["aaaaa"] [] ["aaaaa"]
  runBatcherTest BMJson 8 ["8aaaaaaa"] [] ["8aaaaaaa"]
  runBatcherTest BMJson 8 ["aaaa", "bbbb"] [] ["aaaa", "bbbb"]
  runBatcherTest BMJson 8 ["aa", "bbb", "cc", "dd"] [] ["[aa,bbb]", "[cc,dd]"]
  runBatcherTest BMJson 8 ["aa", "bbb", "cc", "dd", "eee", "fff", "gg", "hh"] [] ["aa", "[bbb,cc]", "[dd,eee]", "fff", "[gg,hh]"]
  runBatcherTest BMJson 8 ["9aaaaaaaa"] ["9aaaaaaaa"] []
  runBatcherTest BMJson 8 ["aaaaa", "bbb", "cc"] [] ["aaaaa", "[bbb,cc]"]
  runBatcherTest BMJson 8 ["8aaaaaaa", "bbb", "cc"] [] ["8aaaaaaa", "[bbb,cc]"]
  runBatcherTest BMJson 8 ["9aaaaaaaa", "bbb", "cc"] ["9aaaaaaaa"] ["[bbb,cc]"]
  runBatcherTest BMJson 8 ["9aaaaaaaa", "bbb", "cc", "dd"] ["9aaaaaaaa"] ["bbb", "[cc,dd]"]
  runBatcherTest BMJson 8 ["9aaaaaaaa", "bbb", "cc", "dd", "e"] ["9aaaaaaaa"] ["[bbb,cc]", "[dd,e]"]
  runBatcherTest BMJson 8 ["bbb", "cc", "aaaaa"] [] ["[bbb,cc]", "aaaaa"]
  runBatcherTest BMJson 8 ["bbb", "cc", "8aaaaaaa"] [] ["[bbb,cc]", "8aaaaaaa"]
  runBatcherTest BMJson 8 ["bbb", "cc", "9aaaaaaaa"] ["9aaaaaaaa"] ["[bbb,cc]"]
  runBatcherTest BMJson 8 ["bbb", "cc", "dd", "9aaaaaaaa"] ["9aaaaaaaa"] ["bbb", "[cc,dd]"]
  runBatcherTest BMJson 8 ["bbb", "cc", "dd", "e", "9aaaaaaaa"] ["9aaaaaaaa"] ["[bbb,cc]", "[dd,e]"]
  runBatcherTest BMJson 8 ["bbb", "cc", "aaaaa", "dd"] [] ["[bbb,cc]", "aaaaa", "dd"]
  runBatcherTest BMJson 8 ["bbb", "cc", "aaaaa", "dd", "e"] [] ["[bbb,cc]", "aaaaa", "[dd,e]"]
  runBatcherTest BMJson 8 ["bbb", "cc", "8aaaaaaa", "dd"] [] ["[bbb,cc]", "8aaaaaaa", "dd"]
  runBatcherTest BMJson 8 ["bbb", "cc", "8aaaaaaa", "dd", "e"] [] ["[bbb,cc]", "8aaaaaaa", "[dd,e]"]
  runBatcherTest BMJson 8 ["bbb", "cc", "9aaaaaaaa"] ["9aaaaaaaa"] ["[bbb,cc]"]
  runBatcherTest BMJson 8 ["bbb", "cc", "9aaaaaaaa", "dd"] ["9aaaaaaaa"] ["[bbb,cc]", "dd"]
  runBatcherTest BMJson 8 ["bbb", "cc", "9aaaaaaaa", "dd", "e"] ["9aaaaaaaa"] ["[bbb,cc]", "[dd,e]"]
  runBatcherTest BMJson 8 ["9aaaaaaaa", "10aaaaaaaa"] ["9aaaaaaaa", "10aaaaaaaa"] []
  runBatcherTest BMJson 8 ["8aaaaaaa", "9aaaaaaaa", "10aaaaaaaa"] ["9aaaaaaaa", "10aaaaaaaa"] ["8aaaaaaa"]
  runBatcherTest BMJson 8 ["9aaaaaaaa", "8aaaaaaa", "10aaaaaaaa"] ["9aaaaaaaa", "10aaaaaaaa"] ["8aaaaaaa"]
  runBatcherTest BMJson 8 ["9aaaaaaaa", "10aaaaaaaa", "8aaaaaaa"] ["9aaaaaaaa", "10aaaaaaaa"] ["8aaaaaaa"]
  runBatcherTest BMJson 8 ["bb", "cc", "dd", "9aaaaaaaa", "10aaaaaaaa"] ["9aaaaaaaa", "10aaaaaaaa"] ["bb", "[cc,dd]"]
  runBatcherTest BMJson 8 ["bb", "cc", "9aaaaaaaa", "dd", "10aaaaaaaa"] ["9aaaaaaaa", "10aaaaaaaa"] ["[bb,cc]", "dd"]
  runBatcherTest BMJson 8 ["bb", "9aaaaaaaa", "cc", "dd", "10aaaaaaaa"] ["9aaaaaaaa", "10aaaaaaaa"] ["bb", "[cc,dd]"]
  runBatcherTest BMJson 8 ["bb", "9aaaaaaaa", "cc", "10aaaaaaaa", "dd"] ["9aaaaaaaa", "10aaaaaaaa"] ["bb", "cc", "dd"]
  runBatcherTest BMJson 8 ["9aaaaaaaa", "bb", "cc", "dd", "10aaaaaaaa"] ["9aaaaaaaa", "10aaaaaaaa"] ["bb", "[cc,dd]"]
  runBatcherTest BMJson 8 ["9aaaaaaaa", "bb", "10aaaaaaaa", "cc", "dd"] ["9aaaaaaaa", "10aaaaaaaa"] ["bb", "[cc,dd]"]
  runBatcherTest BMJson 8 ["9aaaaaaaa", "10aaaaaaaa", "bb", "cc", "dd"] ["9aaaaaaaa", "10aaaaaaaa"] ["bb", "[cc,dd]"]

-- Binary batch format: 'B' <count:1> (<len:2> <body>)*
-- Single element returned as-is (no B prefix)
-- Overhead per batch: 2 bytes (B + count) + 2 bytes per element (length prefix)
testBinaryBatchingCorrectness :: Spec
testBinaryBatchingCorrectness = describe "Binary batching correctness tests" $ do
  -- Single element: returned as-is
  runBatcherTest BMBinary 10 ["a"] [] ["a"]
  runBatcherTest BMBinary 10 ["aaaa"] [] ["aaaa"]
  -- Two elements: binary batch format (2 + 2*2 + content = 6 + content)
  runBatcherTest BMBinary 10 ["a", "b"] [] [binaryBatch ["a", "b"]]  -- 6 + 2 = 8
  runBatcherTest BMBinary 12 ["aa", "bb"] [] [binaryBatch ["aa", "bb"]]  -- 6 + 4 = 10
  -- Three elements (2 + 3*2 + content = 8 + content)
  runBatcherTest BMBinary 12 ["a", "b", "c"] [] [binaryBatch ["a", "b", "c"]]  -- 8 + 3 = 11
  -- Large element: error (9 bytes > limit 8)
  runBatcherTest BMBinary 8 ["9aaaaaaaa"] ["9aaaaaaaa"] []
  -- Mix of sizes: batch of 2 3-byte elements = 6 + 6 = 12
  runBatcherTest BMBinary 12 ["aaa", "bbb", "ccc"] [] ["aaa", binaryBatch ["bbb", "ccc"]]
  -- 4 elements of 2 bytes: batch of 4 = 2 + 8 + 8 = 18, batch of 3 = 2 + 6 + 6 = 14
  runBatcherTest BMBinary 16 ["aa", "bb", "cc", "dd"] [] ["aa", binaryBatch ["bb", "cc", "dd"]]
  -- Each element separate when can't batch due to size differences
  runBatcherTest BMBinary 10 ["aa", "9aaaaaaaa", "bb"] [] ["aa", "9aaaaaaaa", "bb"]
  runBatcherTest BMBinary 14 ["aa", "9aaaaaaaa", "bb", "cc"] [] ["aa", "9aaaaaaaa", binaryBatch ["bb", "cc"]]

-- Helper to construct expected binary batch output
binaryBatch :: [ByteString] -> ByteString
binaryBatch msgs = c2w '=' `B.cons` smpEncodeList (map Large msgs)

testImageFitsSingleBatch :: IO ()
testImageFitsSingleBatch = do
  -- 14000 (limit for encoded image used in UI)
  -- + 300 (remaining x.msg.new metadata, rounded up, actual example was 266)
  let xMsgNewRoundedSize = 14300
  -- size of x.msg.file.descr body for a file of size
  -- 261_120 bytes (MAX_IMAGE_SIZE in UI), rounded up, example was 743
  let descrRoundedSize = 800

  let xMsgNewStr = B.replicate xMsgNewRoundedSize 1
      descrStr = B.replicate descrRoundedSize 2
      msg s = SndMessage {msgId = 0, sharedMsgId = SharedMsgId "", msgBody = s, signedMsg_ = Nothing, msgConts = [], sentQuote = Nothing}
      batched = "[" <> xMsgNewStr <> "," <> descrStr <> "]"

  runBatcherTest' BMJson maxEncodedMsgLength [msg xMsgNewStr, msg descrStr] [] [batched]

-- elements are far below maxEncodedMsgLength, so only the element count guard can split this
testBatchElementCountLimit :: IO ()
testBatchElementCountLimit =
  runBatcherTest' BMJson maxEncodedMsgLength (replicate (maxBatchElementCount + 1) "a") [] ["a", batched]
  where
    batched = "[" <> B.intercalate "," (replicate maxBatchElementCount "a") <> "]"

testBatchContinuations :: IO ()
testBatchContinuations = do
  let msgs = L.fromList $ map Right ["a", ("hhhh" :: SndMessage) {msgConts = ["cccc", "dddd"]}, "b"]
  (continuationBatches BMJson 8 msgs, continuationBatches BMBinary 12 msgs)
    `shouldBe` ( [("[a,hhhh]", True), ("cccc", False), ("[dddd,b]", True)],
                 [(binaryBatch ["a", "hhhh"], True), ("cccc", False), (binaryBatch ["dddd", "b"], True)]
               )

testPendingContinuations :: IO ()
testPendingContinuations =
  continuationBatches BMJson 8 (L.fromList $ map Right $ attachMsgConts [(msgNew, "a"), (msgNew, "hhhh"), (msgCont, "cccc"), (msgCont, "dddd"), (msgNew, "b")])
    `shouldBe` [("[a,hhhh]", True), ("cccc", False), ("[dddd,b]", True)]
  where
    msgNew = ACMEventTag SJson XMsgNew_
    msgCont = ACMEventTag SJson XMsgCont_

continuationBatches :: BatchMode -> Int -> NonEmpty (Either ChatError SndMessage) -> [(ByteString, Bool)]
continuationBatches mode maxLen msgs =
  [(batchBody, notification) | MsgBatch batchBody sndMsgs <- rights $ batchMessages mode (Just maxLen) blocks, let MsgFlags {notification} = batchMsgFlags silent (MsgFlags True) $ map (\SndMessage {msgId} -> msgId) sndMsgs]
  where
    blocks = map snd $ L.toList $ withMsgConts msgs
    silent = silentMsgConts $ L.toList msgs

testLargeElementWithoutLimit :: IO ()
testLargeElementWithoutLimit = do
  let large = B.replicate (maxEncodedMsgLength + 1) 1
      msg s = SndMessage {msgId = 0, sharedMsgId = SharedMsgId "", msgBody = s, signedMsg_ = Nothing, msgConts = [], sentQuote = Nothing}
      batched maxLen_ =
        let (errors, batches) = partitionEithers $ batchMessages BMBinary maxLen_ $ map (Right . msg) ["a", "b", large, "c"]
         in (length errors, map (\(MsgBatch body _) -> body) batches)
  batched Nothing `shouldBe` (0, [binaryBatch ["a", "b"], large, "c"])
  batched (Just maxEncodedMsgLength) `shouldBe` (1, [binaryBatch ["a", "b"], "c"])

testRelayBatchAllLarge :: IO ()
testRelayBatchAllLarge = do
  let task1 = deliveryTask 1 $ T.replicate maxEncodedMsgLength "1"
      task2 = deliveryTask 2 $ T.replicate maxEncodedMsgLength "2"
      (body_, accepted, large) = batchDeliveryTasks1 chatInitialVRange 1 (task1 :| [task2])
  body_ `shouldBe` Nothing
  map deliveryTaskId accepted `shouldBe` []
  map deliveryTaskId large `shouldBe` [1, 2]

deliveryTask :: Int64 -> T.Text -> MessageDeliveryTask
deliveryTask taskId text =
  MessageDeliveryTask
    { taskId,
      jobScope = DJSGroup {jobSpec = DJDeliveryJob {includePending = False}},
      senderGMId = 1,
      fwdSender = FwdChannel,
      brokerTs = systemToUTCTime $ MkSystemTime 0 0,
      verifiedMsg =
        VMUnsigned
          (ChatMessage chatInitialVRange Nothing $ XMsgNew $ mcSimple $ MCText text),
      updateNotification = False
    }

testRelayBatchSingletonOverflow :: IO ()
testRelayBatchSingletonOverflow = do
  let task = deliveryTask 1 "overflow"
      elemLen = B.length $ fwdElement task
      (body_, accepted, large) = batchDeliveryTasks1 chatInitialVRange (elemLen + 2) (task :| [])
  body_ `shouldBe` Just (encodeBinaryBatch [fwdElement task])
  map deliveryTaskId accepted `shouldBe` [1]
  map deliveryTaskId large `shouldBe` []

testRelayBatchKeepsOrder :: IO ()
testRelayBatchKeepsOrder = do
  let task1 = deliveryTask 1 "one"
      task2 = deliveryTask 2 "two is longer"
      task3 = deliveryTask 3 "three"
      maxLen = B.length $ encodeBinaryBatch [fwdElement task1, fwdElement task3]
      (body_, accepted, large) = batchDeliveryTasks1 chatInitialVRange maxLen (task1 :| [task2, task3])
  map deliveryTaskId accepted `shouldBe` [1]
  map deliveryTaskId large `shouldBe` []
  body_ `shouldBe` Just (encodeBinaryBatch [fwdElement task1])

testRelayBatchOverRawFitsAlone :: IO ()
testRelayBatchOverRawFitsAlone = do
  let task1 = deliveryTask 1 "one"
      task2 = deliveryTask 2 $ T.replicate maxEncodedMsgLength "2"
      (_, accepted, large) = batchDeliveryTasks1 chatInitialVRange (B.length (fwdElement task2) + 4) (task1 :| [task2])
  (map deliveryTaskId accepted, map deliveryTaskId large) `shouldBe` ([1], [])

testHistoryBatchAlone :: IO ()
testHistoryBatchAlone =
  batchElements 10 [("a", 1), ("bbbb", maxEncodedMsgLength + 1), ("element", 7), ("oversized", maxEncodedMsgLength + 1)]
    `shouldBe` ([binaryBatch ["a"], binaryBatch ["bbbb"], binaryBatch ["element"]], 1)

fwdElement :: MessageDeliveryTask -> ByteString
fwdElement MessageDeliveryTask {fwdSender, brokerTs, verifiedMsg} = encodeFwdElement (GrpMsgForward fwdSender brokerTs) verifiedMsg

testFwdMemberName :: IO ()
testFwdMemberName = do
  fwdMemberName "sixteen_chars_ab" `shouldBe` "sixteen_chars_ab"
  fwdMemberName "seventeen_chars_a" `shouldBe` "seventeen_chars_…"

runBatcherTest :: BatchMode -> Int -> [SndMessage] -> [ChatError] -> [ByteString] -> Spec
runBatcherTest mode maxLen msgs expectedErrors expectedBatches =
  it
    ( (show (map (\SndMessage {msgBody} -> msgBody) msgs) <> ", limit " <> show maxLen <> ": should return ")
        <> (show (length expectedErrors) <> " large, ")
        <> (show (length expectedBatches) <> " batches")
    )
    (runBatcherTest' mode maxLen msgs expectedErrors expectedBatches)

runBatcherTest' :: BatchMode -> Int -> [SndMessage] -> [ChatError] -> [ByteString] -> IO ()
runBatcherTest' mode maxLen msgs expectedErrors expectedBatches = do
  let (errors, batches) = partitionEithers $ batchMessages mode (Just maxLen) (map Right msgs)
      batchedStrs = map (\(MsgBatch batchBody _) -> batchBody) batches
  testErrors errors `shouldBe` testErrors expectedErrors
  batchedStrs `shouldBe` expectedBatches
  where
    testErrors = map (\case ChatError (CEInternalError s) -> Just s; _ -> Nothing)
