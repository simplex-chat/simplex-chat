{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Simplex.Chat.Messages.Batch
  ( MsgBatch (..),
    BatchMode (..),
    encodeBatchElement,
    batchElement,
    encodeFwdElement,
    encodeFwdElementBodyLen,
    encodeBinaryBatch,
    batchMessages,
    batchDeliveryTasks1,
    batchElements,
    batchProfilesWithBody,
    batchProfiles,
    maxBatchElementSize,
  )
where

import Data.ByteString.Char8 (ByteString)
import qualified Data.ByteString.Char8 as B
import Data.Char (ord)
import Data.Function (on)
import Data.List (sortBy)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as L
import Data.Ord (Down (..))
import Simplex.Chat.Controller (ChatError (..), ChatErrorType (..))
import Simplex.Chat.Delivery
import Simplex.Chat.Messages
import Simplex.Chat.Protocol
import Data.Maybe (fromMaybe, isJust)
import Simplex.Chat.Types (GroupMember (..), LocalProfile (..), VersionRangeChat)
import Simplex.Messaging.Encoding (Large (..), SizedBuilder, Tail (..), buildBytes, builderLength, smpEncode, smpEncodeList)
import qualified Simplex.Messaging.Encoding.Builder as BB

data BatchMode = BMJson | BMBinary
  deriving (Eq, Show)

-- | Encode a batch element with optional signature prefix.
-- Dual of elementP's '/'/'{'cases.
encodeBatchElement :: Maybe SignedMsg -> ByteString -> ByteString
encodeBatchElement Nothing body = body
encodeBatchElement signedMsg_ body = buildBytes $ batchElement signedMsg_ body

batchElement :: Maybe SignedMsg -> ByteString -> SizedBuilder
batchElement Nothing body = BB.bytes body
batchElement (Just SignedMsg {chatBinding, signatures}) body =
  BB.char '/' <> smpEncode (chatBinding, signatures, Tail body)

data MsgBatch = MsgBatch ByteString [SndMessage]

-- | Batches SndMessages in [Either ChatError SndMessage] into batches of ByteStrings.
-- BMJson mode: JSON arrays like [msg1,msg2,...]
-- BMBinary mode: Binary format =<count>(<len:2><body>)*
-- Preserves original errors in the list.
-- If a single element is passed, it is returned as is.
-- If a message body exceeds maxLen, it is returned as ChatError; a larger element, as with a signature, is compressed when sent.
-- Elements are encoded with signature prefix via encodeBatchElement.
batchMessages :: BatchMode -> Maybe Int -> [Either ChatError SndMessage] -> [Either ChatError MsgBatch]
batchMessages mode maxLen_ = addBatch . foldr addToBatch ([], [], [], 0, 0)
  where
    maxLen = fromMaybe maxEncodedMsgLength maxLen_
    addToBatch :: Either ChatError SndMessage -> ([Either ChatError MsgBatch], [SizedBuilder], [SndMessage], Int, Int) -> ([Either ChatError MsgBatch], [SizedBuilder], [SndMessage], Int, Int)
    addToBatch (Left err) acc = (Left err : addBatch acc, [], [], 0, 0) -- step over original error
    addToBatch (Right msg@SndMessage {msgBody}) acc@(batches, bodies, msgs, len, n)
      | n' <= maxBatchElementCount && batchLen mode len' n' <= maxLen = (batches, body : bodies, msg : msgs, len', n')
      | maybe True (B.length msgBody <=) maxLen_ = (addBatch acc, [body], [msg], msgLen, 1)
      | otherwise = (errLarge msg : addBatch acc, [], [], 0, 0)
      where
        body = batchElement (elementSig msg) msgBody
        msgLen = builderLength body
        len' = len + msgLen
        n' = n + 1
        errLarge SndMessage {msgId} = Left $ ChatError $ CEInternalError ("large message " <> show msgId)
    addBatch :: ([Either ChatError MsgBatch], [SizedBuilder], [SndMessage], Int, Int) -> [Either ChatError MsgBatch]
    addBatch (batches, bodies, msgs, _, n)
      | n == 0 = batches
      | otherwise =
          let encoded = case msgs of
                [msg@SndMessage {msgBody}] -> encodeBatchElement (elementSig msg) msgBody
                _ -> encodeBatch mode bodies
           in Right (MsgBatch encoded msgs) : batches
    elementSig :: SndMessage -> Maybe SignedMsg
    elementSig SndMessage {signedMsg_} = if mode == BMBinary then signedMsg_ else Nothing

-- | Batches delivery tasks into (batch if any task was accepted, accepted, large).
-- Always uses binary batch format for relay groups.
batchDeliveryTasks1 :: VersionRangeChat -> Int -> NonEmpty MessageDeliveryTask -> (Maybe ByteString, [MessageDeliveryTask], [MessageDeliveryTask])
batchDeliveryTasks1 _vr maxLen = toResult . addToBatch ([], [], [], 0, 0) . L.toList
  where
    addToBatch :: ([SizedBuilder], [MessageDeliveryTask], [MessageDeliveryTask], Int, Int) -> [MessageDeliveryTask] -> ([SizedBuilder], [MessageDeliveryTask], [MessageDeliveryTask], Int, Int)
    addToBatch acc [] = acc
    addToBatch acc@(msgBodies, accepted, large, len, n) (task : tasks)
      -- element can't fit even a singleton batch (4-byte binary-batch framing), and its message is over the raw limit
      | msgLen + 4 > maxLen && bodyLen > maxEncodedMsgLength = addToBatch (msgBodies, accepted, task : large, len, n) tasks
      -- fits: include in batch
      -- batch overhead: '=' + count (2) + 2-byte length prefix per element
      | n + 1 <= maxBatchElementCount && len' + (n + 1) * 2 + 2 <= maxLen = addToBatch (msgBody : msgBodies, task : accepted, large, len', n + 1) tasks
      | n == 0 = ([msgBody], [task], large, msgLen, 1)
      -- doesn't fit: stop adding further messages
      | otherwise = acc
      where
        MessageDeliveryTask {fwdSender, brokerTs = fwdBrokerTs, verifiedMsg} = task
        (msgBody, bodyLen) = encodeFwdElementBodyLen GrpMsgForward {fwdSender, fwdBrokerTs} verifiedMsg
        msgLen = builderLength msgBody
        len' = len + msgLen
    toResult :: ([SizedBuilder], [MessageDeliveryTask], [MessageDeliveryTask], Int, Int) -> (Maybe ByteString, [MessageDeliveryTask], [MessageDeliveryTask])
    toResult (msgBodies, accepted, large, _, _) =
      let encoded = encodeBinaryBatch (reverse msgBodies)
          body = if null accepted then Nothing else Just encoded
       in (body, reverse accepted, reverse large)

-- | Pack pre-encoded elements into binary batches within maxLen, preserving order.
-- Elements may mix forward ('encodeFwdElement') and authored ('batchElement')
-- forms; the receiver parses each by prefix. Also returns the count dropped as too large.
-- Each element comes with the length of its message body; too large is over maxLen alone, with a message body over the raw limit.
batchElements :: Int -> [(SizedBuilder, Int)] -> ([ByteString], Int)
batchElements maxLen = finish . foldl' addToBatch ([], [], 0, 0, 0)
  where
    addToBatch (batches, elems, len, n, dropped) (el, bodyLen)
      | elLen + 4 > maxLen && bodyLen > maxEncodedMsgLength = (batches, elems, len, n, dropped + 1)
      | n + 1 <= maxBatchElementCount && len + elLen + (n + 1) * 2 + 2 <= maxLen = (batches, el : elems, len + elLen, n + 1, dropped)
      | n == 0 = (batches, [el], elLen, 1, dropped)
      | otherwise = (closeBatch elems : batches, [el], elLen, 1, dropped)
      where
        elLen = builderLength el
    closeBatch elems = encodeBinaryBatch (reverse elems)
    finish (batches, elems, _, n, dropped)
      | n == 0 = (reverse batches, dropped)
      | otherwise = (reverse (closeBatch elems : batches), dropped)

-- | Encode a batch element for relay groups: ><GrpMsgForward>[/<sigs>]<body>.
encodeFwdElement :: GrpMsgForward -> VerifiedMsg 'Json -> SizedBuilder
encodeFwdElement fwd = fst . encodeFwdElementBodyLen fwd

encodeFwdElementBodyLen :: GrpMsgForward -> VerifiedMsg 'Json -> (SizedBuilder, Int)
encodeFwdElementBodyLen fwd verifiedMsg = (BB.char '>' <> smpEncode fwd <> batchElement signedMsg_ msgBody, B.length msgBody)
  where
    (_, signedMsg_, msgBody) = verifiedMsgParts verifiedMsg

encodeBatch :: BatchMode -> [SizedBuilder] -> ByteString
encodeBatch _ [] = mempty
encodeBatch BMJson msgs = buildBytes $ BB.char '[' <> BB.joinWith ',' msgs <> BB.char ']'
encodeBatch BMBinary msgs = encodeBinaryBatch msgs

-- Always uses batch format (no single-element shortcut) since elements may have F prefix.
encodeBinaryBatch :: [SizedBuilder] -> ByteString
encodeBinaryBatch [] = mempty
encodeBinaryBatch msgs = buildBytes $ BB.char '=' <> smpEncodeList (map Large msgs)

-- Returns length the batch would have if encoded.
-- `len` - the total length of all `n` encoded elements (including signature prefixes)
batchLen :: BatchMode -> Int -> Int -> Int
batchLen _ _ 0 = 0
batchLen _ len 1 = len
batchLen BMJson len n = len + n + 1 -- (n - 1) commas + 2 brackets
batchLen BMBinary len n = len + n * 2 + 2 -- 2-byte length prefix per element + '=' + count

-- | Largest element that fits a singleton 'encodeBinaryBatch' inside an
-- agent SMP message: '=' + count(1) + Word16 length prefix(2) = 4 bytes
-- of framing on top of the element.
maxBatchElementSize :: Int
maxBatchElementSize = maxEncodedMsgLength - 4

-- | Sort key for the profile packers. No-image profiles are processed
-- first so they pack densely; image-bearing profiles take any remaining
-- space or spill to overflow.
hasImage :: GroupMember -> Bool
hasImage GroupMember {memberProfile = LocalProfile {image}} = isJust image

-- | Greedy-pack profile elements with 'body' (no-image members first)
-- while the result fits 'maxLen'. Returns (extBody, accepted, overflow,
-- large): the senders whose profile is now inline, the labeled elements
-- that did not fit, and the senders whose element doesn't fit even a
-- singleton batch (must be dropped — equivalent to 'batchMessages'
-- 'errLarge').
--
-- Precondition on 'body': must be either 'B.empty' or output of
-- 'encodeBinaryBatch' — the function reads byte 1 as the existing
-- element count and drops bytes 0-1 before reassembly. Passing
-- arbitrary bytes produces malformed output.
batchProfilesWithBody :: Int -> ByteString -> [(GroupMember, ByteString)] -> (ByteString, [GroupMember], [(GroupMember, ByteString)], [GroupMember])
batchProfilesWithBody maxLen body labeled =
  let (_, _, acceptedPairs, overflow, large) =
        foldl' step initState (sortBy (compare `on` (hasImage . fst)) labeled)
   in (buildBody acceptedPairs, map fst acceptedPairs, overflow, large)
  where
    initEmpty = B.null body
    initLen = B.length body
    initCount = if initEmpty then 0 else ord (B.index body 1)
    -- (predicted total bytes, predicted count, accepted pairs, overflow, large)
    initState = (initLen, initCount, [], [], [])
    step (totalLen, count, acceptedPairs, overflow, large) (s, e)
      | B.length e + 4 > maxLen = (totalLen, count, acceptedPairs, overflow, s : large)
      | count >= maxBatchElementCount = full
      | candidateLen <= maxLen = (candidateLen, count + 1, (s, e) : acceptedPairs, overflow, large)
      | otherwise = full
      where
        full = (totalLen, count, acceptedPairs, (s, e) : overflow, large)
        -- First element on an empty body costs '=' + count(1) + Word16(2) + element;
        -- every subsequent element costs just Word16(2) + element.
        candidateLen
          | initEmpty && null acceptedPairs = 4 + B.length e
          | otherwise = totalLen + 2 + B.length e
    -- Assemble the final body once: existing tail (sans '=' + count) with
    -- the accepted elements (each length-prefixed) inserted in front, and
    -- a refreshed count byte.
    buildBody :: [(GroupMember, ByteString)] -> ByteString
    buildBody [] = body
    buildBody acceptedPairs =
      let prefixedNew = foldMap (smpEncode . Large . snd) acceptedPairs
          newCount = initCount + length acceptedPairs
          tail_ = if initEmpty then B.empty else B.drop 2 body
       in buildBytes $ BB.char '=' <> BB.word8 (fromIntegral newCount) <> prefixedNew <> BB.bytes tail_

-- | Pack labeled profile elements into one or more (batch, senders)
-- pairs, each bounded by 'maxLen', plus a list of senders whose element
-- doesn't fit even a singleton batch (must be dropped — equivalent to
-- 'batchMessages' 'errLarge'). No-image members first (matches
-- 'batchProfilesWithBody').
batchProfiles :: Int -> [(GroupMember, ByteString)] -> ([(ByteString, [GroupMember])], [GroupMember])
batchProfiles maxLen =
  finish . foldr addToBatch ([], [], [], 0, 0, []) . sortBy (compare `on` (Down . hasImage . fst))
  where
    addToBatch :: (GroupMember, ByteString) -> ([(ByteString, [GroupMember])], [ByteString], [GroupMember], Int, Int, [GroupMember]) -> ([(ByteString, [GroupMember])], [ByteString], [GroupMember], Int, Int, [GroupMember])
    addToBatch (s, e) acc@(batches, elems, members, len, n, large)
      | B.length e + 4 > maxLen = (batches, elems, members, len, n, s : large)
      -- batch overhead: '=' + count (2) + 2-byte length prefix per element
      | n + 1 <= maxBatchElementCount && len + B.length e + (n + 1) * 2 + 2 <= maxLen =
          (batches, e : elems, s : members, len + B.length e, n + 1, large)
      -- doesn't fit current — flush and start new with this element alone
      | otherwise =
          (flush acc, [e], [s], B.length e, 1, large)
    flush :: ([(ByteString, [GroupMember])], [ByteString], [GroupMember], Int, Int, [GroupMember]) -> [(ByteString, [GroupMember])]
    flush (batches, _, _, _, 0, _) = batches
    flush (batches, elems, members, _, _, _) =
      (encodeBinaryBatch $ map BB.bytes elems, members) : batches
    finish acc@(_, _, _, _, _, large) = (flush acc, large)
