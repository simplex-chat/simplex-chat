{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Simplex.Chat.Messages.Parts
  ( eventText,
    setEventText,
    eventMoreParts,
    partsAfter,
    updateChanged,
    headStart,
    minEncodedSize,
    fitLongMsg,
    hasPreview,
    blockRoom,
    placeholderParts,
    splitAtJsonSize,
    jsonCharSize,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import qualified Data.Aeson as J
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy.Char8 as LB
import qualified Data.List.NonEmpty as L
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Foreign (lengthWord8)
import Simplex.Chat.Protocol
import Simplex.Chat.Types (B64UrlByteString (..), ImageData (..), SharedMsgId (..), VersionRangeChat)

eventText :: ChatMsgEvent e -> Maybe Text
eventText = \case
  XMsgNew MsgContainer {content} -> splittableText content
  XMsgUpdate {content} -> splittableText content
  _ -> Nothing

setEventText :: Text -> Maybe (L.NonEmpty MsgPart) -> ChatMsgEvent e -> ChatMsgEvent e
setEventText t ps = \case
  XMsgNew mc@MsgContainer {content} -> XMsgNew (mc :: MsgContainer) {content = withText content, moreParts = ps}
  XMsgUpdate {msgId, content, mentions, ttl, live, scope, asGroup, priority, asNew} ->
    XMsgUpdate {msgId, content = withText content, mentions, ttl, live, scope, asGroup, priority, asNew, moreParts = ps}
  ev -> ev
  where
    withText c = c {text = t} :: MsgContent

eventMoreParts :: ChatMsgEvent e -> Maybe (L.NonEmpty MsgPart)
eventMoreParts = \case
  XMsgNew MsgContainer {moreParts} -> moreParts
  XMsgUpdate {moreParts} -> moreParts
  _ -> Nothing

partsAfter :: Text -> L.NonEmpty MsgPart -> Text -> [Text]
partsAfter start parts t = maybe [] (matching $ L.toList parts) $ T.stripPrefix start t
  where
    matching (part@MsgPart {partLength} : ps) rest
      | msgPart cont == part = cont : matching ps rest'
      where
        (cont, rest') = T.splitAt partLength rest
    matching _ _ = []

updateChanged :: Maybe (L.NonEmpty MsgPart) -> MsgContent -> MsgContent -> Bool
updateChanged parts mc oldMC = case (parts, splittableText mc, splittableText oldMC) of
  (Just ps, Just start, Just t)
    | length conts == length ps -> (mc {text = start <> T.concat conts} :: MsgContent) /= oldMC
    | otherwise -> True
    where
      conts = partsAfter start ps t
  _ -> mc /= oldMC

headStart :: ChatMsgEvent e -> ChatMsgEvent e
headStart ev
  | isJust parts, Just t <- T.stripSuffix olderAppsLine =<< eventText ev = setEventText t parts ev
  | otherwise = ev
  where
    parts = eventMoreParts ev

minEncodedSize :: ChatMsgEvent e -> Int
minEncodedSize = \case
  XMsgNew MsgContainer {content, quote} -> contentSize content + maybe 0 (\QuotedMsg {content = qc} -> contentSize qc) quote
  XMsgUpdate {content} -> contentSize content
  _ -> 0
  where
    contentSize mc = maybe 0 lengthWord8 (splittableText mc) + previewSize mc
    previewSize = \case
      MCLink {preview = LinkPreview {image = ImageData i}} -> lengthWord8 i
      MCImage {image = ImageData i} -> lengthWord8 i
      MCVideo {image = ImageData i} -> lengthWord8 i
      _ -> 0

fitLongMsg :: VersionRangeChat -> ChatMsgEvent 'Json -> Maybe (ChatMsgEvent 'Json, [Text])
fitLongMsg vr = \case
  XMsgNew mc@MsgContainer {content, quote = Just QuotedMsg {msgRef, content = qc}}
    | hasPreview content, Just qt <- splittableText qc ->
        let withQuote t = XMsgNew (mc :: MsgContainer) {quote = Just QuotedMsg {msgRef, content = (qc {text = t} :: MsgContent)}}
            cutQuote n = withQuote $ fst $ splitAtJsonSize n qt
            noQuote = withQuote ""
            room = blockRoom vr noQuote
         in if room >= 0
              then Just (cutQuote room, [])
              else splitText (cutQuote $ blockRoom vr $ setEventText olderAppsLine (Just placeholderParts) noQuote) <|> splitText noQuote
  evt -> splitText evt
  where
    splitText ev = do
      t <- eventText ev
      let headRoom = blockRoom vr (setEventText olderAppsLine (Just placeholderParts) ev)
          (start, rest) = splitAtJsonSize headRoom t
      guard $ headRoom >= 0
      conts <- L.nonEmpty =<< contTexts maxMoreParts rest
      pure (setEventText (start <> olderAppsLine) (Just $ L.map msgPart conts) ev, L.toList conts)
    contRoom = blockRoom vr (XMsgCont placeholderMsgId "")
    contTexts :: Int -> Text -> Maybe [Text]
    contTexts n r
      | T.null r = Just []
      | n == 0 = Nothing
      | otherwise = (c :) <$> contTexts (n - 1) r'
      where
        (c, r') = splitAtJsonSize contRoom r

hasPreview :: MsgContent -> Bool
hasPreview = \case
  MCLink {} -> True
  MCImage {} -> True
  MCVideo {} -> True
  MCChat {} -> True
  _ -> False

blockRoom :: VersionRangeChat -> ChatMsgEvent 'Json -> Int
blockRoom vr e = case chatToAppMessage ChatMessage {chatVRange = vr, msgId = Just placeholderMsgId, chatMsgEvent = e} of
  AMJson m -> maxEncodedMsgLength - fromIntegral (LB.length $ J.encode m)

placeholderParts :: L.NonEmpty MsgPart
placeholderParts = placeholderPart L.:| replicate (maxMoreParts - 1) placeholderPart
  where
    placeholderPart = MsgPart {partLength = maxEncodedMsgLength, partHash = B64UrlByteString $ B.replicate 32 '0'}

placeholderMsgId :: SharedMsgId
placeholderMsgId = SharedMsgId $ B.replicate 16 '0'

splitAtJsonSize :: Int -> Text -> (Text, Text)
splitAtJsonSize n s
  | lengthWord8 s * 6 <= n = (s, "")
  | otherwise = T.splitAt (length $ takeWhile (<= n) $ scanl1 (+) $ map jsonCharSize $ T.unpack s) s

jsonCharSize :: Char -> Int
jsonCharSize = \case
  '"' -> 2
  '\\' -> 2
  '\n' -> 2
  '\r' -> 2
  '\t' -> 2
  c
    | c < '\x20' -> 6
    | c < '\x80' -> 1
    | c < '\x800' -> 2
    | c < '\x10000' -> 3
    | otherwise -> 4
