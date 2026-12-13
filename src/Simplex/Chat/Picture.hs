{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Simplex.Chat.Picture
  ( Input (..),
    Limits (..),
    pickedLimits,
    pickedWithin,
    othersLimits,
    Opened (..),
    Info (..),
    S.ColourProfile (..),
    S.Failure (..),
    S.PixelFormat (..),
    S.PrepareBox (..),
    S.PrepareFormat (..),
    S.PrepareOutput (..),
    S.Frames,
    displayBox,
    shareBox,
    open,
    S.nextFrame,
    S.closeFrames,
    prepare,
    prepareOne,
    failureText,
    S.bmpFileHeader,
    maxDecodeMemoryMB,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Lazy as LB
import Data.Int (Int64)
import Data.List (find)
import Data.Maybe (fromMaybe)
import Foreign.C.Types (CInt)
import GHC.IO.Handle.FD (fdToHandle)
import qualified Simplex.Chat.MediaSandbox as S
import System.Posix.Internals (c_close)
import UnliftIO (IOMode (..), bracket, hClose, hFileSize, onException, tryIO, withBinaryFile)

data Input = InputBytes ByteString | InputFile FilePath | InputFd CInt

data Limits = Limits
  { maxPixels :: Int,
    maxFileBytes :: Int64,
    memoryMB :: Int
  }

pickedLimits :: Limits
pickedLimits = pickedWithin maxDecodeMemoryMB

pickedWithin :: Int -> Limits
pickedWithin memoryMB = Limits {maxPixels = 2 ^ (28 :: Int), maxFileBytes = fromIntegral memoryMB * 1048576, memoryMB}

othersLimits :: Limits
othersLimits = Limits {maxPixels = maxDisplaySide * maxDisplaySide, maxFileBytes = 128 * 1048576, memoryMB = 128}

data Opened = OpenedStill | OpenedAnimation | OpenedFirstFrame | OpenedBeyondOthers
  deriving (Eq, Show)

data Info = Info
  { width :: Int,
    height :: Int,
    frameCount :: Int,
    loopCount :: Int,
    hasAlpha :: Bool,
    profile :: S.ColourProfile
  }
  deriving (Eq, Show)

displayBox :: S.PrepareBox
displayBox = S.HalvedWithin maxDisplaySide

shareBox :: S.PrepareBox
shareBox = S.FittedWithin 2000

open :: Limits -> Input -> (Int, Int) -> IO (Either S.Failure (Opened, Info, S.Frames))
open limits@Limits {maxPixels} input box@(boxWidth, boxHeight)
  | boxWidth < 1 || boxHeight < 1 = pure $ Left $ S.FRefused "invalid picture box"
  | otherwise = withSource limits input $ \source fileBytes -> do
      let playback header = if openedAs fileBytes header == OpenedAnimation then S.Animation else S.Still
          options = S.DecodeOptions {S.limits = sandboxLimits 2000 limits, S.maxPixels = maxPixels, S.outputSize = \header -> Right $ frameSize box (playback header) header}
      fmap (\frames -> (openedAs fileBytes $ S.framesHeader frames, info frames, frames)) <$> S.openFramesSource options playback source
  where
    info frames =
      let (w, h) = S.framesSize frames
          S.ImageHeader {S.frameCount, S.loopCount} = S.framesHeader frames
       in Info {width = w, height = h, frameCount, loopCount, hasAlpha = S.framesAlpha frames, profile = S.framesProfile frames}

openedAs :: Int64 -> S.ImageHeader -> Opened
openedAs fileBytes S.ImageHeader {S.frameCount, S.width, S.height}
  | frameCount < 2 = OpenedStill
  | frameCount <= 1000 && max width height <= 4096 && pixels <= 1920 * 1920 && fileBytes <= 32 * 1048576 = OpenedAnimation
  | pixels > toInteger (maxPixels othersLimits) || fileBytes > maxFileBytes othersLimits = OpenedBeyondOthers
  | otherwise = OpenedFirstFrame
  where
    pixels = toInteger width * toInteger height

frameSize :: (Int, Int) -> S.Playback -> S.ImageHeader -> (Int, Int)
frameSize (boxWidth, boxHeight) playback S.ImageHeader {S.format, S.width, S.height, S.orientation} = case (playback, format) of
  (S.Still, S.JPEG) -> fromMaybe (width, height) $ find covers [(dctScaled s width, dctScaled s height) | s <- [8, 4, 2]]
  (S.Still, S.WebP) -> (maximum [w, w', webpMinimum width], maximum [h, h', webpMinimum height])
  _ -> (w, h)
  where
    box@(sourceWidth, sourceHeight) = if orientation >= 5 then (boxHeight, boxWidth) else (boxWidth, boxHeight)
    (w, h) = sizeWithin box (width, height)
    (w', h') = sizeWithin (sourceHeight, sourceWidth) (width, height)
    covers (w'', h'') = w'' >= w && h'' >= h
    dctScaled s side = (side + s - 1) `div` s
    webpMinimum side = (side + 255) `div` 256

sizeWithin :: (Int, Int) -> (Int, Int) -> (Int, Int)
sizeWithin (boxWidth, boxHeight) (w, h) = (scaled w, scaled h)
  where
    scale = minimum [1, fromIntegral boxWidth / fromIntegral w, fromIntegral boxHeight / fromIntegral h] :: Double
    scaled side = max 1 $ round $ fromIntegral side * scale

prepare :: Limits -> Input -> S.PrepareBox -> Bool -> (Opened -> [S.PrepareOutput]) -> IO (Either S.Failure (Opened, [Either String ByteString]))
prepare limits@Limits {maxPixels} input box square outputs = withSource limits input $ \source fileBytes -> do
  let options = S.PrepareOptions {S.prepareLimits = sandboxLimits 50000 limits, S.prepareMaxPixels = maxPixels, S.prepareBox = box, S.prepareSquare = square, S.prepareOutputs = outputs . openedAs fileBytes}
      prepared (header, results) = let opened = openedAs fileBytes header in (opened, zipWith encoded (outputs opened) results)
  fmap prepared <$> S.prepareSource options source

prepareOne :: Limits -> Input -> Bool -> S.PrepareOutput -> IO (Either String ByteString)
prepareOne limits input square output =
  prepare limits input displayBox square (const [output]) >>= \case
    Right (_, [result]) -> pure result
    Right _ -> pure $ Left "invalid sandbox output"
    Left e -> pure $ Left $ failureText e

encoded :: S.PrepareOutput -> Either String S.Prepared -> Either String ByteString
encoded output = fmap $ \S.Prepared {S.preparedFormat, S.preparedBytes} -> case output of
  S.PrepareFile {} -> preparedBytes
  S.PrepareDataUri _ -> "data:image/" <> mime preparedFormat <> ";base64," <> B64.encode preparedBytes
  where
    mime = \case
      S.PreparedJPEG -> "jpg"
      S.PreparedPNG -> "png"

failureText :: S.Failure -> String
failureText = \case
  S.FUnsupported -> "unsupported image format"
  S.FTooLarge -> "image is too large"
  S.FRefused e -> e

withSource :: Limits -> Input -> (S.Source -> Int64 -> IO (Either S.Failure a)) -> IO (Either S.Failure a)
withSource Limits {maxFileBytes} input action = case input of
  InputBytes bytes -> fromBytes bytes
  InputFile path -> refusedOnError $ withBinaryFile path ReadMode fromHandle
  InputFd fd -> refusedOnError $ bracket (fdToHandle fd `onException` c_close fd) hClose fromHandle
  where
    fromBytes bytes = within (fromIntegral $ B.length bytes) $ action (S.Bytes bytes)
    fromHandle h =
      tryIO (hFileSize h) >>= \case
        Right size -> within (fromInteger size) $ \fileBytes -> S.handleInput h >>= \reader -> action (S.Reader reader) fileBytes
        Left _ -> fromBytes . LB.toStrict =<< LB.hGet h (fromIntegral maxFileBytes + 1)
    within fileBytes run
      | fileBytes > maxFileBytes = pure $ Left S.FTooLarge
      | otherwise = run fileBytes
    refusedOnError = fmap (either (Left . S.FRefused . show) id) . tryIO

sandboxLimits :: Int -> Limits -> S.Limits
sandboxLimits nsPerPixel Limits {memoryMB} = S.Limits {S.memoryLimitMB = memoryMB, S.timeoutMs = 10000, S.nsPerPixel = nsPerPixel}

maxDisplaySide :: Int
maxDisplaySide = 4320

maxDecodeMemoryMB :: Int
#if defined(mobileBuild)
maxDecodeMemoryMB = 512
#else
maxDecodeMemoryMB = 1024
#endif
