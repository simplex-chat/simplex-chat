{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Simplex.Chat.Image
  ( ImageFormat (..),
    ColourProfile (..),
    ImageLimits (memoryLimitMB),
    ImageInfo (..),
    ShownFrames (..),
    DisplayImage (displayInfo),
    PreparedOutput (..),
    PrepareBox (..),
    pickedImageLimits,
    receivedImageLimits,
    sandboxDecodable,
    tiffSignature,
    tiffCameraRaw,
    openDisplayImage,
    openPickedImage,
    writeDisplayFrame,
    closeDisplayImage,
    resizePremultiplied,
    prepareImage,
    prepareImageFrom,
    prepareOne,
    preparedOne,
    pixelTimeoutMs,
    decodeNsPerPixel,
    prepareNsPerPixel,
    maxDecodeMemoryMB,
  )
where

import Codec.Picture (Image (..), Pixel (..), PixelRGBA8 (..), generateImage, pixelMap)
import qualified Codec.Picture.STBIR as STBIR
import qualified Codec.Picture.Sandbox as Sandbox
import Control.Exception (evaluate, finally)
import Control.Monad (forM, forM_, guard, (<=<))
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64.Lazy as LB64
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.FileEmbed (embedFile)
import Data.Int (Int32, Int64)
import Data.List (find)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import Data.Word (Word8)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, nullPtr, plusPtr)

data ImageFormat = IFJpeg | IFPng

data ColourProfile = CPNone | CPDisplayP3
  deriving (Eq, Show)

data ImageLimits = ImageLimits
  { maxPixels :: Int,
    memoryLimitMB :: Int
  }

pickedImageLimits :: ImageLimits
pickedImageLimits = ImageLimits {maxPixels = maxImagePixels, memoryLimitMB = maxDecodeMemoryMB}

receivedImageLimits :: ImageLimits
receivedImageLimits = ImageLimits {maxPixels = maxDisplaySide * maxDisplaySide, memoryLimitMB = 128}

data ImageInfo = ImageInfo
  { frameWidth :: Int,
    frameHeight :: Int,
    frameCount :: Int,
    loopCount :: Int,
    hasAlpha :: Bool,
    frameProfile :: ColourProfile,
    shownFrames :: ShownFrames
  }
  deriving (Eq, Show)

data ShownFrames = AllFrames | FirstFrame | FirstFrameBeyondReceivedLimits
  deriving (Eq, Show)

data DisplayImage = DisplayImage
  { displayInfo :: ImageInfo,
    displayFrames :: DisplayFrames
  }

data DisplayFrames = SessionFrames Sandbox.Frames | StillFrame (Image PixelRGBA8)

data PreparedOutput = PreparedBytes (Maybe ImageFormat) Int64 | PreparedDataUri Int64

data PrepareBox = DisplayBox | ShareBox

prepareImage :: ImageLimits -> PrepareBox -> Bool -> [PreparedOutput] -> ByteString -> IO (Either String [Either String LB.ByteString])
prepareImage limits box square outputs s
  | sandboxDecodable s = prepareWith (`Sandbox.readImageHeader` s) (`Sandbox.prepareImage` s) limits box square outputs
  | otherwise = pure $ Left "unsupported image format"

prepareImageFrom :: ImageLimits -> PrepareBox -> Bool -> [PreparedOutput] -> Sandbox.Input -> IO (Either String [Either String LB.ByteString])
prepareImageFrom limits box square outputs input = prepareWith (`Sandbox.readImageHeaderFrom` input) (`Sandbox.prepareImageFrom` input) limits box square outputs

prepareWith :: (Sandbox.Limits -> IO (Either String Sandbox.ImageHeader)) -> (Sandbox.PrepareOptions -> IO (Either String [Either String Sandbox.Prepared])) -> ImageLimits -> PrepareBox -> Bool -> [PreparedOutput] -> IO (Either String [Either String LB.ByteString])
prepareWith readHeader prepare limits@ImageLimits {maxPixels} box square outputs = runExceptT $ do
  header <- ExceptT $ readHeader $ headerLimits limits
  zipWith encoded outputs <$> ExceptT (prepare $ options header)
  where
    options header =
      Sandbox.PrepareOptions
        { Sandbox.prepareLimits = pixelLimits prepareNsPerPixel limits header,
          Sandbox.prepareMaxPixels = maxPixels,
          Sandbox.prepareBox = case box of
            DisplayBox -> Sandbox.HalvedWithin maxDisplaySide
            ShareBox -> Sandbox.FittedWithin maxSharedSide,
          Sandbox.prepareSquare = square,
          Sandbox.prepareOutputs = map request outputs
        }
    request = \case
      PreparedBytes format maxSize -> Sandbox.PrepareFile (maybe Sandbox.PrepareAuto preparedFormat format) (fromIntegral maxSize)
      PreparedDataUri maxSize -> Sandbox.PrepareDataUri (fromIntegral maxSize)
    preparedFormat = \case
      IFJpeg -> Sandbox.PrepareJPEG
      IFPng -> Sandbox.PreparePNG
    encoded output = fmap $ \Sandbox.Prepared {Sandbox.preparedFormat = format, Sandbox.preparedBytes} -> case output of
      PreparedBytes {} -> LB.fromStrict preparedBytes
      -- iOS and Android apps decode only the "jpg" mime type
      PreparedDataUri _ -> "data:image/" <> (if format == Sandbox.PreparedPNG then "png" else "jpg") <> ";base64," <> LB64.encode (LB.fromStrict preparedBytes)

prepareOne :: ImageLimits -> Bool -> PreparedOutput -> ByteString -> IO (Either String LB.ByteString)
prepareOne limits square output s = preparedOne <$> prepareImage limits DisplayBox square [output] s

preparedOne :: Either String [Either String a] -> Either String a
preparedOne = \case
  Right [prepared] -> prepared
  Right _ -> Left "invalid prepared image"
  Left e -> Left e

decodeOptions :: ImageLimits -> Sandbox.ImageHeader -> (Sandbox.ImageHeader -> Either String (Int, Int)) -> Sandbox.DecodeOptions
decodeOptions limits header outputSize =
  Sandbox.DecodeOptions
    { Sandbox.limits = pixelLimits decodeNsPerPixel limits header,
      Sandbox.maxPixels = maxPixels limits,
      Sandbox.outputSize = outputSize
    }

headerLimits :: ImageLimits -> Sandbox.Limits
headerLimits ImageLimits {memoryLimitMB} = Sandbox.defaultLimits {Sandbox.memoryLimitMB = memoryLimitMB, Sandbox.timeoutMs = baseTimeoutMs}

pixelLimits :: Integer -> ImageLimits -> Sandbox.ImageHeader -> Sandbox.Limits
pixelLimits nsPerPixel limits Sandbox.ImageHeader {Sandbox.width, Sandbox.height} =
  (headerLimits limits) {Sandbox.timeoutMs = pixelTimeoutMs nsPerPixel limits (width, height)}

pixelTimeoutMs :: Integer -> ImageLimits -> (Int, Int) -> Int
pixelTimeoutMs nsPerPixel ImageLimits {maxPixels} (w, h) = baseTimeoutMs + fromInteger (min (toInteger maxPixels) (toInteger w * toInteger h) * nsPerPixel `div` 1000000)

dctScaled :: Int -> Int -> Int
dctScaled scale side = (side + scale - 1) `div` scale

sandboxDecodable :: ByteString -> Bool
sandboxDecodable s
  | tiffSignature s = not $ tiffCameraRaw s s
  | otherwise =
      any (`B.isPrefixOf` s) ["\xFF\xD8", "\x89PNG\r\n\x1a\n", "GIF87a", "GIF89a", "BM"]
        || ("RIFF" `B.isPrefixOf` s && "WEBP" `B.isPrefixOf` B.drop 8 s)

tiffSignature :: ByteString -> Bool
tiffSignature s = any (`B.isPrefixOf` s) ["II*\0", "MM\0*"]

tiffCameraRaw :: ByteString -> ByteString -> Bool
tiffCameraRaw start tiff = "CR\2" `B.isPrefixOf` B.drop 8 start || any rawEntry (tiffEntries tiff)
  where
    rawEntry (tag, _, value) = tag == 330 || tag == 50706 || (tag == 254 && maybe False odd value) || (tag == 262 && value `elem` [Just 32803, Just 34892])

openDisplayImage :: ImageLimits -> (Int, Int) -> ByteString -> IO (Either String DisplayImage)
openDisplayImage limits box s = runExceptT $ do
  header <- ExceptT $ Sandbox.readImageHeader (headerLimits limits) s
  frames <- ExceptT $ Sandbox.openFrames (decodeOptions limits header $ Right . snd . plan) (fst . plan) s
  let Sandbox.ImageHeader {Sandbox.width, Sandbox.height, Sandbox.frameCount, Sandbox.loopCount} = Sandbox.framesHeader frames
      Sandbox.Metadata {Sandbox.iccProfile, Sandbox.exif} = Sandbox.framesMetadata frames
      orientation = exifOrientation exif
      size = Sandbox.framesSize frames
      stillSize = sizeWithin box $ orientedSize orientation (width, height)
      stillShown = if frameCount > 1 then FirstFrame else AllFrames
      displayImage (w, h) (count, loops) shown displayFrames =
        DisplayImage {displayInfo = ImageInfo {frameWidth = w, frameHeight = h, frameCount = count, loopCount = loops, hasAlpha = Sandbox.framesAlpha frames, frameProfile = maybe CPNone colourProfile iccProfile, shownFrames = shown}, displayFrames}
  case Sandbox.framesPlayback frames of
    Sandbox.Animation -> pure $ displayImage size (frameCount, loopCount) AllFrames $ SessionFrames frames
    Sandbox.Still
      | orientation == 1 && size == stillSize -> pure $ displayImage size (1, 1) stillShown $ SessionFrames frames
      | otherwise -> do
          frame <- ExceptT $ readStillFrame frames `finally` Sandbox.closeFrames frames
          let still@Image {imageWidth, imageHeight} = resizePremultiplied stillSize $ orientPixels orientation frame
          liftIO $ evaluate $ displayImage (imageWidth, imageHeight) (1, 1) stillShown $ StillFrame still
  where
    plan = displayPlan box s

openPickedImage :: (Int, Int) -> ByteString -> IO (Either String DisplayImage)
openPickedImage box s =
  openDisplayImage pickedImageLimits box s >>= \case
    Right image@DisplayImage {displayInfo = ImageInfo {shownFrames = FirstFrame}} -> do
      closeDisplayImage image
      openDisplayImage receivedImageLimits box s >>= \case
        Left _ -> fmap beyondReceivedLimits <$> openDisplayImage pickedImageLimits box s
        received -> pure received
    opened -> pure opened
  where
    beyondReceivedLimits image@DisplayImage {displayInfo} = image {displayInfo = displayInfo {shownFrames = FirstFrameBeyondReceivedLimits}}

displayPlan :: (Int, Int) -> ByteString -> Sandbox.ImageHeader -> (Sandbox.Playback, (Int, Int))
displayPlan box s header@Sandbox.ImageHeader {Sandbox.width, Sandbox.height, Sandbox.frameCount}
  | animated = (Sandbox.Animation, sizeWithin box (width, height))
  | otherwise = (Sandbox.Still, displayDecodeSize box s header)
  where
    animated =
      frameCount >= 2
        && frameCount <= 1000
        && max width height <= 4096
        && width * height <= 1920 * 1920
        && B.length s <= 32 * 1048576

readStillFrame :: Sandbox.Frames -> IO (Either String (Image PixelRGBA8))
readStillFrame frames = do
  let (w, h) = Sandbox.framesSize frames
  pixels <- VSM.unsafeNew $ w * h * 4
  written <- VSM.unsafeWith pixels $ \p -> Sandbox.nextFrame frames Sandbox.PremultipliedRGBA p $ w * 4
  forM written $ \_ -> Image w h <$> VS.unsafeFreeze pixels

writeDisplayFrame :: DisplayImage -> Sandbox.PixelFormat -> Ptr Word8 -> Int -> IO (Either String Int)
writeDisplayFrame DisplayImage {displayInfo = ImageInfo {frameWidth}, displayFrames} format pixels rowBytes
  | pixels == nullPtr || rowBytes < 4 * frameWidth = pure $ Left "invalid frame buffer"
  | otherwise = case displayFrames of
      SessionFrames frames -> Sandbox.nextFrame frames format pixels rowBytes
      StillFrame frame -> Right 0 <$ writeRows (formatted frame)
  where
    formatted = case format of
      Sandbox.PremultipliedRGBA -> id
      Sandbox.PremultipliedBGRA -> pixelMap $ \(PixelRGBA8 r g b a) -> PixelRGBA8 b g r a
    writeRows Image {imageWidth, imageHeight, imageData} =
      VS.unsafeWith imageData $ \source -> forM_ [0 .. imageHeight - 1] $ \y ->
        copyBytes (pixels `plusPtr` (y * rowBytes)) (source `plusPtr` (y * imageWidth * 4)) (imageWidth * 4)

closeDisplayImage :: DisplayImage -> IO ()
closeDisplayImage DisplayImage {displayFrames} = case displayFrames of
  SessionFrames frames -> Sandbox.closeFrames frames
  StillFrame _ -> pure ()

displayDecodeSize :: (Int, Int) -> ByteString -> Sandbox.ImageHeader -> (Int, Int)
displayDecodeSize (bw, bh) s Sandbox.ImageHeader {Sandbox.format, Sandbox.width, Sandbox.height} = case format of
  Sandbox.JPEG -> fromMaybe (width, height) $ find covers [(dctScaled scale width, dctScaled scale height) | scale <- [8, 4, 2]]
  Sandbox.PNG -> (w1, h1)
  Sandbox.WebP -> (max w $ webpMinSide width, max h $ webpMinSide height)
  Sandbox.GIF -> (w1, h1)
  Sandbox.BMP -> (w1, h1)
  Sandbox.TIFF -> sizeWithin (orientedSize (exifOrientation $ Just s) (bw, bh)) (width, height)
  where
    (w1, h1) = sizeWithin (bw, bh) (width, height)
    (w2, h2) = sizeWithin (bh, bw) (width, height)
    (w, h) = (max w1 w2, max h1 h2)
    (jpegW, jpegH) = sizeWithin (orientedSize (exifOrientation $ Sandbox.jpegExif s) (bw, bh)) (width, height)
    covers (w', h') = w' >= jpegW && h' >= jpegH
    webpMinSide side = (side + 255) `div` 256

sizeWithin :: (Int, Int) -> (Int, Int) -> (Int, Int)
sizeWithin (bw, bh) (w, h) = (scaled w, scaled h)
  where
    scale = minimum [1, fromIntegral bw / fromIntegral w, fromIntegral bh / fromIntegral h] :: Double
    scaled side = max 1 $ round $ fromIntegral side * scale

orientedSize :: Int -> (Int, Int) -> (Int, Int)
orientedSize orientation (w, h)
  | orientation >= 5 = (h, w)
  | otherwise = (w, h)

resizePremultiplied :: (Int, Int) -> Image PixelRGBA8 -> Image PixelRGBA8
resizePremultiplied size@(w, h) img
  | hasSize size img = img
  | otherwise = pixelMap withinAlpha $ STBIR.resize STBIR.defaultOptions {STBIR.flags = [STBIR.flag_ALPHA_PREMULTIPLIED]} w h img
  where
    withinAlpha (PixelRGBA8 r g b a) = PixelRGBA8 (min r a) (min g a) (min b a) a

exifOrientation :: Maybe ByteString -> Int
exifOrientation exif = fromMaybe 1 $ listToMaybe [v | (0x0112, 3, Just v) <- maybe [] tiffEntries exif, v >= 1 && v <= 8]

tiffEntries :: ByteString -> [(Int, Int, Maybe Int)]
tiffEntries tiff = fromMaybe [] $ do
  order <- case B.take 2 tiff of
    "II" -> Just B.reverse
    "MM" -> Just id
    _ -> Nothing
  let field n i
        | i < 0 || B.length bytes /= n = Nothing
        | otherwise = Just $ B.foldl' (\a b -> a * 256 + fromIntegral b) 0 $ order bytes
        where
          bytes = B.take n $ B.drop i tiff
      u16 = field 2
  ifd <- field 4 4
  entries <- u16 ifd
  pure
    [ (tag, kind, value)
      | e <- [ifd + 2 + 12 * k | k <- [0 .. entries - 1]],
        Just tag <- [u16 e],
        Just kind <- [u16 (e + 2)],
        let value = case kind of
              3 -> u16 (e + 8)
              4 -> field 4 (e + 8)
              _ -> Nothing
    ]

orientPixels :: Pixel a => Int -> Image a -> Image a
orientPixels orientation img@Image {imageWidth = w, imageHeight = h} = case orientation of
  2 -> generateImage (\x y -> pixelAt img (w - 1 - x) y) w h
  3 -> generateImage (\x y -> pixelAt img (w - 1 - x) (h - 1 - y)) w h
  4 -> generateImage (\x y -> pixelAt img x (h - 1 - y)) w h
  5 -> generateImage (\x y -> pixelAt img y x) h w
  6 -> generateImage (\x y -> pixelAt img y (h - 1 - x)) h w
  7 -> generateImage (\x y -> pixelAt img (w - 1 - y) (h - 1 - x)) h w
  8 -> generateImage (\x y -> pixelAt img (w - 1 - y) x) h w
  _ -> img

colourProfile :: ByteString -> ColourProfile
colourProfile profile = fromMaybe CPNone $ do
  primaries <- iccPrimaries profile
  p3Primaries <- iccPrimaries displayP3
  CPDisplayP3 <$ guard (and $ zipWith (\v v' -> abs (v - v') <= 2) primaries p3Primaries)

iccPrimaries :: ByteString -> Maybe [Integer]
iccPrimaries profile = do
  guard $ slice 16 4 == Just "RGB " && slice 20 4 == Just "XYZ "
  count <- unsigned <$> slice 128 4
  table <- slice 132 (12 * count)
  concat <$> mapM (colorant <=< tagEntry table) ["rXYZ", "gXYZ", "bXYZ"]
  where
    tagEntry entries sig
      | B.null entries = Nothing
      | B.take 4 entries == sig = Just $ B.take 12 entries
      | otherwise = tagEntry (B.drop 12 entries) sig
    colorant entry = do
      let offset = unsigned $ B.take 4 $ B.drop 4 entry
          size = unsigned $ B.drop 8 entry
      guard $ size >= 20
      tag <- slice offset size
      guard $ "XYZ " `B.isPrefixOf` tag
      pure [s15Fixed16 $ B.take 4 $ B.drop i tag | i <- [8, 12, 16]]
    slice i n
      | i + n > toInteger (B.length profile) = Nothing
      | otherwise = Just $ B.take (fromInteger n) $ B.drop (fromInteger i) profile
    unsigned = B.foldl' (\a b -> a * 256 + toInteger b) 0
    s15Fixed16 = toInteger . (fromInteger :: Integer -> Int32) . unsigned

displayP3 :: ByteString
displayP3 = $(embedFile "src/Simplex/Chat/Image/DisplayP3-v4.icc")

maxDisplaySide :: Int
maxDisplaySide = 4320

maxSharedSide :: Int
maxSharedSide = 2000

baseTimeoutMs :: Int
baseTimeoutMs = 10000

decodeNsPerPixel :: Integer
decodeNsPerPixel = 2000

prepareNsPerPixel :: Integer
prepareNsPerPixel = 50000

maxImagePixels :: Int
maxImagePixels = 2 ^ (28 :: Int)

maxDecodeMemoryMB :: Int
#if defined(mobileBuild)
maxDecodeMemoryMB = 512
#else
maxDecodeMemoryMB = 1024
#endif

hasSize :: (Int, Int) -> Image a -> Bool
hasSize (w, h) img = imageWidth img == w && imageHeight img == h

