{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}

module Simplex.Chat.Image
  ( ImageFormat (..),
    ColourProfile (..),
    ImageLimits (memoryLimitMB),
    ImageInfo (..),
    ShownFrames (..),
    DisplayImage (displayInfo),
    pickedImageLimits,
    receivedImageLimits,
    imageFormat,
    decodeResizable,
    sandboxDecodable,
    openDisplayImage,
    openPickedImage,
    writeDisplayFrame,
    closeDisplayImage,
    resizePremultiplied,
    resizeImage,
    resizeImageDataUri,
    cropToSquare,
    maxDecodeMemoryMB,
    scaleRGB8,
    scaleRGBA8,
  )
where

import Codec.Picture (DynamicImage (..), Image (..), Pixel (..), PixelRGB8, PixelRGBA8 (..), convertRGB8, convertRGBA8, dynamicMap, dynamicPixelMap, generateImage, pixelMap)
import Codec.Picture.JPEGTurbo (encodeRGB)
import qualified Codec.Picture.STBIR as STBIR
import qualified Codec.Picture.Sandbox as Sandbox
import qualified Codec.Picture.Spng as Spng
import Control.Exception (evaluate, finally)
import Control.Monad (forM, forM_, guard, unless, when, (<=<))
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64.Lazy as LB64
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.FileEmbed (embedFile)
import Data.Int (Int32, Int64)
import Data.List (find, maximumBy, minimumBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import Data.Word (Word8)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, nullPtr, plusPtr)
import Foreign.Storable (Storable)
import GHC.Float (double2Float, float2Double, int2Double, int2Float)
import GHC.Float.RealFracMethods (floorDoubleInt)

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

imageFormat :: DynamicImage -> ImageFormat
imageFormat = \case
  ImageYA8 img -> alphaFormat 2 img
  ImageYA16 img -> alphaFormat 2 img
  ImageRGBA8 img -> alphaFormat 4 img
  ImageRGBA16 img -> alphaFormat 4 img
  _ -> IFJpeg
  where
    alphaFormat :: (Storable (PixelBaseComponent a), Eq (PixelBaseComponent a), Bounded (PixelBaseComponent a)) => Int -> Image a -> ImageFormat
    alphaFormat components Image {imageData}
      | opaqueFrom (components - 1) = IFJpeg
      | otherwise = IFPng
      where
        opaqueFrom !i
          | i >= VS.length imageData = True
          | VS.unsafeIndex imageData i /= maxBound = False
          | otherwise = opaqueFrom (i + components)

decodeResizable :: ImageLimits -> ByteString -> IO (Either String (DynamicImage, ColourProfile))
decodeResizable limits s = runExceptT $ do
  unless (sandboxDecodable s) $ throwError "unsupported image format"
  (header, img, Sandbox.Metadata {Sandbox.iccProfile, Sandbox.exif}) <- ExceptT $ Sandbox.decodeImage options s
  (_, size) <- liftEither $ decodeSizes header
  pure . (orientImage (exifOrientation exif) $ resizeToSize size img,) $! maybe CPNone colourProfile iccProfile
  where
    options = decodeOptions limits $ fmap fst . decodeSizes

decodeOptions :: ImageLimits -> (Sandbox.ImageHeader -> Either String (Int, Int)) -> Sandbox.DecodeOptions
decodeOptions limits outputSize =
  Sandbox.DecodeOptions
    { Sandbox.limits = Sandbox.defaultLimits {Sandbox.memoryLimitMB = memoryLimitMB limits},
      Sandbox.maxPixels = maxPixels limits,
      Sandbox.outputSize = outputSize
    }

decodeSizes :: Sandbox.ImageHeader -> Either String ((Int, Int), (Int, Int))
decodeSizes Sandbox.ImageHeader {Sandbox.format, Sandbox.width, Sandbox.height} =
  maybe imageDoesNotFit (\(halvings, size) -> Right (decoded halvings size, size)) $ displaySize width height
  where
    decoded halvings size = case format of
      Sandbox.JPEG -> let scale = 2 ^ min 3 halvings in (dctScaled scale width, dctScaled scale height)
      _ -> size

dctScaled :: Int -> Int -> Int
dctScaled scale side = (side + scale - 1) `div` scale

sandboxDecodable :: ByteString -> Bool
sandboxDecodable s
  | any (`B.isPrefixOf` s) ["II*\0", "MM\0*"] = not cameraRaw
  | otherwise =
      any (`B.isPrefixOf` s) ["\xFF\xD8", "\x89PNG\r\n\x1a\n", "GIF87a", "GIF89a", "BM"]
        || ("RIFF" `B.isPrefixOf` s && "WEBP" `B.isPrefixOf` B.drop 8 s)
  where
    cameraRaw = "CR\2" `B.isPrefixOf` B.drop 8 s || any rawEntry (tiffEntries s)
    rawEntry (tag, _, value) = tag == 330 || tag == 50706 || (tag == 254 && maybe False odd value) || (tag == 262 && value `elem` [Just 32803, Just 34892])

openDisplayImage :: ImageLimits -> (Int, Int) -> ByteString -> IO (Either String DisplayImage)
openDisplayImage limits box s = runExceptT $ do
  frames <- ExceptT $ Sandbox.openFrames (decodeOptions limits $ Right . snd . plan) (fst . plan) s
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

displaySize :: Int -> Int -> Maybe (Int, (Int, Int))
displaySize = go 0
  where
    go n w h
      | w <= maxDisplaySide && h <= maxDisplaySide = Just (n, (w, h))
      | w < 2 || h < 2 = Nothing
      | otherwise = go (n + 1) (scaledSide 2 w) (scaledSide 2 h)

resizeToSize :: (Int, Int) -> DynamicImage -> DynamicImage
resizeToSize size@(w, h) img
  | dynamicMap (hasSize size) img = img
  | otherwise = ImageRGB8 $ STBIR.resize STBIR.defaultOptions w h $ convertRGB8 img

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

orientImage :: Int -> DynamicImage -> DynamicImage
orientImage orientation = dynamicPixelMap (orientPixels orientation)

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

cropToSquare :: DynamicImage -> DynamicImage
cropToSquare = dynamicPixelMap crop
  where
    crop :: Pixel a => Image a -> Image a
    crop img@Image {imageWidth = w, imageHeight = h, imageData}
      | w == h = img
      | otherwise = Image side side $ VS.concat [VS.slice ((y * w + x0) * n) (side * n) imageData | y <- [y0 .. y0 + side - 1]]
      where
        side = min w h
        n = VS.length imageData `div` (w * h)
        x0 = (w - side) `div` 2
        y0 = (h - side) `div` 2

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

data ImageOutput = ImageBytes | ImageDataUri

resizeImage :: ImageFormat -> Int64 -> DynamicImage -> ColourProfile -> IO (Either String LB.ByteString)
resizeImage = fitImage ImageBytes

resizeImageDataUri :: Int64 -> DynamicImage -> ColourProfile -> IO (Either String LB.ByteString)
resizeImageDataUri maxSize img = fitImage ImageDataUri (imageFormat img) maxSize img

fitImage :: ImageOutput -> ImageFormat -> Int64 -> DynamicImage -> ColourProfile -> IO (Either String LB.ByteString)
fitImage output format maxSize img profile
  | dynamicMap (hasSideAbove maxImageSide) img = pure imageDoesNotFit
  | otherwise = maybe (pure imageDoesNotFit) (fitLargest . snd) $ dynamicMap (\i -> displaySize (imageWidth i) (imageHeight i)) img
  where
    (out, quality, jpegBitsPerPixel, pngBitsPerPixel, dataBytes, outputLength) = case output of
      ImageBytes -> (id, 65, 0.9, Nothing, id, id)
      ImageDataUri -> (toDataUri format, 20, 0.35, Just 8, \target -> 0.75 * max 0 (target - fromIntegral (LB.length $ toDataUri format "")), \n -> 4 * ((n + 2) `div` 3))
    pixelsFor bitsPerPixel target = 8 * dataBytes target / bitsPerPixel
    keptProfile = displayP3 <$ guard (profile == CPDisplayP3 && fromIntegral (outputLength $ B.length displayP3) <= maxSize `div` 10)
    fitLargest largest = case format of
      IFJpeg -> do
        let rgb = convertRGB8 img
            largestRGB = scaleRGB8 rgb largest
            scale size = if size == largest then largestRGB else scaleRGB8 rgb size
            jpeg q = fmap (out . LB.fromStrict) . encodeRGB q keptProfile
        fitSize maxSize (Just $ pixelsFor jpegBitsPerPixel) largest (jpeg quality . scale) >>= \case
          Right (size, r) | size == largest && fromIntegral (LB.length r) < minFill * fromIntegral maxSize -> Right <$> bisect maxSize (`jpeg` largestRGB) (quality, r) 96
          r -> pure $ snd <$> r
      IFPng -> do
        let png = fmap (out . LB.fromStrict) . encodeSmallerPng keptProfile
        fmap snd <$> fitSize maxSize (pixelsFor <$> pngBitsPerPixel) largest (png . scaleRGBA8 (convertRGBA8 img))

fitSize :: Int64 -> Maybe (Double -> Double) -> (Int, Int) -> ((Int, Int) -> IO LB.ByteString) -> IO (Either String ((Int, Int), LB.ByteString))
fitSize maxSize firstPixels (lw, lh) encode = search [] $ maybe lw (widthFor . ($ target)) firstPixels
  where
    search tried w = do
      r <- encode $ sizeOf w
      let tried' = (w, r) : tried
      if fits r && (size r >= minFill * limit || w == lw)
        then pure $ Right (sizeOf w, r)
        else maybe (largestFit tried') (search tried') $ nextWidth tried' w r
    nextWidth tried w r
      | length tried >= 8 = Nothing
      | predicted `notElem` map fst tried = Just predicted
      | hi - lo > 1 = Just $ (lo + hi) `div` 2
      | otherwise = Nothing
      where
        predicted = widthFor $ pixels w * (target / size r) ** (1 / slope tried)
        lo = maximum $ 0 : map fst (filter (fits . snd) tried)
        hi = minimum $ lw + 1 : [x | (x, r') <- tried, not (fits r'), x > lo]
    slope ((w2, r2) : (w1, r1) : _)
      | w1 /= w2 && size r1 /= size r2 && a >= 0.4 && a <= 1.3 = a
      where
        a = log (size r2 / size r1) / log (pixels w2 / pixels w1)
    slope _ = 0.85
    largestFit tried = case filter (fits . snd) tried of
      [] -> shrink $ minimum $ map fst tried
      fitting -> let (w, r) = maximumBy (comparing fst) fitting in pure $ Right (sizeOf w, r)
    shrink w
      | w < 2 = pure imageDoesNotFit
      | otherwise = do
          let w' = w `div` 2
          r <- encode $ sizeOf w'
          if fits r then pure $ Right (sizeOf w', r) else shrink w'
    widthFor p = max 1 $ min lw $ round $ sqrt (p * fromIntegral lw / fromIntegral lh)
    sizeOf w = (w, max 1 $ floor (fromIntegral (w * lh) / fromIntegral lw + 0.5 :: Double))
    pixels w = let (w', h') = sizeOf w in fromIntegral (w' * h')
    fits r = LB.length r <= maxSize
    size = fromIntegral . LB.length
    limit = fromIntegral maxSize
    target = sqrt minFill * limit

minFill :: Double
minFill = 0.97

imageDoesNotFit :: Either String a
imageDoesNotFit = Left "image does not fit"

bisect :: Int64 -> (Int -> IO LB.ByteString) -> (Int, LB.ByteString) -> Int -> IO LB.ByteString
bisect maxSize encode = go
  where
    go (good, r) bad
      | bad - good <= 1 = pure r
      | otherwise = do
          let m = (good + bad) `div` 2
          r' <- encode m
          case compare (LB.length r') maxSize of
            LT -> go (m, r') bad
            EQ -> pure r'
            GT -> go (good, r) m

encodeSmallerPng :: Maybe ByteString -> Image PixelRGBA8 -> IO ByteString
encodeSmallerPng profile img = minimumBy (comparing B.length) <$> mapM encode [False, True]
  where
    encode filtering = either fail pure =<< Spng.encodePng (Spng.EncodeOptions 9 filtering profile) img

maxImageSide :: Int
maxImageSide = 16384

maxDisplaySide :: Int
maxDisplaySide = 4320

maxImagePixels :: Int
maxImagePixels = 2 ^ (28 :: Int)

maxDecodeMemoryMB :: Int
#if defined(mobileBuild)
maxDecodeMemoryMB = 512
#else
maxDecodeMemoryMB = 1024
#endif

hasSideAbove :: Int -> Image a -> Bool
hasSideAbove side img = imageWidth img > side || imageHeight img > side

hasSize :: (Int, Int) -> Image a -> Bool
hasSize (w, h) img = imageWidth img == w && imageHeight img == h

scaleRGB8 :: Image PixelRGB8 -> (Int, Int) -> Image PixelRGB8
scaleRGB8 img size
  | hasSize size img = img
  | otherwise = scaled {imageData = sharpen 3 size $ imageData scaled}
  where
    scaled = catmullRom [] size img

scaleRGBA8 :: Image PixelRGBA8 -> (Int, Int) -> Image PixelRGBA8
scaleRGBA8 img = scale
  where
    premultiplied = pixelMap premultiply img
    scale size
      | hasSize size img = img
      | otherwise = pixelMap unpremultiply $ scaled {imageData = sharpen 4 size $ imageData scaled}
      where
        scaled = catmullRom [STBIR.flag_ALPHA_PREMULTIPLIED] size premultiplied

catmullRom :: STBIR.STBIRPixel a => [STBIR.Flag] -> (Int, Int) -> Image a -> Image a
catmullRom flags (w, h) = STBIR.resize options w h
  where
    options = STBIR.defaultOptions {STBIR.flags = flags, STBIR.filterHorizontal = STBIR.FILTER_CATMULLROM, STBIR.filterVertical = STBIR.FILTER_CATMULLROM}

premultiply :: PixelRGBA8 -> PixelRGBA8
premultiply (PixelRGBA8 r g b a) = PixelRGBA8 (multiply r) (multiply g) (multiply b) a
  where
    multiply c = fromIntegral ((fromIntegral c * fromIntegral a + 127) `div` 255 :: Int)

unpremultiply :: PixelRGBA8 -> PixelRGBA8
unpremultiply (PixelRGBA8 r g b a) = PixelRGBA8 (divide r) (divide g) (divide b) a
  where
    divide c
      | a == 0 = 0
      | otherwise = fromIntegral (min 255 $ (fromIntegral c * 255 + fromIntegral a `div` 2) `div` fromIntegral a :: Int)

sharpen :: Int -> (Int, Int) -> VS.Vector Word8 -> VS.Vector Word8
sharpen channels (w, h) samples = VS.create $ do
  rows <- VSM.unsafeNew $ sharpenTaps * stride
  out <- VSM.unsafeNew $ VS.length samples
  let blurRows !r
        | r == min h sharpenRadius = pure ()
        | otherwise = blurRow r >> blurRows (r + 1)
      blurRow !r = blurPixels 0
        where
          blurPixels !p
            | p == w = pure ()
            | otherwise = blurSamples 0
            where
              tap t = (r * w + clampIndex w (p + t)) * channels
              !i0 = tap (-2)
              !i1 = tap (-1)
              !i2 = tap 0
              !i3 = tap 1
              !i4 = tap 2
              blurSamples !c
                | c == channels = blurPixels (p + 1)
                | otherwise = do
                    let sample i = int2Double $ fromEnum $ VS.unsafeIndex samples $ i + c
                    VSM.unsafeWrite rows (rowStart r + p * channels + c) $ double2Float $ convolve (sample i0) (sample i1) (sample i2) (sample i3) (sample i4)
                    blurSamples (c + 1)
      sharpenRows !y
        | y == h = pure ()
        | otherwise = do
            when (y + sharpenRadius < h) $ blurRow $ y + sharpenRadius
            sharpenSamples 0
        where
          row t = rowStart $ clampIndex h $ y + t
          !r0 = row (-2)
          !r1 = row (-1)
          !r2 = row 0
          !r3 = row 1
          !r4 = row 2
          sharpenSamples !x
            | x == stride = sharpenRows (y + 1)
            | otherwise = do
                let blurred r = float2Double <$> VSM.unsafeRead rows (r + x)
                b <- convolve <$> blurred r0 <*> blurred r1 <*> blurred r2 <*> blurred r3 <*> blurred r4
                let i = y * stride + x
                VSM.unsafeWrite out i $ unsharp (VS.unsafeIndex samples i) $ double2Float b
                sharpenSamples (x + 1)
  blurRows 0
  sharpenRows 0
  pure out
  where
    stride = channels * w
    rowStart r = (r `mod` sharpenTaps) * stride
    convolve a b c d e = k0 * a + k1 * b + k2 * c + k3 * d + k4 * e
    (k0, k1, k2, k3, k4) = sharpenKernel
    unsharp v b = toEnum $ max 0 $ min 255 $ floorDoubleInt (int2Double n + sharpenAmount * float2Double (int2Float n - b) + 0.5)
      where
        n = fromEnum v

clampIndex :: Int -> Int -> Int
clampIndex n i = max 0 $ min (n - 1) i

sharpenKernel :: (Double, Double, Double, Double, Double)
sharpenKernel = case VS.toList sharpenWeights of
  [k0, k1, k2, k3, k4] -> (k0, k1, k2, k3, k4)
  weights -> error $ "sharpenKernel: 5 taps expected, " <> show (length weights) <> " computed"

sharpenTaps :: Int
sharpenTaps = VS.length sharpenOffsets

sharpenOffsets :: VS.Vector Int
sharpenOffsets = VS.enumFromTo (-radius) radius
  where
    radius = ceiling (3 * sharpenSigma)

sharpenWeights :: VS.Vector Double
sharpenWeights = VS.map (/ VS.sum weights) weights
  where
    weights = VS.map (\t -> let d = fromIntegral t in exp (negate d * d / (2 * sharpenSigma * sharpenSigma))) sharpenOffsets

sharpenRadius :: Int
sharpenRadius = VS.last sharpenOffsets

sharpenAmount :: Double
sharpenAmount = 0.5

sharpenSigma :: Double
sharpenSigma = 0.6

scaledSide :: Float -> Int -> Int
scaledSide scale side = round $ fromIntegral side / scale

toDataUri :: ImageFormat -> LB.ByteString -> LB.ByteString
toDataUri format body = "data:image/" <> mime <> ";base64," <> LB64.encode body
  where
    mime = case format of
      -- iOS and Android apps decode only the "jpg" mime type
      IFJpeg -> "jpg"
      IFPng -> "png"
