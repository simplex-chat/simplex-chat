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
    imageFormat,
    decodeResizable,
    resizeImage,
    resizeImageDataUri,
    cropToSquare,
    maxDecodeMemoryMB,
    scaleRGB8,
    scaleRGBA8,
  )
where

import Codec.Picture (DynamicImage (..), Image (..), Pixel (..), PixelRGB8, PixelRGBA8, convertRGB8, convertRGBA8, dynamicMap, dynamicPixelMap, generateImage)
import Codec.Picture.JPEGTurbo (DecodeOptions (DecodeOptions), JpegHeader (..), Scale (..), decodeJpeg, readJpegHeader)
import qualified Codec.Picture.STBIR as STBIR
import qualified Codec.Picture.Spng as Spng
import Control.Exception (mask_)
import Control.Monad (guard, (<=<))
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64.Lazy as LB64
import qualified Data.ByteString.Lazy.Char8 as LB
import qualified Data.ByteString.Unsafe as BU
import Data.FileEmbed (embedFile)
import Data.Int (Int32, Int64)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import Data.Word (Word8)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Utils (fromBool)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (Storable, peek)
import System.IO.Unsafe (unsafePerformIO)

data ImageFormat = IFJpeg | IFPng

data ColourProfile = CPNone | CPDisplayP3
  deriving (Eq, Show)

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

decodeResizable :: ByteString -> IO (Either String (DynamicImage, ColourProfile))
decodeResizable s = runExceptT $ do
  (img, profile) <- decode
  pure . (img,) $! maybe CPNone colourProfile profile
  where
    decode
      | "\xFF\xD8" `B.isPrefixOf` s = decodeDisplayJpeg s
      | "\x89PNG\r\n\x1a\n" `B.isPrefixOf` s = ExceptT $ Spng.decodePng (Spng.DecodeOptions $ maxDecodeMemoryMB `div` 2) s
      | otherwise = throwError "unsupported image format"

decodeDisplayJpeg :: ByteString -> ExceptT String IO (DynamicImage, Maybe ByteString)
decodeDisplayJpeg s = do
  JpegHeader {jpegWidth, jpegHeight} <- ExceptT $ readJpegHeader s
  (halvings, size) <- maybe (throwError "image does not fit") pure $ displaySize jpegWidth jpegHeight
  (,jpegIccProfile segments) . orientImage (exifOrientation segments) . resizeToSize size <$> ExceptT (decodeJpeg (DecodeOptions (jpegScale halvings) maxJpegPixels maxDecodeMemoryMB) s)
  where
    segments = jpegSegments $ B.drop 2 s

displaySize :: Int -> Int -> Maybe (Int, (Int, Int))
displaySize = go 0
  where
    go n w h
      | w <= maxDisplaySide && h <= maxDisplaySide = Just (n, (w, h))
      | w < 2 || h < 2 = Nothing
      | otherwise = go (n + 1) (scaledSide 2 w) (scaledSide 2 h)

jpegScale :: Int -> Scale
jpegScale = \case
  0 -> Full
  1 -> Half
  2 -> Quarter
  _ -> Eighth

resizeToSize :: (Int, Int) -> DynamicImage -> DynamicImage
resizeToSize size@(w, h) img
  | dynamicMap (hasSize size) img = img
  | otherwise = ImageRGB8 $ STBIR.resize STBIR.defaultOptions w h $ convertRGB8 img

exifOrientation :: [(Word8, ByteString)] -> Int
exifOrientation segments = fromMaybe 1 $ do
  tiff <- exifTiff segments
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
  listToMaybe
    [ v
      | e <- [ifd + 2 + 12 * k | k <- [0 .. entries - 1]],
        u16 e == Just 0x0112,
        u16 (e + 2) == Just 3,
        Just v <- [u16 (e + 8)],
        v >= 1 && v <= 8
    ]

exifTiff :: [(Word8, ByteString)] -> Maybe ByteString
exifTiff segments = listToMaybe [B.drop 6 segment | (0xE1, segment) <- segments, "Exif\0\0" `B.isPrefixOf` segment]

jpegIccProfile :: [(Word8, ByteString)] -> Maybe ByteString
jpegIccProfile segments = do
  chunks <- sortOn (\(n, _, _) -> n) <$> mapM iccChunk iccSegments
  let profile = B.concat [chunk | (_, _, chunk) <- chunks]
  guard $ [n | (n, _, _) <- chunks] == [1 .. length chunks] && all (\(_, count, _) -> count == length chunks) chunks && not (B.null profile)
  pure profile
  where
    iccSegments = [segment | (0xE2, segment) <- segments, "ICC_PROFILE\0" `B.isPrefixOf` segment]
    iccChunk segment
      | B.length segment < 14 = Nothing
      | otherwise = Just (fromIntegral $ B.index segment 12, fromIntegral $ B.index segment 13, B.drop 14 segment)

jpegSegments :: ByteString -> [(Word8, ByteString)]
jpegSegments s
  | B.length s < 4 || B.index s 0 /= 0xFF || marker == 0xDA = []
  | otherwise = (marker, B.take (len - 2) $ B.drop 4 s) : jpegSegments (B.drop (2 + len) s)
  where
    marker = B.index s 1
    len = fromIntegral (B.index s 2) * 256 + fromIntegral (B.index s 3)

orientImage :: Int -> DynamicImage -> DynamicImage
orientImage orientation = dynamicPixelMap orient
  where
    orient :: Pixel a => Image a -> Image a
    orient img@Image {imageWidth = w, imageHeight = h} = case orientation of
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
    (out, uriPrefix, outputLength) = case output of
      ImageBytes -> (id, Nothing, id)
      ImageDataUri -> (toDataUri format, Just $ LB.length $ toDataUri format "", \n -> 4 * ((n + 2) `div` 3))
    keptProfile = displayP3 <$ guard (profile == CPDisplayP3 && fromIntegral (outputLength $ B.length displayP3) <= maxSize `div` 10)
    fitLargest largest = fmap (out . LB.fromStrict) <$> case format of
      IFJpeg -> let Image w h samples = convertRGB8 img in fitSamples False (w, h) samples largest
      IFPng -> let Image w h samples = convertRGBA8 img in fitSamples True (w, h) samples largest
    fitSamples png (w, h) samples (lw, lh) =
      VS.unsafeWith samples $ \pixels -> VS.unsafeWith sharpenWeights $ \kernel ->
        maybe ($ (nullPtr, 0)) BU.unsafeUseAsCStringLen keptProfile $ \(icc, iccSize) ->
          alloca $ \bytesPtr -> alloca $ \sizePtr -> allocaBytes fitErrorLength $ \errorBuf -> mask_ $ do
            err <- cImageFit pixels (fromIntegral w) (fromIntegral h) (fromBool png) (fromBool $ isJust uriPrefix) (fromMaybe 0 uriPrefix) (fromIntegral lw) (fromIntegral lh) (castPtr icc) (fromIntegral iccSize) maxSize kernel bytesPtr sizePtr errorBuf (fromIntegral fitErrorLength)
            if err == nullPtr
              then do
                bytes <- peek bytesPtr
                size <- peek sizePtr
                Right <$> BU.unsafePackMallocCStringLen (castPtr bytes, fromIntegral size)
              else Left <$> peekCString err

foreign import ccall "image_fit" cImageFit :: Ptr Word8 -> Int64 -> Int64 -> CInt -> CInt -> Int64 -> Int64 -> Int64 -> Ptr Word8 -> CSize -> Int64 -> Ptr Double -> Ptr (Ptr Word8) -> Ptr CSize -> CString -> CSize -> IO CString

fitErrorLength :: Int
fitErrorLength = 256

imageDoesNotFit :: Either String a
imageDoesNotFit = Left "image does not fit"

maxImageSide :: Int
maxImageSide = 16384

maxDisplaySide :: Int
maxDisplaySide = 4320

maxJpegPixels :: Int
maxJpegPixels = 2 ^ (28 :: Int)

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
scaleRGB8 img@Image {imageWidth, imageHeight, imageData} size@(w, h)
  | hasSize size img = img
  | otherwise = Image w h $ scaledSamples 3 (imageWidth, imageHeight) imageData size

scaleRGBA8 :: Image PixelRGBA8 -> (Int, Int) -> Image PixelRGBA8
scaleRGBA8 img@Image {imageWidth, imageHeight, imageData} size@(w, h)
  | hasSize size img = img
  | otherwise = Image w h $ scaledSamples 4 (imageWidth, imageHeight) imageData size

scaledSamples :: Int -> (Int, Int) -> VS.Vector Word8 -> (Int, Int) -> VS.Vector Word8
scaledSamples channels (w, h) samples (w', h') = unsafePerformIO $ do
  scaled <- VSM.unsafeNew $ w' * h' * channels
  err <- VS.unsafeWith samples $ \pixels -> VSM.unsafeWith scaled $ \output -> VS.unsafeWith sharpenWeights $ \kernel ->
    cImageScale pixels (fromIntegral w) (fromIntegral h) (fromIntegral channels) output (fromIntegral w') (fromIntegral h') kernel
  if err == nullPtr then VS.unsafeFreeze scaled else fail =<< peekCString err

foreign import ccall "image_scale" cImageScale :: Ptr Word8 -> Int64 -> Int64 -> Int64 -> Ptr Word8 -> Int64 -> Int64 -> Ptr Double -> IO CString

sharpenOffsets :: VS.Vector Int
sharpenOffsets = VS.enumFromTo (-radius) radius
  where
    radius = ceiling (3 * sharpenSigma)

sharpenWeights :: VS.Vector Double
sharpenWeights = VS.map (/ VS.sum weights) weights
  where
    weights = VS.map (\t -> let d = fromIntegral t in exp (negate d * d / (2 * sharpenSigma * sharpenSigma))) sharpenOffsets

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
