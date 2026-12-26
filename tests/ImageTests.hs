{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

module ImageTests where

import Codec.Picture (DynamicImage (..), Image (..), Pixel8, PixelCMYK8, PixelRGB16 (..), PixelRGB8 (..), PixelRGBA16 (..), PixelRGBA8 (..), convertRGB8, convertRGBA8, decodeImage, dynamicMap, encodeBitmap, encodeGifImage, generateImage, pixelAt, pixelMap)
import Codec.Picture.Gif (GifLooping (..), encodeGifImages)
import Codec.Picture.JPEGTurbo (encodeRGB)
import Codec.Picture.Jpg (encodeDirectJpegAtQualityWithMetadata, encodeJpegAtQuality)
import Codec.Picture.Png (decodePng, encodePng)
import qualified Codec.Picture.STBIR as STBIR
import Codec.Picture.Types (convertImage, extractLumaPlane, pixelFold)
import qualified Codec.Compression.Zlib as Z
import Control.Exception (bracket)
import Control.Monad (forM, forM_, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Data.Bits (complement, setBit, shiftR, testBit, xor, (.&.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Base64.Lazy as LB64
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.Either (isLeft, isRight)
import Data.Foldable (toList)
import Data.List (isSuffixOf, nub, sort)
import qualified Data.Sequence as Seq
import qualified Data.Text as T
import qualified Data.Vector.Storable as V
import Data.Word (Word32, Word8)
import MediaSandboxTests (cmykProfile, defaultLimits, framesOf, headerOf, headerPeak, jpegOfSize, jpegWithExif, jpegWithIcc, le, losslessWebpOfSize, photo, pixelsOf, pngDir, premultipliedImage, premultipliedSamples, rgbTiff, sandboxInitialMemory, stillPeak, wholeBox)
import qualified MediaSandboxTests as MS
import Simplex.Chat.Image
import Simplex.Chat.Library.Commands (fixedImagePreview, imagePreview)
import Simplex.Chat.Picture (Failure (..), ImageHeader (ImageHeader), Input (..), PrepareBox (..), PrepareFormat (..), PrepareOutput (..), displayBox, maxDisplaySide, othersLimits, pickedLimits, prepare, prepareOne)
import Simplex.Chat.Types (ImageData (..))
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.File (CryptoFile (..))
import qualified Simplex.Messaging.Crypto.File as CF
import System.Directory (listDirectory)
import System.FilePath ((</>))
import System.IO (IOMode (..), hClose, openFile)
import System.Info (os)
import System.Process (callProcess)
import System.Timeout (timeout)
import Test.Hspec
import UnliftIO.STM (atomically)
import UnliftIO.Temporary (withTempDirectory)

imageTests :: Spec
imageTests = do
  describe "prepared by master's pipeline with stb_image_resize2" $ do
    it "should prepare test pictures with their digests" testFixturesDigests
    it "should prepare a picture's file and preview in one call as in separate calls" testFileAndPreviewInOneCall
    it "should prepare generated pictures with their digests" testGeneratedDigests
    it "should halve pictures to at most 4320 pixels per side, with their digests" testDisplaySideDigests
    it "should apply EXIF orientation, with their digests" testOrientationDigests
    it "should keep the Display P3 profile, with their digests" testDisplayP3Digests
    it "should refuse pictures that master refuses" testRefusedAsMaster
    it "should keep the fixed preview beyond the limits of pictures from others" testPreviewBeyondOthers
    it "should keep master's display side and decode memory" testMasterLimits
  describe "data URI" $ do
    it "should resize JPEG to JPEG" $ testDataUri "tests/fixtures/test.jpg" "data:image/jpg;base64,"
    it "should resize PNG with transparency to PNG" $ testDataUri "tests/fixtures/logo-large-rgba.png" "data:image/png;base64,"
    it "should resize opaque PNG to JPEG" $ testDataUri "tests/fixtures/preview-issue1.png" "data:image/jpg;base64,"
    it "should convert 16-bit images to 8 bits" testDataUri16Bit
  describe "image data" $ do
    it "should reduce JPEG size" testResizeJpeg
    it "should reduce PNG size" testResizePng
    it "should fail when image does not fit" testImageTooLarge
    it "should refuse image with a side above 16384 pixels" testImageSideLimit
    it "should halve image to at most 4320 pixels per side" testDisplaySide
    it "should fill 97-100% of the limit" testFill
    it "should raise JPEG quality when the image fits at its size" testFullSizeQuality
  describe "image preview" $ do
    it "should generate preview of an image file" $ testFilePreview $ CryptoFile "tests/fixtures/test.jpg" Nothing
    it "should generate preview of an encrypted image file" testEncryptedFilePreview
    it "should keep the fixed preview when the file is not an image" $
      imagePreview pickedLimits (CryptoFile "tests/fixtures/test.pdf" Nothing) `shouldReturn` fixedImagePreview
    it "should stop an image preview at its time limit" $
      if os == "mingw32" then pendingWith "the FIFO of MSYS2's mkfifo is an ordinary file to Windows programs" else testImagePreviewTimeLimit
    it "should read the header of each input up to 64 KiB, as of a preview from others, or refuse it as too large, printing the module memory its probe needs" testHeaderReadMemory
  describe "JPEG decoding" $ do
    it "should decode JPEG at the display size" testJpegDisplaySize
    it "should decode JPEG colour spaces" testJpegColourSpaces
    it "should refuse unsupported and malformed JPEG" testJpegRefused
    it "should apply EXIF orientation of JPEG" testJpegOrientation
    it "should show a CMYK JPEG still, reduced and at its decode size, with a converted 768 KiB colour profile in APP2 chunks in less than 2688 KiB of module memory above the same JPEG without it" testLargeCmykJpegProfile
  describe "PNG decoding" $ do
    it "should decode PNG as JuicyPixels does" testPngDecoding
    it "should refuse malformed PNG and other formats" testPngRefused
    it "should skip an ancillary chunk of 32 MiB without holding it, and refuse a critical chunk over 8 MB" testLargePngChunks
    it "should show a PNG still with a converted 4 MiB colour profile in less than 16 MiB of module memory above the same PNG without it" testLargePngProfile
    it "should prepare a PNG fitted within a box from its rows by Catmull-Rom, also interlaced and with alpha" testPngFittedFromRows
    it "should prepare a 9000 x 1000 PNG at 128 MiB from its rows at its display size, as master's resize" testPngDisplaySizeFromRows
    it "should convert a grey PNG's gamma-1.8 profile before its rows are reduced" testPngRowsConvertedFirst
    it "should refuse a PNG truncated in its image data while its rows are reduced" testPngRowsTruncated
    it "should inflate PNG pixels in the sandbox as zlib does: literals, runs, and matches at distances 1 to 40 of lengths 3 to 258" testSandboxInflate
    it "should defilter PNG rows of each filter type in the sandbox, at bit depths 8 and 16 with 1 to 4 channels" testSandboxDefilter
    it "should decode libspng's filter and 8-bit test images in the sandbox as JuicyPixels does" testLibraryFilterImages
    it "should show and prepare libspng's test images and PNGs with ICC profiles, with their digests" testPngDigests
  describe "scaling" $ do
    it "should scale and sharpen as the research code" testScaleResearch
    it "should keep an image of the same size" testScaleSameSize
    it "should scale transparency in premultiplied alpha" testScaleTransparency
    it "should crop to the centre square" testCropToSquare
  describe "colour profiles" $ do
    it "should write the Display P3 profile for Display P3 JPEG" testJpegProfile
    it "should write the Display P3 profile for Display P3 PNG" testPngProfile
    it "should drop colour profiles other than Display P3" testProfileDropped
    it "should drop the Display P3 profile above a tenth of the limit" testProfileAboveLimit
    it "should ignore inconsistent JPEG colour profiles" testJpegProfileInconsistent
    it "should convert saturated ProPhoto colours to Display P3, clamped where the gamut ends" testWideGamutClamped

testDataUri :: FilePath -> LB.ByteString -> IO ()
testDataUri path prefix = do
  Right img <- decodeImage <$> B.readFile path
  Right uri <- resizeImageDataUri 14000 img CPNone
  LB.length uri `shouldSatisfy` (<= 14000)
  let (uriPrefix, body) = LB.splitAt (LB.length prefix) uri
  uriPrefix `shouldBe` prefix
  Right resized <- pure $ decodeImage . LB.toStrict =<< LB64.decode body
  imageSize resized `shouldKeepAspect` imageSize img

testDataUri16Bit :: IO ()
testDataUri16Bit = do
  let rgb = ImageRGB16 $ generateImage (\x y -> PixelRGB16 (fromIntegral x * 512) (fromIntegral y * 512) 0) 128 128
      rgba = ImageRGBA16 $ generateImage (\x y -> PixelRGBA16 (fromIntegral x * 512) (fromIntegral y * 512) 0 32768) 128 128
  Right jpegUri <- resizeImageDataUri 14000 rgb CPNone
  jpegUri `shouldSatisfy` ("data:image/jpg;base64," `LB.isPrefixOf`)
  Right pngUri <- resizeImageDataUri 14000 rgba CPNone
  Just body <- pure $ LB.stripPrefix "data:image/png;base64," pngUri
  Right (ImageRGBA8 _) <- pure $ decodeImage . LB.toStrict =<< LB64.decode body
  pure ()

testResizeJpeg :: IO ()
testResizeJpeg = do
  Right img <- decodeImage <$> B.readFile "tests/fixtures/test.jpg"
  Right jpeg <- resizeImage IFJpeg 10000 img CPNone
  LB.length jpeg `shouldSatisfy` (<= 10000)
  LB.take 2 jpeg `shouldBe` "\xFF\xD8"
  Right resized <- pure $ decodeImage $ LB.toStrict jpeg
  fst (imageSize resized) `shouldSatisfy` (< 1280)
  imageSize resized `shouldKeepAspect` imageSize img

testResizePng :: IO ()
testResizePng = do
  Right img <- decodeImage <$> B.readFile "tests/fixtures/logo-large-rgba.png"
  Right png <- resizeImage IFPng 10000 img CPNone
  LB.length png `shouldSatisfy` (<= 10000)
  Right resized@(ImageRGBA8 _) <- pure $ decodeImage $ LB.toStrict png
  fst (imageSize resized) `shouldSatisfy` (< 1630)
  imageSize resized `shouldKeepAspect` imageSize img

testImageTooLarge :: IO ()
testImageTooLarge = do
  let img = ImageRGBA8 $ generateImage (\_ _ -> PixelRGBA8 0 0 0 0) 1 1
  resizeImage IFPng 10 img CPNone >>= (`shouldSatisfy` isLeft)
  resizeImage IFJpeg 10 img CPNone >>= (`shouldSatisfy` isLeft)

testImageSideLimit :: IO ()
testImageSideLimit = do
  let blank w h = ImageRGBA8 $ generateImage (\_ _ -> PixelRGBA8 0 0 0 0) w h
      resizeAll img = sequence [resizeImage IFPng 100000 img CPNone, resizeImage IFJpeg 100000 img CPNone, resizeImageDataUri 100000 img CPNone]
  forM_ [blank 16384 4, blank 4 16384] $ \img ->
    resizeAll img >>= (`shouldSatisfy` all isRight)
  forM_ [blank 16385 4, blank 4 16385] $ \img ->
    resizeAll img >>= (`shouldSatisfy` all isLeft)

testDisplaySide :: IO ()
testDisplaySide =
  forM_ [((8640, 8), (4320, 4)), ((8, 8640), (4, 4320)), ((4320, 4), (4320, 4))] $ \((w, h), size) -> do
    let opaque = ImageRGB8 $ generateImage (\_ _ -> PixelRGB8 0 0 0) w h
        transparent = ImageRGBA8 $ generateImage (\_ _ -> PixelRGBA8 0 0 0 0) w h
    forM_ [opaque, transparent] $ \img -> do
      Right image <- resizeImage (imageFormat img) 261120 img CPNone
      decodedSize image `shouldBe` Right size
      forM_ [12500, 14000] $ \limit -> do
        Right uri <- resizeImageDataUri limit img CPNone
        (decodedSize =<< LB64.decode (LB.drop 1 $ LB.dropWhile (/= ',') uri)) `shouldBe` Right size
  where
    decodedSize = fmap imageSize . decodeImage . LB.toStrict

testFill :: IO ()
testFill = do
  forM_ ["tests/fixtures/test.jpg", "tests/fixtures/preview-issue1.png"] $ \path -> do
    Right img <- decodeImage <$> B.readFile path
    Right uri <- resizeImageDataUri 14000 img CPNone
    LB.length uri `shouldSatisfy` filled 14000
    Right image <- resizeImage IFJpeg 20000 img CPNone
    LB.length image `shouldSatisfy` filled 20000
  where
    filled limit n = n <= limit && fromIntegral n >= 0.97 * (fromIntegral limit :: Double)

testFullSizeQuality :: IO ()
testFullSizeQuality = do
  let rgb = generateImage (\x y -> PixelRGB8 (fromIntegral $ x * 4) (fromIntegral $ y * 5) (fromIntegral $ x * y)) 64 48
  q65 <- encodeRGB 65 Nothing rgb
  q95 <- encodeRGB 95 Nothing rgb
  let limit = fromIntegral $ (B.length q65 + B.length q95) `div` 2
  Right jpeg <- resizeImage IFJpeg limit (ImageRGB8 rgb) CPNone
  LB.length jpeg `shouldSatisfy` (\n -> n > fromIntegral (B.length q65) && n <= limit)
  imageSize <$> decodeImage (LB.toStrict jpeg) `shouldBe` Right (64, 48)

testFilePreview :: CryptoFile -> IO ()
testFilePreview f = do
  ImageData preview <- imagePreview pickedLimits f
  T.length preview `shouldSatisfy` (<= 14000)
  preview `shouldSatisfy` ("data:image/jpg;base64," `T.isPrefixOf`)

testEncryptedFilePreview :: IO ()
testEncryptedFilePreview = withTempDirectory "tests/tmp" "image-preview" $ \dir -> do
  args <- atomically . CF.randomArgs =<< C.newRandom
  let f = CryptoFile (dir </> "test.jpg") (Just args)
  Right () <- runExceptT . CF.writeFile f . LB.fromStrict =<< B.readFile "tests/fixtures/test.jpg"
  testFilePreview f

testImagePreviewTimeLimit :: IO ()
testImagePreviewTimeLimit = withTempDirectory "tests/tmp" "image-preview" $ \dir -> do
  let path = dir </> "test.jpg"
  callProcess "mkfifo" [path]
  bracket (openFile path ReadWriteMode) hClose $ \_ ->
    timeout 100000 (imagePreview pickedLimits $ CryptoFile path Nothing) `shouldReturn` Nothing

testJpegDisplaySize :: IO ()
testJpegDisplaySize =
  forM_ sizes $ \(w, (w', h')) ->
    forM_ [((w, 16), (w', h')), ((16, w), (h', w'))] $ \((iw, ih), size) -> do
      jpeg <- encodeRGB 90 Nothing $ generateImage (\_ _ -> PixelRGB8 128 128 128) iw ih
      Right (img, _) <- decodeResizable jpeg
      resizedSize img `shouldReturn` size
      when (w <= 8641) $ do
        Right full <- pure $ decodeImage jpeg
        resizedSize full `shouldReturn` size
  where
    sizes = [(4320, (4320, 16)), (4321, (2160, 8)), (8640, (4320, 8)), (8641, (4320, 8)), (17280, (4320, 4)), (17281, (4320, 4)), (17282, (4320, 4)), (34561, (4320, 2)), (65500, (4094, 1))]
    resizedSize img = do
      Right image <- resizeImage IFJpeg 261120 img CPNone
      either fail (pure . imageSize) $ decodeImage $ LB.toStrict image

testJpegColourSpaces :: IO ()
testJpegColourSpaces = do
  let rgb = generateImage (\x y -> PixelRGB8 (fromIntegral $ x * 4) (fromIntegral $ y * 5) 128) 64 48
  progressive <- encodeRGB 90 Nothing rgb
  Right (ImageRGB8 _, _) <- decodeResizable progressive
  Right (ImageRGB8 _, _) <- decodeResizable $ baselineJpeg rgb
  Right (ImageY8 _, _) <- decodeResizable $ LB.toStrict $ encodeDirectJpegAtQualityWithMetadata 90 mempty $ extractLumaPlane rgb
  Right (ImageCMYK8 _, _) <- decodeResizable $ LB.toStrict $ encodeDirectJpegAtQualityWithMetadata 90 mempty (convertImage rgb :: Image PixelCMYK8)
  pure ()

testJpegRefused :: IO ()
testJpegRefused =
  forM_ inputs $ \input -> isLeft <$> decodeResizable input `shouldReturn` True
  where
    jpeg = baselineJpeg $ generateImage (\_ _ -> PixelRGB8 128 128 128) 64 48
    sof = B.length $ fst $ B.breakSubstring "\xFF\xC0" jpeg
    patchAt i bytes = B.take i jpeg <> B.pack bytes <> B.drop (i + length bytes) jpeg
    sides w h = patchAt (sof + 5) $ concatMap (\v -> [fromIntegral (v `shiftR` 8), fromIntegral v]) [h, w :: Int]
    inputs =
      [ patchAt (sof + 4) [12],
        patchAt (sof + 1) [0xC3],
        sides 65501 16,
        sides 16385 16384,
        B.init jpeg,
        B.take sof jpeg <> "\0" <> B.drop sof jpeg
      ]

testJpegOrientation :: IO ()
testJpegOrientation = do
  jpeg <- encodeRGB 100 Nothing $ generateImage quadrant 64 32
  forM_ orientations $ \(orientation, size, colours) -> do
    Right (img, _) <- decodeResizable $ withExif (odd orientation) 8 orientation jpeg
    imageSize img `shouldBe` size
    quadrants img `shouldBe` colours
    Right resized <- resizeImage IFJpeg 261120 img CPNone
    "Exif" `B.isInfixOf` LB.toStrict resized `shouldBe` False
  Right (img, _) <- decodeResizable $ withExif True 1000 6 jpeg
  quadrants img `shouldBe` [red, green, blue, white]
  where
    quadrant x y = case (x < 32, y < 16) of
      (True, True) -> red
      (False, True) -> green
      (True, False) -> blue
      (False, False) -> white
    orientations :: [(Int, (Int, Int), [PixelRGB8])]
    orientations =
      [ (1, (64, 32), [red, green, blue, white]),
        (2, (64, 32), [green, red, white, blue]),
        (3, (64, 32), [white, blue, green, red]),
        (4, (64, 32), [blue, white, red, green]),
        (5, (32, 64), [red, blue, green, white]),
        (6, (32, 64), [blue, red, white, green]),
        (7, (32, 64), [white, green, blue, red]),
        (8, (32, 64), [green, white, red, blue])
      ]
    red = PixelRGB8 255 0 0
    green = PixelRGB8 0 255 0
    blue = PixelRGB8 0 0 255
    white = PixelRGB8 255 255 255
    quadrants img =
      let rgb = convertRGB8 img
          (w, h) = (imageWidth rgb, imageHeight rgb)
          snap (PixelRGB8 r g b) = PixelRGB8 (level r) (level g) (level b)
          level c = if c > 127 then 255 else 0
       in [snap $ pixelAt rgb x y | y <- [h `div` 4, 3 * h `div` 4], x <- [w `div` 4, 3 * w `div` 4]]
    withExif :: Bool -> Int -> Int -> B.ByteString -> B.ByteString
    withExif littleEndian ifdOffset orientation jpeg = B.take 2 jpeg <> "\xFF\xE1" <> bigEndian 2 (8 + B.length tiff) <> "Exif\0\0" <> tiff <> B.drop 2 jpeg
      where
        tiff = B.concat [if littleEndian then "II" else "MM", word 2 42, word 4 ifdOffset, word 2 1, word 2 0x0112, word 2 3, word 4 1, word 2 orientation, word 2 0, word 4 0]
        word n = (if littleEndian then B.reverse else id) . bigEndian n

testPngDecoding :: IO ()
testPngDecoding = do
  transparent <- B.readFile "tests/fixtures/logo-large-rgba.png"
  Right (img@(ImageRGBA8 rgba), CPNone) <- decodeResizable transparent
  Right reference <- pure $ decodeImage transparent
  imageData rgba `shouldBe` imageData (convertRGBA8 reference)
  IFPng <- pure $ imageFormat img
  opaque <- B.readFile "tests/fixtures/preview-issue1.png"
  Right (ImageRGB8 rgb, CPNone) <- decodeResizable opaque
  Right reference' <- pure $ decodeImage opaque
  imageData rgb `shouldBe` imageData (convertRGB8 reference')

testPngRefused :: IO ()
testPngRefused =
  forM_ inputs $ \(input, err) ->
    either Just (const Nothing) <$> decodeResizable input `shouldReturn` Just err
  where
    inputs =
      [ (pngShortImageData, "IDAT stream too short"),
        (pngSideAbove16384, "image width exceeds user limit"),
        (LB.toStrict $ encodeGifImage $ generateImage (\_ _ -> 0) 16 16, "unsupported image format"),
        (LB.toStrict $ encodeBitmap $ generateImage (\_ _ -> PixelRGB8 0 0 0) 16 16, "unsupported image format")
      ]

testLargePngChunks :: IO ()
testLargePngChunks = do
  let png = LB.toStrict $ encodePng $ generateImage (\x y -> PixelRGB8 (fromIntegral x) (fromIntegral y) 0) 64 48
      withPrivate = B.take 33 png <> pngChunk "prVt" (B.replicate (32 * 1048576) 0) <> B.drop 33 png
      withCritical = B.take 33 png <> bigEndian 4 9000000 <> "PRVT" <> B.drop 33 png
  initial <- sandboxInitialMemory
  expected <- framesOf defaultLimits wholeBox (InputBytes png)
  framesOf defaultLimits wholeBox (InputBytes withPrivate) `shouldReturn` expected
  peak <- either (fail . show) (pure . snd) =<< stillPeak withPrivate wholeBox
  peak - initial `shouldSatisfy` (< 8 * 1048576)
  either Just (const Nothing) <$> framesOf defaultLimits wholeBox (InputBytes withCritical) `shouldReturn` Just (FRefused "PNG chunk is too large")

testLargePngProfile :: IO ()
testLargePngProfile = do
  rec709 <- B.readFile "cbits/media-sandbox/compact-icc-profiles/profiles/Rec709-v4.icc"
  let size = 4 * 1048576
      profile = bigEndian 4 size <> B.drop 4 rec709 <> B.replicate (size - B.length rec709) 0
      png = LB.toStrict $ encodePng $ generateImage (\x y -> PixelRGB8 (fromIntegral x) (fromIntegral y) 0) 64 48
      profiled = B.take 33 png <> pngChunk "iCCP" ("test\0\0" <> LB.toStrict (Z.compress $ LB.fromStrict profile)) <> B.drop 33 png
  Right shown <- pixelsOf png
  Right converted <- pixelsOf profiled
  converted `shouldNotBe` shown
  plain <- either (fail . show) (pure . snd) =<< stillPeak png wholeBox
  peak <- either (fail . show) (pure . snd) =<< stillPeak profiled wholeBox
  peak - plain `shouldSatisfy` (< 4 * fromIntegral size)

testLargeCmykJpegProfile :: IO ()
testLargeCmykJpegProfile = do
  let size = 786432
      rgb = generateImage (\x y -> PixelRGB8 (fromIntegral x) (fromIntegral y) 0) 16384 64
      cmyk = LB.toStrict $ encodeDirectJpegAtQualityWithMetadata 90 mempty (convertImage rgb :: Image PixelCMYK8)
      profiled = jpegWithIcc (bigEndian 4 size <> B.drop 4 (cmykProfile 0.04) <> B.replicate (size - B.length (cmykProfile 0.04)) 0) cmyk
  Right shown <- pixelsOf cmyk
  Right converted <- pixelsOf profiled
  converted `shouldNotBe` shown
  forM_ [(12288, 12288), wholeBox] $ \box -> do
    plain <- either (fail . show) (pure . snd) =<< stillPeak cmyk box
    peak <- either (fail . show) (pure . snd) =<< stillPeak profiled box
    (box, peak - plain) `shouldSatisfy` ((< 7 * fromIntegral size `div` 2) . snd)

testHeaderReadMemory :: IO ()
testHeaderReadMemory = do
  initial <- sandboxInitialMemory
  jpeg <- encodeRGB 20 Nothing $ photo (400, 300)
  small <- encodeRGB 20 Nothing $ photo (64, 48)
  progressive : _ <- filter ((<= 65536) . B.length) <$> mapM (\side -> encodeRGB 90 Nothing $ MS.noise (side, side)) [256, 252 .. 8]
  sent <- B.readFile "tests/fixtures/test.jpg"
  logo <- B.readFile "tests/fixtures/logo-large-rgba.png"
  lossless <- B.readFile "cbits/media-sandbox/libwebp/webp_js/test_webp_wasm.webp"
  webp <- B.readFile "cbits/media-sandbox/libwebp/examples/test.webp"
  frame <- B.drop 12 . losslessWebpOfSize (2, 2) <$> B.readFile "tests/fixtures/webp/lossless-alpha-9000x9000.webp"
  [jpegPreview, pngPreview] <- forM [sent, logo] $ \original ->
    either fail (either fail pure . B64.decode . B.drop 8 . snd . B.breakSubstring ";base64,") =<< prepareOne pickedLimits (InputBytes original) False (PrepareDataUri 14000)
  let gifOf n = either fail (pure . LB.toStrict) $ encodeGifImages LoopingForever $ replicate n (palette, 1, generateImage (\x y -> fromIntegral $ (x + y) `mod` 4) 2 2)
      palette = generateImage (\x _ -> PixelRGB8 (fromIntegral $ x * 85) 0 0) 4 1
  oneFrame <- gifOf 1
  twoFrames <- gifOf 2
  framesGif <- gifOf $ (65536 - B.length oneFrame) `div` (B.length twoFrames - B.length oneFrame) + 1
  let exifOf n j = B.take 2 j <> "\xFF\xE1" <> bigEndian 2 n <> "Exif\0\0" <> B.replicate (n - 8) 0 <> B.drop 2 j
      iccOf n = withIccProfile [iccChunk 1 1 $ B.replicate n 0]
      png = LB.toStrict $ encodePng $ generateImage (\x y -> PixelRGB8 (fromIntegral x) (fromIntegral y) 0) 64 48
      animation = "VP8X" <> le 4 10 <> B.pack [0x12, 0, 0, 0] <> le 3 1 <> le 3 1 <> "ANIM" <> le 4 6 <> le 4 0 <> le 2 0
      anmf = "ANMF" <> le 4 (16 + B.length frame) <> le 3 0 <> le 3 0 <> le 3 1 <> le 3 1 <> le 3 10 <> "\0" <> frame
      framesWebp = animation <> B.concat (replicate ((65536 - 12 - B.length animation) `div` B.length anmf) anmf)
      noiseGifs = [g | side <- [400, 396 .. 8], let g = LB.toStrict $ encodeGifImage (pixelMap (\(PixelRGB8 r _ _) -> r) (MS.noise (side, side))), B.length g <= 65536]
      inputs =
        [ ("JPEG with an EXIF segment to 64 KiB", exifOf (65534 - B.length jpeg) jpeg),
          ("BMP", LB.toStrict $ encodeBitmap $ photo (128, 170)),
          ("lossless WebP, its first 64 KiB", B.take 65536 lossless),
          ("WebP", webp),
          ("JPEG photo, its first 16 KB", B.take 16384 sent),
          ("PNG with alpha, its first 16 KB", B.take 16384 logo)
        ]
          <> [("GIF of noise", g) | g <- take 1 noiseGifs]
          <> [ ("JPEG preview of 14000 characters", jpegPreview),
               ("PNG preview with alpha of 14000 characters", pngPreview),
               ("JPEG with an ICC profile of 60 KiB", iccOf 61440 small),
               ("JPEG with an EXIF segment and an ICC profile to 64 KiB", exifOf 32768 $ iccOf (65536 - B.length small - 32788) small),
               ("progressive JPEG", progressive),
               ("PNG with an ICC profile to 64 KiB", pngWithIccProfile (B.replicate (65536 - B.length png - 29) 0) png),
               ("GIF of 2 x 2 frames to 64 KiB", framesGif),
               ("WebP of 2 x 2 frames to 64 KiB", "RIFF" <> le 4 (4 + B.length framesWebp) <> "WEBP" <> framesWebp),
               ("TIFF with an ICC profile to 64 KiB", rgbTiff (B.replicate (65536 - 137) 0) 1 [0, 0, 0]),
               ("JPEG of 14000 empty APP1 segments", B.take 2 jpeg <> B.concat (replicate 14000 "\xFF\xE1\0\2") <> B.drop 2 jpeg)
             ]
  forM_ inputs $ \(name, input) -> do
    (ImageHeader headerFormat w h _ _ _, peak) <- either (fail . ((name <> ": ") <>) . show) pure =<< headerPeak input
    capped <- headerOf defaultLimits (InputBytes input)
    putStrLn $ name <> ": " <> show (B.length input) <> " bytes, " <> show headerFormat <> " " <> show w <> "x" <> show h <> ", module memory grown by " <> show ((peak - initial) `div` 1024) <> " KiB, " <> either (const "refused") (const "read") capped <> " as a header read"
    (name, void capped) `shouldSatisfy` (either (== FTooLarge) (const True) . snd)

pngShortImageData :: B.ByteString
pngShortImageData = pngWithSides 2048 2048 $ blankPng 2048 1

pngSideAbove16384 :: B.ByteString
pngSideAbove16384 = pngWithSides 65537 65537 $ blankPng 1 1

blankPng :: Int -> Int -> B.ByteString
blankPng w h = LB.toStrict $ encodePng (generateImage (\_ _ -> 0) w h :: Image Pixel8)

testSandboxInflate :: IO ()
testSandboxInflate = do
  forM_ [1, 6, 9] $ \level ->
    sameAsZlib ("zlib level " <> show level) 300 craftedRows $
      LB.toStrict $ Z.compressWith Z.defaultCompressParams {Z.compressLevel = Z.compressionLevel level} $ LB.fromStrict craftedRows
  sameAsZlib "stored and fixed Huffman blocks" 511 handBuiltRows $
    "\x78\x01" <> packBits (replicate 8 False <> bytesBits (B.pack [0, 4, 255, 251] <> handBuiltStored) <> [True, True, False] <> concatMap deflatedBits handBuiltTokens <> codeBits 7 0) <> adler32 handBuiltRows
  where
    bytesBits = concatMap (extraBits 8 . fromIntegral) . B.unpack
    packBits [] = B.empty
    packBits bits = let (byte, rest) = splitAt 8 bits in B.cons (foldl' (\acc (i, bit) -> if bit then setBit acc i else acc) 0 (zip [0 ..] byte)) (packBits rest)

sameAsZlib :: String -> Int -> B.ByteString -> B.ByteString -> IO ()
sameAsZlib name width rows stream = do
  (name, inflated == rows) `shouldBe` (name, True)
  Right pixels <- pixelsOf png
  (name, V.length pixels, V.length $ V.filter id $ V.zipWith (/=) pixels expected) `shouldBe` (name, V.length expected, 0)
  where
    inflated = LB.toStrict $ Z.decompress $ LB.fromStrict stream
    png = pngOf width (B.length inflated `div` (width + 1)) 8 0 stream
    expected = V.fromList $ concatMap (\g -> [g, g, g, 255]) $ unfilteredGrey width inflated

pngOf :: Int -> Int -> Word8 -> Word8 -> B.ByteString -> B.ByteString
pngOf width height depth colour stream =
  "\137PNG\r\n\26\n" <> pngChunk "IHDR" (bigEndian 4 width <> bigEndian 4 height <> B.pack [depth, colour, 0, 0, 0]) <> pngChunk "IDAT" stream <> pngChunk "IEND" ""

testSandboxDefilter :: IO ()
testSandboxDefilter =
  forM_ [(depth, channels, first) | depth <- [8, 16], channels <- [1 .. 4], first <- [0 .. 4]] $ \(depth, channels, first) -> do
    let bpp = channels * fromIntegral depth `div` 8
        rows = [B.pack [fromIntegral (x * 37 + y * 101 + i * 59 + x * y * 7 + x `div` 3 * i) | x <- [0 .. 36], i <- [0 .. bpp - 1]] | y <- [0 .. 19 :: Int]]
        filtered = B.concat $ zipWith3 (filteredRow bpp) [fromIntegral $ (first + y) `mod` 5 | y <- [0 .. 19 :: Int]] (B.replicate (37 * bpp) 0 : rows) rows
        png = pngOf 37 20 depth ([0, 4, 2, 6] !! (channels - 1)) $ LB.toStrict $ Z.compress $ LB.fromStrict filtered
        expected = premultipliedSamples $ V.fromList $ concatMap (rgbaOf depth channels) rows
    Right pixels <- pixelsOf png
    ((depth, channels, first), V.length pixels, V.length $ V.filter id $ V.zipWith (/=) pixels expected) `shouldBe` ((depth, channels, first), V.length expected, 0)

filteredRow :: Int -> Word8 -> B.ByteString -> B.ByteString -> B.ByteString
filteredRow bpp kind prior row = B.cons kind $ B.pack [B.index row i - predicted kind (at row (i - bpp)) (B.index prior i) (at prior (i - bpp)) | i <- [0 .. B.length row - 1]]
  where
    at s i = if i < 0 then 0 else B.index s i

rgbaOf :: Word8 -> Int -> B.ByteString -> [Word8]
rgbaOf depth channels row = concat [pixel $ take channels $ drop (x * channels) samples | x <- [0 .. length samples `div` channels - 1]]
  where
    samples = if depth == 16 then [B.index row i | i <- [0, 2 .. B.length row - 1]] else B.unpack row
    pixel [g] = [g, g, g, 255]
    pixel [g, a] = [g, g, g, a]
    pixel [r, g, b] = [r, g, b, 255]
    pixel rgba = rgba

testLibraryFilterImages :: IO ()
testLibraryFilterImages =
  forM_ names $ \name -> do
    input <- B.readFile $ pngDir </> name
    Right image <- pure $ decodeImage input
    Right pixels <- pixelsOf input
    let expected = premultipliedImage image
    (name, V.length pixels, V.length $ V.filter id $ V.zipWith (/=) pixels expected) `shouldBe` (name, V.length expected, 0)
  where
    names = [f <> n <> ".png" | f <- ["f00", "f01", "f02", "f03", "f04"], n <- ["n0g08", "n2c08"]] <> ["basn0g08.png", "basn2c08.png", "basn4a08.png", "basn6a08.png", "basi2c08.png", "basi4a08.png", "basi6a08.png", "z00n2c08.png", "z03n2c08.png", "z06n2c08.png", "z09n2c08.png"]

testPngDigests :: IO ()
testPngDigests = do
  names <- sort . filter (".png" `isSuffixOf`) <$> listDirectory pngDir
  files <- forM names $ \name -> (,) name <$> B.readFile (pngDir </> name)
  [rec709, sGrey] <- forM ["Rec709-v4", "sGrey-v4"] $ \name -> B.readFile $ "cbits/media-sandbox/compact-icc-profiles/profiles" </> name <> ".icc"
  p3 <- B.readFile displayP3File
  let rgb = LB.toStrict $ encodePng gradient
      grey = LB.toStrict $ encodePng $ extractLumaPlane gradient
      profiled =
        [ ("Rec709 RGB PNG", pngWithIccProfile rec709 rgb),
          ("Display P3 RGBA PNG", pngWithIccProfile p3 $ LB.toStrict $ encodePng transparentGradient),
          ("sGrey grey PNG", pngWithIccProfile sGrey grey),
          ("Rec709 grey PNG", pngWithIccProfile rec709 grey),
          ("sGrey RGB PNG", pngWithIccProfile sGrey rgb)
        ]
  digests <- forM (files <> profiled) $ \(name, input) -> do
    shown <- pixelsOf input
    prepared <- prepareOne pickedLimits (InputBytes input) False (PrepareFile PrepareAuto 261120)
    pure (name, either show (digestOf . B.pack . V.toList) shown <> " " <> either ("refused: " <>) preparedPixels prepared)
  digests `shouldBe` expectedDigests digests

unfilteredGrey :: Int -> B.ByteString -> [Word8]
unfilteredGrey width inflated = concat $ drop 1 $ scanl unfilterRow (replicate width 0) scanlines
  where
    stride = width + 1
    scanlines = [(B.index inflated (r * stride), B.unpack $ B.take width $ B.drop (r * stride + 1) inflated) | r <- [0 .. B.length inflated `div` stride - 1]]
    unfilterRow prior (kind, pixels) = reverse $ foldl' (\done (x, b, c) -> x + predicted kind (lastOf done) b c : done) [] (zip3 pixels prior (0 : prior))
    lastOf (a : _) = a
    lastOf [] = 0

predicted :: Word8 -> Word8 -> Word8 -> Word8 -> Word8
predicted kind a b c = case kind of
  1 -> a
  2 -> b
  3 -> fromIntegral ((fromIntegral a + fromIntegral b :: Int) `div` 2)
  4 -> paethOf a b c
  _ -> 0

paethOf :: Word8 -> Word8 -> Word8 -> Word8
paethOf a b c
  | pa <= pb && pa <= pc = a
  | pb <= pc = b
  | otherwise = c
  where
    p = toInt a + toInt b - toInt c
    (pa, pb, pc) = (abs (p - toInt a), abs (p - toInt b), abs (p - toInt c))
    toInt = fromIntegral :: Word8 -> Int

craftedRows :: B.ByteString
craftedRows = B.concat [B.cons (fromIntegral $ r `mod` 5) (scanline r) | r <- [0 .. 299]]
  where
    scanline :: Int -> B.ByteString
    scanline r = case r `mod` 6 of
      0 -> B.replicate 300 0
      1 -> B.take 300 $ B.concat $ replicate 150 $ noise r (2 + r `mod` 39)
      2 -> scanline (r - 1)
      3 -> noise r 300
      4 -> B.replicate 150 (fromIntegral r) <> noise r 150
      _ -> let block = noise r (9 + r `mod` 32) in B.take 300 $ B.concat $ block : B.take (B.length block - 1) block : replicate 40 block
    noise r n = B.pack [fromIntegral (i * i * 31 + r * 7 + i) | i <- [0 .. n - 1]]

data Deflated = Literal Word8 | Copy Int Int

handBuiltStored :: B.ByteString
handBuiltStored = B.concat [B.cons 0 $ B.pack [fromIntegral (i * 73 + r * 29) | i <- [0 .. 510]] | r <- [0, 1 :: Int]]

handBuiltTokens :: [Deflated]
handBuiltTokens = concatMap scanline [2 .. 159]
  where
    scanline :: Int -> [Deflated]
    scanline r
      | r == 63 = Literal 0 : literals r 253 <> [Copy 258 1]
      | r == 127 = Literal 2 : literals r 253 <> [Copy 258 9]
      | otherwise = Literal (fromIntegral $ r `mod` 5) : fill r 511 (drop (r * 7 `mod` length cases) $ cycle cases)
    cases = [(l, d) | d <- [1 .. 40], l <- nub [3, d - 1, d, d + 1, 2 * d + 1, 258], l >= 3]
    fill r n ((l, d) : rest)
      | n < 4 = literals r n
      | l < n = Literal (fromIntegral $ r + n) : Copy l d : fill r (n - l - 1) rest
      | otherwise = [Literal (fromIntegral $ r + n), Copy (n - 1) d]
    fill r n [] = literals r n
    literals r n = [Literal (fromIntegral $ r * 11 + i * 23) | i <- [1 .. n]]

handBuiltRows :: B.ByteString
handBuiltRows = B.pack $ toList $ foldl' add (Seq.fromList $ B.unpack handBuiltStored) handBuiltTokens
  where
    add out (Literal b) = out Seq.|> b
    add out (Copy l d) = foldl' (\o _ -> o Seq.|> Seq.index o (Seq.length o - d)) out [1 .. l]

deflatedBits :: Deflated -> [Bool]
deflatedBits (Literal b) = literalCode (fromIntegral b)
deflatedBits (Copy l d) = literalCode (257 + li) <> extraBits (lengthExtra !! li) (l - lengthBase !! li) <> codeBits 5 di <> extraBits (distanceExtra !! di) (d - distanceBase !! di)
  where
    li = length (takeWhile (<= l) lengthBase) - 1
    di = length (takeWhile (<= d) distanceBase) - 1
    lengthBase = [3, 4, 5, 6, 7, 8, 9, 10, 11, 13, 15, 17, 19, 23, 27, 31, 35, 43, 51, 59, 67, 83, 99, 115, 131, 163, 195, 227, 258]
    lengthExtra = [0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0]
    distanceBase = [1, 2, 3, 4, 5, 7, 9, 13, 17, 25, 33, 49, 65, 97, 129, 193, 257, 385, 513, 769, 1025, 1537, 2049, 3073, 4097, 6145, 8193, 12289, 16385, 24577]
    distanceExtra = [0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6, 7, 7, 8, 8, 9, 9, 10, 10, 11, 11, 12, 12, 13, 13]

literalCode :: Int -> [Bool]
literalCode s
  | s <= 143 = codeBits 8 (0x30 + s)
  | s <= 255 = codeBits 9 (0x190 + s - 144)
  | s <= 279 = codeBits 7 (s - 256)
  | otherwise = codeBits 8 (0xC0 + s - 280)

codeBits :: Int -> Int -> [Bool]
codeBits n v = [testBit v i | i <- [n - 1, n - 2 .. 0]]

extraBits :: Int -> Int -> [Bool]
extraBits n v = [testBit v i | i <- [0 .. n - 1]]

pngWithSides :: Int -> Int -> B.ByteString -> B.ByteString
pngWithSides w h png = B.take 8 png <> pngChunk "IHDR" (bigEndian 4 w <> bigEndian 4 h <> B.take 5 (B.drop 24 png)) <> B.drop 33 png

pngWithIccProfile :: B.ByteString -> B.ByteString -> B.ByteString
pngWithIccProfile profile png = B.take 33 png <> pngChunk "iCCP" ("test\0\0" <> zlibStored profile) <> B.drop 33 png

pngChunk :: B.ByteString -> B.ByteString -> B.ByteString
pngChunk name body = bigEndian 4 (B.length body) <> name <> body <> bigEndian 4 (fromIntegral $ crc32 $ name <> body)

crc32 :: B.ByteString -> Word32
crc32 = complement . B.foldl' (\c b -> crcTable V.! fromIntegral ((c `xor` fromIntegral b) .&. 0xff) `xor` shiftR c 8) 0xffffffff

crcTable :: V.Vector Word32
crcTable = V.generate 256 $ \n -> iterate step (fromIntegral n) !! 8
  where
    step c = if testBit c 0 then 0xedb88320 `xor` shiftR c 1 else shiftR c 1

zlibStored :: B.ByteString -> B.ByteString
zlibStored s = "\x78\x01\x01" <> B.reverse (bigEndian 2 n) <> B.reverse (bigEndian 2 $ 65535 - n) <> s <> adler32 s
  where
    n = B.length s

adler32 :: B.ByteString -> B.ByteString
adler32 s = bigEndian 4 (b * 65536 + a)
  where
    (a, b) = B.foldl' (\(x, y) w -> let x' = (x + fromIntegral w) `mod` 65521 in (x', (y + x') `mod` 65521)) (1, 0) s

withIccProfile :: [B.ByteString] -> B.ByteString -> B.ByteString
withIccProfile chunks jpeg = B.take 2 jpeg <> B.concat ["\xFF\xE2" <> bigEndian 2 (14 + B.length c) <> "ICC_PROFILE\0" <> c | c <- chunks] <> B.drop 2 jpeg

iccChunk :: Int -> Int -> B.ByteString -> B.ByteString
iccChunk n count profile = B.pack [fromIntegral n, fromIntegral count] <> profile

bigEndian :: Int -> Int -> B.ByteString
bigEndian n v = B.pack [fromIntegral (v `shiftR` (8 * i)) | i <- [n - 1, n - 2 .. 0]]

testPngFittedFromRows :: IO ()
testPngFittedFromRows =
  forM_ cases $ \(name, png, expected, tolerance) -> do
    prepared <- prepare defaultLimits (InputBytes png) (FittedWithin 64) False (const [PrepareFile PreparePNG 1048576])
    case prepared of
      Right (_, [Right out]) -> do
        image <- either fail (pure . convertRGBA8) $ decodePng out
        let (largest, _) = differences (imageData image) (imageData expected)
        (name, imageWidth image, imageHeight image) `shouldBe` (name, 64, 43)
        (name, largest) `shouldSatisfy` ((<= tolerance) . snd)
      _ -> expectationFailure $ name <> ": " <> show (fmap (map (fmap B.length) . snd) prepared)
  where
    cases =
      [ ("RGB", LB.toStrict $ encodePng opaque, convertRGBA8 $ ImageRGB8 $ catmullRom [] (64, 43) $ catmullRom [] (128, 85) opaque, 2),
        ("interlaced RGB", interlacedPng 2 (\x y -> let PixelRGB8 r g b = pixelAt opaque x y in [r, g, b]) 300 200, convertRGBA8 $ ImageRGB8 $ catmullRom [] (64, 43) $ catmullRom [] (128, 85) opaque, 2),
        ("RGBA", LB.toStrict $ encodePng translucent, weighted (64, 43) $ weighted (128, 85) translucent, 4)
      ]
    opaque = generateImage (\x y -> PixelRGB8 (fromIntegral $ x * 255 `div` 300) (fromIntegral $ y * 255 `div` 200) (checker x y)) 300 200
    translucent = generateImage (\x y -> let PixelRGB8 r g b = pixelAt opaque x y in PixelRGBA8 r g b (fromIntegral $ 128 + (x + 2 * y) `mod` 128)) 300 200
    checker x y = if even (x `div` 20 + y `div` 20) then 0 else 255
    weighted size = pixelMap unpremultiplied . catmullRom [STBIR.flag_ALPHA_PREMULTIPLIED] size . pixelMap premultiplied

testPngDisplaySizeFromRows :: IO ()
testPngDisplaySizeFromRows = do
  let source = generateImage (\x y -> PixelRGB8 (fromIntegral $ x `div` 36) (fromIntegral $ y `div` 4) (if even (x `div` 100 + y `div` 100) then 40 else 220)) 9000 1000
  prepared <- prepare defaultLimits (InputBytes $ LB.toStrict $ encodePng source) displayBox False (const [PrepareFile PreparePNG 100000000])
  case prepared of
    Right (_, [Right out]) -> do
      image <- either fail (pure . convertRGBA8) $ decodePng out
      let expected = convertRGBA8 $ ImageRGB8 $ scaleRGB8 source (2250, 250)
          (_, mean) = differences (imageData image) (imageData expected)
      (imageWidth image, imageHeight image) `shouldBe` (2250, 250)
      mean `shouldSatisfy` (<= 2)
    _ -> expectationFailure $ show $ fmap (map (fmap B.length) . snd) prepared

testPngRowsConvertedFirst :: IO ()
testPngRowsConvertedFirst = do
  sGrey <- B.readFile "cbits/media-sandbox/compact-icc-profiles/profiles/sGrey-v4.icc"
  let lines' = generateImage (\x y -> if x `mod` 4 == 0 || y `mod` 4 == 0 then 0 else 255) 600 400 :: Image Pixel8
      png = pngWithIccProfile (withGamma 1.8 sGrey) $ LB.toStrict $ encodePng lines'
  Right (_, _, whole) <- framesOf defaultLimits wholeBox (InputBytes png)
  prepared <- prepare defaultLimits (InputBytes png) (FittedWithin 64) False (const [PrepareFile PreparePNG 1048576])
  case prepared of
    Right (_, [Right out]) -> do
      image <- either fail (pure . convertRGBA8) $ decodePng out
      let wholeGrey = meanRed whole
          reducedGrey = meanRed (imageData image)
      (wholeGrey, reducedGrey) `shouldSatisfy` \(a, b) -> abs (a - b) <= 3
    _ -> expectationFailure $ show $ fmap (map (fmap B.length) . snd) prepared
  where
    meanRed pixels = fromIntegral (sum [fromIntegral (pixels V.! i) :: Int | i <- [0, 4 .. V.length pixels - 1]]) / fromIntegral (V.length pixels `div` 4) :: Double
    withGamma gamma icc = B.take (curve icc + 12) icc <> foldMap (bigEndian 4) [round (gamma * 65536 :: Double), 0x10000, 0, 0, 0] <> B.drop (curve icc + 32) icc
    curve icc = sum $ take 1 [number (B.drop (136 + 12 * i) icc) | i <- [0 .. number (B.drop 128 icc) - 1], B.take 4 (B.drop (132 + 12 * i) icc) == "kTRC"]
    number = B.foldl' (\n b -> n * 256 + fromIntegral b) 0 . B.take 4

testPngRowsTruncated :: IO ()
testPngRowsTruncated = do
  let png = LB.toStrict $ encodePng $ generateImage (\x y -> PixelRGB8 (fromIntegral x) (fromIntegral y) (fromIntegral $ x + y)) 300 200
  whole <- prepare defaultLimits (InputBytes png) (FittedWithin 64) False (const [PrepareFile PreparePNG 1048576])
  fmap (map (fmap B.length) . snd) whole `shouldSatisfy` either (const False) (all isRight)
  truncated <- prepare defaultLimits (InputBytes $ B.take (B.length png `div` 2) png) (FittedWithin 64) False (const [PrepareFile PreparePNG 1048576])
  either Just (const Nothing) truncated `shouldBe` Just (FRefused "PNG image is truncated")

differences :: V.Vector Word8 -> V.Vector Word8 -> (Int, Double)
differences a b = (maximum (0 : ds), fromIntegral (sum ds) / fromIntegral (max 1 $ length ds))
  where
    ds = zipWith (\x y -> abs (fromIntegral x - fromIntegral y)) (V.toList a) (V.toList b) <> replicate (abs (V.length a - V.length b)) 255

catmullRom :: STBIR.STBIRPixel a => [STBIR.Flag] -> (Int, Int) -> Image a -> Image a
catmullRom flags (w, h) = STBIR.resize options w h
  where
    options = STBIR.defaultOptions {STBIR.flags = flags, STBIR.filterHorizontal = STBIR.FILTER_CATMULLROM, STBIR.filterVertical = STBIR.FILTER_CATMULLROM}

premultiplied :: PixelRGBA8 -> PixelRGBA8
premultiplied (PixelRGBA8 r g b a) = PixelRGBA8 (times r) (times g) (times b) a
  where
    times c = fromIntegral ((fromIntegral c * fromIntegral a + 127) `div` 255 :: Int)

unpremultiplied :: PixelRGBA8 -> PixelRGBA8
unpremultiplied (PixelRGBA8 r g b a) = PixelRGBA8 (divided r) (divided g) (divided b) a
  where
    divided c = if a == 0 then 0 else fromIntegral (min 255 ((fromIntegral c * 255 + fromIntegral a `div` 2) `div` fromIntegral a) :: Int)

interlacedPng :: Word8 -> (Int -> Int -> [Word8]) -> Int -> Int -> B.ByteString
interlacedPng colourType pixel w h = "\x89PNG\r\n\x1a\n" <> pngChunk "IHDR" header <> pngChunk "IDAT" (LB.toStrict $ Z.compress $ LB.fromStrict passes) <> pngChunk "IEND" ""
  where
    header = bigEndian 4 w <> bigEndian 4 h <> B.pack [8, colourType, 0, 0, 1]
    passes = B.concat [B.pack (0 : concat [pixel x y | x <- [x0, x0 + dx .. w - 1]]) | (x0, y0, dx, dy) <- adam7, x0 < w, y <- [y0, y0 + dy .. h - 1]]
    adam7 = [(0, 0, 8, 8), (4, 0, 8, 8), (0, 4, 4, 8), (2, 0, 4, 4), (0, 2, 2, 4), (1, 0, 2, 2), (0, 1, 1, 2)] :: [(Int, Int, Int, Int)]

testScaleResearch :: IO ()
testScaleResearch = do
  Right src <- decodeImage <$> B.readFile "tests/fixtures/preview-issue1.png"
  Right (ImageRGB8 expected) <- decodeImage <$> B.readFile "tests/fixtures/preview-issue1-400x200-sharpened.png"
  let scaled = scaleRGB8 (convertRGB8 src) (400, 200)
  imageSize (ImageRGB8 scaled) `shouldBe` (400, 200)
  pixelFold (\n x y p -> if p == pixelAt expected x y then n else n + 1) (0 :: Int) scaled `shouldBe` 0

testScaleSameSize :: IO ()
testScaleSameSize = do
  let rgb = generateImage (\x y -> PixelRGB8 (fromIntegral $ x * 4) (fromIntegral $ y * 5) 128) 64 48
      rgba = generateImage (\x y -> PixelRGBA8 (fromIntegral $ x * 4) (fromIntegral $ y * 5) 128 (fromIntegral $ x + y)) 64 48
  imageData (scaleRGB8 rgb (64, 48)) `shouldBe` imageData rgb
  imageData (scaleRGBA8 rgba (64, 48)) `shouldBe` imageData rgba

testCropToSquare :: IO ()
testCropToSquare = do
  let pixel :: Int -> Int -> PixelRGB8
      pixel x y = PixelRGB8 (fromIntegral x) (fromIntegral y) 128
      rgbaPixel :: Int -> Int -> PixelRGBA8
      rgbaPixel x y = PixelRGBA8 (fromIntegral x) (fromIntegral y) 128 200
  ImageRGB8 wide <- pure $ cropToSquare $ ImageRGB8 $ generateImage pixel 7 4
  imageSize (ImageRGB8 wide) `shouldBe` (4, 4)
  imageData wide `shouldBe` imageData (generateImage (\x y -> pixel (x + 1) y) 4 4)
  ImageRGB8 tall <- pure $ cropToSquare $ ImageRGB8 $ generateImage pixel 4 7
  imageSize (ImageRGB8 tall) `shouldBe` (4, 4)
  imageData tall `shouldBe` imageData (generateImage (\x y -> pixel x (y + 1)) 4 4)
  ImageRGBA8 rgba <- pure $ cropToSquare $ ImageRGBA8 $ generateImage rgbaPixel 6 3
  imageSize (ImageRGBA8 rgba) `shouldBe` (3, 3)
  imageData rgba `shouldBe` imageData (generateImage (\x y -> rgbaPixel (x + 1) y) 3 3)
  ImageRGB8 square <- pure $ cropToSquare $ ImageRGB8 $ generateImage pixel 4 4
  imageData square `shouldBe` imageData (generateImage pixel 4 4)

testScaleTransparency :: IO ()
testScaleTransparency = do
  let scaled = scaleRGBA8 (generateImage pixel 64 64) (40, 40)
      visible = [p | y <- [0 .. 39], x <- [0 .. 39], let p@(PixelRGBA8 _ _ _ a) = pixelAt scaled x y, a > 0]
  filter (\(PixelRGBA8 r g b _) -> (r, g, b) /= (255, 0, 0)) visible `shouldBe` []
  any (\(PixelRGBA8 _ _ _ a) -> a < 255) visible `shouldBe` True
  where
    pixel x y
      | (x - 32) * (x - 32) + (y - 32) * (y - 32) < 400 = PixelRGBA8 255 0 0 255
      | even (x + y) = PixelRGBA8 0 255 0 0
      | otherwise = PixelRGBA8 0 0 255 0

testJpegProfile :: IO ()
testJpegProfile = do
  displayP3 <- B.readFile displayP3File
  jpeg <- encodeRGB 90 Nothing gradient
  let (start, rest) = B.splitAt 100 p3Profile
  Right (img, profile) <- decodeResizable $ withIccProfile [iccChunk 2 2 rest, iccChunk 1 2 start] jpeg
  profile `shouldBe` CPDisplayP3
  Right (_, profile') <- decodeResizable $ withIccProfile [iccChunk 1 1 $ iccProfile "RGB " $ 33759 + 2 : drop 1 p3Primaries] jpeg
  profile' `shouldBe` CPDisplayP3
  Right jpegData <- resizeImage IFJpeg 261120 img profile
  LB.toStrict jpegData `shouldSatisfy` (displayP3 `B.isInfixOf`)
  Right pngData <- resizeImage IFPng 261120 img profile
  forM_ [jpegData, pngData] $ \resized -> resizedProfile resized `shouldReturn` profile

testPngProfile :: IO ()
testPngProfile = do
  let png = pngWithIccProfile p3Profile $ LB.toStrict $ encodePng transparentGradient
  Right (img, profile) <- decodeResizable png
  profile `shouldBe` CPDisplayP3
  forM_ [IFJpeg, IFPng] $ \format -> do
    Right resized <- resizeImage format 261120 img profile
    resizedProfile resized `shouldReturn` profile
  Right uri <- resizeImageDataUri 14000 img profile
  uri `shouldSatisfy` ("data:image/png;base64," `LB.isPrefixOf`)
  uriProfile uri `shouldReturn` profile

testWideGamutClamped :: IO ()
testWideGamutClamped = do
  proPhoto <- B.readFile "cbits/media-sandbox/compact-icc-profiles/profiles/ProPhoto-v4.icc"
  let png = pngWithIccProfile proPhoto $ LB.toStrict $ encodePng $ generateImage (\x _ -> fst (colours !! x)) (length colours) 1
  Right (_, _, pixels) <- framesOf defaultLimits wholeBox (InputBytes png)
  let shown i = (sample (4 * i), sample (4 * i + 1), sample (4 * i + 2))
      sample i = fromIntegral (pixels V.! i) :: Int
      near (r, g, b) (r', g', b') = all ((<= 1) . abs) [r - r', g - g', b - b']
  [(source, shown i, expected) | (i, (source, expected)) <- zip [0 ..] colours, not $ near (shown i) expected] `shouldBe` []
  where
    colours =
      [ (PixelRGB8 255 0 0, (255, 0, 26)),
        (PixelRGB8 0 255 0, (0, 255, 0)),
        (PixelRGB8 0 0 255, (0, 0, 255)),
        (PixelRGB8 255 255 0, (255, 255, 0)),
        (PixelRGB8 0 255 255, (0, 255, 254)),
        (PixelRGB8 255 0 255, (255, 0, 255)),
        (PixelRGB8 128 0 0, (183, 0, 10)),
        (PixelRGB8 0 128 0, (0, 157, 0)),
        (PixelRGB8 255 255 255, (255, 255, 255)),
        (PixelRGB8 0 0 0, (0, 0, 0)),
        (PixelRGB8 200 100 50, (252, 96, 64)),
        (PixelRGB8 60 180 240, (0, 203, 245))
      ]

testProfileDropped :: IO ()
testProfileDropped = do
  jpeg <- encodeRGB 90 Nothing gradient
  Right (img, CPNone) <- decodeResizable jpeg
  Right without <- resizeImage IFJpeg 261120 img CPNone
  forM_ profiles $ \profile -> do
    Right (img', profile') <- decodeResizable $ withIccProfile [iccChunk 1 1 profile] jpeg
    profile' `shouldBe` CPNone
    resizeImage IFJpeg 261120 img' profile' `shouldReturn` Right without
  where
    profiles =
      [ iccProfile "RGB " srgbPrimaries,
        iccProfile "RGB " $ 33759 + 3 : drop 1 p3Primaries,
        iccProfile "GRAY" p3Primaries,
        patch 128 (bigEndian 4 9) p3Profile,
        patch 160 (bigEndian 4 209) p3Profile
      ]
    srgbPrimaries = [28576, 14581, 912, 25239, 46983, 6361, 9375, 3972, 46787]
    patch i bytes profile = B.take i profile <> bytes <> B.drop (i + B.length bytes) profile

testProfileAboveLimit :: IO ()
testProfileAboveLimit = do
  let img = ImageRGB8 gradient
  forM_ [IFJpeg, IFPng] $ \format -> do
    Right without <- resizeImage format 4799 img CPNone
    resizeImage format 4799 img CPDisplayP3 `shouldReturn` Right without
    Right kept <- resizeImage format 4800 img CPDisplayP3
    resizedProfile kept `shouldReturn` CPDisplayP3
  Right uriWithout <- resizeImageDataUri 6399 img CPNone
  resizeImageDataUri 6399 img CPDisplayP3 `shouldReturn` Right uriWithout
  Right uri <- resizeImageDataUri 6400 img CPDisplayP3
  uriProfile uri `shouldReturn` CPDisplayP3

testJpegProfileInconsistent :: IO ()
testJpegProfileInconsistent = do
  jpeg <- encodeRGB 90 Nothing gradient
  let (start, rest) = B.splitAt 100 p3Profile
  forM_
    [ [iccChunk 1 2 start],
      [iccChunk 1 2 start, iccChunk 1 2 rest],
      [iccChunk 1 2 start, iccChunk 2 3 rest],
      [iccChunk 0 1 start],
      [iccChunk 1 1 ""],
      ["\1"]
    ]
    $ \chunks -> do
      Right (_, profile) <- decodeResizable $ withIccProfile chunks jpeg
      profile `shouldBe` CPNone

gradient :: Image PixelRGB8
gradient = generateImage (\x y -> PixelRGB8 (fromIntegral $ x * 4) (fromIntegral $ y * 5) 128) 64 48

transparentGradient :: Image PixelRGBA8
transparentGradient = generateImage (\x y -> PixelRGBA8 (fromIntegral $ x * 4) (fromIntegral $ y * 5) 128 (fromIntegral $ 255 - x)) 64 48

displayP3File :: FilePath
displayP3File = "cbits/media-sandbox/compact-icc-profiles/profiles/DisplayP3-v4.icc"

p3Profile :: B.ByteString
p3Profile = iccProfile "RGB " p3Primaries

p3Primaries :: [Int]
p3Primaries = [33759, 15807, -69, 19135, 45367, 2745, 10296, 4363, 51385]

iccProfile :: B.ByteString -> [Int] -> B.ByteString
iccProfile colourSpace primaries = header <> bigEndian 4 3 <> B.concat entries <> B.concat tags
  where
    header = bigEndian 4 228 <> B.replicate 12 0 <> colourSpace <> "XYZ " <> B.replicate 104 0
    entries = [sig <> bigEndian 4 (168 + 20 * k) <> bigEndian 4 20 | (k, sig) <- zip [0 ..] ["rXYZ", "gXYZ", "bXYZ"]]
    tags = ["XYZ \0\0\0\0" <> B.concat (map (bigEndian 4) $ take 3 $ drop (3 * k) primaries) | k <- [0 .. 2]]

resizedProfile :: LB.ByteString -> IO ColourProfile
resizedProfile = fmap (either (const CPNone) snd) . decodeResizable . LB.toStrict

uriProfile :: LB.ByteString -> IO ColourProfile
uriProfile = either (const $ pure CPNone) resizedProfile . LB64.decode . LB.drop 1 . LB.dropWhile (/= ',')

baselineJpeg :: Image PixelRGB8 -> B.ByteString
baselineJpeg = LB.toStrict . encodeJpegAtQuality 90 . convertImage

imageSize :: DynamicImage -> (Int, Int)
imageSize = dynamicMap (\img -> (imageWidth img, imageHeight img))

shouldKeepAspect :: (Int, Int) -> (Int, Int) -> Expectation
shouldKeepAspect (w, h) (w', h') = abs (w * h' - h * w') `shouldSatisfy` (<= w' + h')

testFixturesDigests :: IO ()
testFixturesDigests = do
  digests <- fmap concat $ forM ["test.jpg", "logo.jpg", "logo-large-rgba.png", "preview-issue1.png"] $ \name -> do
    input <- B.readFile $ "tests/fixtures" </> name
    (<>)
      <$> preparedDigests name input False [PrepareFile PrepareAuto 261120, PrepareDataUri 14000, PrepareFile PrepareJPEG 10000, PrepareFile PreparePNG 10000, PrepareFile PrepareJPEG 20000]
      <*> preparedDigests name input True [PrepareDataUri 12500]
  digests `shouldBe` expectedDigests digests

testFileAndPreviewInOneCall :: IO ()
testFileAndPreviewInOneCall =
  forM_ ["test.jpg", "logo-large-rgba.png", "preview-issue1.png"] $ \name -> do
    input <- B.readFile $ "tests/fixtures" </> name
    let outputs = [PrepareFile PrepareAuto 261120, PrepareDataUri 14000]
    Right (_, results@[_, _]) <- prepare pickedLimits (InputBytes input) displayBox False (const outputs)
    separate <- forM outputs $ prepareOne pickedLimits (InputBytes input) False
    (name, results) `shouldBe` (name, separate)

testGeneratedDigests :: IO ()
testGeneratedDigests = do
  progressive <- encodeRGB 85 Nothing gradient
  digests <- fmap concat $ forM
    [ ("progressive JPEG", progressive),
      ("baseline JPEG", baselineJpeg gradient),
      ("grey JPEG", LB.toStrict $ encodeDirectJpegAtQualityWithMetadata 85 mempty $ extractLumaPlane gradient),
      ("opaque PNG", LB.toStrict $ encodePng gradient),
      ("transparent PNG", LB.toStrict $ encodePng transparentGradient),
      ("16-bit PNG", LB.toStrict $ encodePng $ generateImage (\x y -> PixelRGB16 (fromIntegral x * 300) (fromIntegral y * 700) 0) 96 80),
      ("16-bit transparent PNG", LB.toStrict $ encodePng $ generateImage (\x y -> PixelRGBA16 (fromIntegral x * 300) (fromIntegral y * 700) 0 30000) 96 80)
    ]
    $ \(name, input) -> preparedDigests name input False [PrepareFile PrepareAuto 261120, PrepareDataUri 14000]
  digests `shouldBe` expectedDigests digests

testDisplaySideDigests :: IO ()
testDisplaySideDigests = do
  pngs <- fmap concat $ forM [(8640, 8), (8, 8640), (4320, 4)] $ \size@(w, h) ->
    (<>)
      <$> preparedDigests ("opaque PNG " <> show size) (LB.toStrict $ encodePng $ generateImage (\_ _ -> PixelRGB8 0 0 0) w h) False outputs
      <*> preparedDigests ("transparent PNG " <> show size) (LB.toStrict $ encodePng $ generateImage (\_ _ -> PixelRGBA8 0 0 0 0) w h) False outputs
  jpegs <- fmap concat $ forM [(w, h) | side <- [4320, 4321, 8640, 8641, 17280, 17281, 17282, 34561, 65500], (w, h) <- [(side, 16), (16, side)]] $ \size@(w, h) -> do
    jpeg <- encodeRGB 90 Nothing $ generateImage (\_ _ -> PixelRGB8 128 128 128) w h
    preparedDigests ("JPEG " <> show size) jpeg False [PrepareFile PrepareJPEG 261120]
  let digests = pngs <> jpegs
  digests `shouldBe` expectedDigests digests
  where
    outputs = [PrepareFile PrepareAuto 261120, PrepareDataUri 12500, PrepareDataUri 14000]

testOrientationDigests :: IO ()
testOrientationDigests = do
  jpeg <- encodeRGB 95 Nothing gradient
  digests <- fmap concat $ forM [1 .. 8] $ \orientation ->
    preparedDigests ("orientation " <> show orientation) (jpegWithExif orientation jpeg) False [PrepareFile PrepareJPEG 261120, PrepareDataUri 14000]
  digests `shouldBe` expectedDigests digests

testDisplayP3Digests :: IO ()
testDisplayP3Digests = do
  profileBytes <- B.readFile displayP3File
  jpeg <- encodeRGB 80 Nothing gradient
  digests <-
    (<>)
      <$> preparedDigests
        "Display P3 JPEG"
        (withIccProfile [iccChunk 1 1 profileBytes] jpeg)
        False
        ( [PrepareFile PrepareJPEG 261120, PrepareFile PreparePNG 261120, PrepareDataUri 14000]
            <> [PrepareFile PrepareJPEG limit | limit <- [4799, 4800]]
            <> [PrepareDataUri limit | limit <- [6399, 6400]]
        )
      <*> preparedDigests "Display P3 PNG" (pngWithIccProfile profileBytes $ LB.toStrict $ encodePng transparentGradient) False [PrepareFile PrepareAuto 261120, PrepareDataUri 14000]
  digests `shouldBe` expectedDigests digests

testRefusedAsMaster :: IO ()
testRefusedAsMaster = do
  jpeg <- encodeRGB 75 Nothing gradient
  forM_
    ( [ ("JPEG with a side above 65500", jpegOfSize (65501, 16) jpeg),
        ("JPEG above 2^28 pixels", jpegOfSize (16385, 16384) jpeg),
        ("PNG with short image data", pngShortImageData),
        ("PNG with a side above 16384", pngSideAbove16384),
        ("text", "not a picture")
      ] ::
        [(String, B.ByteString)]
    )
    $ \(name, input) -> do
      prepared <- prepareOne pickedLimits (InputBytes input) False (PrepareFile PrepareAuto 261120)
      master <- masterPrepared input False (PrepareFile PrepareAuto 261120)
      (name, isLeft prepared, isLeft master) `shouldBe` (name, True, True)

testPreviewBeyondOthers :: IO ()
testPreviewBeyondOthers = withTempDirectory "tests/tmp" "image-preview" $ \dir -> do
  let path = dir </> "large.jpg"
      f = CryptoFile path Nothing
  B.writeFile path . jpegOfSize (4321, 4320) =<< encodeRGB 90 Nothing gradient
  imagePreview othersLimits f `shouldReturn` fixedImagePreview
  ImageData preview <- imagePreview pickedLimits f
  preview `shouldSatisfy` ("data:image/jpg;base64," `T.isPrefixOf`)

testMasterLimits :: IO ()
testMasterLimits = (maxDisplaySide, maxDecodeMemoryMB) `shouldBe` (4320, masterDecodeMemoryMB)
  where
#if defined(mobileBuild)
    masterDecodeMemoryMB = 512
#else
    masterDecodeMemoryMB = 1024
#endif

preparedDigests :: String -> B.ByteString -> Bool -> [PrepareOutput] -> IO [(String, String)]
preparedDigests name input square outputs = forM outputs $ \output -> do
  prepared <- prepareOne pickedLimits (InputBytes input) square output
  pure (name <> (if square then ", square" else "") <> ", " <> show output, either ("refused: " <>) outputDigest prepared)

outputDigest :: B.ByteString -> String
outputDigest bytes = maybe "not decoded" description (picture bytes) <> " " <> show (B.length bytes) <> ":" <> digestOf bytes
  where
    description (format, img) = let (w, h) = imageSize img in format <> " " <> show w <> "x" <> show h

preparedPixels :: B.ByteString -> String
preparedPixels bytes = case picture bytes of
  Just ("PNG", img) -> let (w, h) = imageSize img in "PNG " <> show w <> "x" <> show h <> " pixels:" <> digestOf (B.pack $ V.toList $ imageData $ convertRGBA8 img)
  _ -> outputDigest bytes

digestOf :: B.ByteString -> String
digestOf = BC.unpack . B.take 16 . B64.encode . C.sha256Hash

expectedDigests :: [(String, String)] -> [(String, String)]
expectedDigests digests = [(key, digest) | (key, _) <- digests, Just digest <- [lookup key preparedDigestTable]]

preparedDigestTable :: [(String, String)]
preparedDigestTable =
  [ ("test.jpg, PrepareFile PrepareAuto 261120", "JPEG 1280x720 158657:hZCoPmvl1rbqzT30"),
    ("test.jpg, PrepareDataUri 14000", "JPEG 518x291 13910:cBML3rVK1xt9KoHF"),
    ("test.jpg, PrepareFile PrepareJPEG 10000", "JPEG 298x168 9917:Qe0qeOlqYAmlaHl0"),
    ("test.jpg, PrepareFile PreparePNG 10000", "PNG 97x55 9985:yyG/XV0ZqFD3Ufmg"),
    ("test.jpg, PrepareFile PrepareJPEG 20000", "JPEG 486x273 19716:E6teBdfAZTeXrEpD"),
    ("test.jpg, square, PrepareDataUri 12500", "JPEG 379x379 12294:cJmv22FxJC6iAIgB"),
    ("logo.jpg, PrepareFile PrepareAuto 261120", "JPEG 200x200 9595:YKVs2rcrCOzTBoeL"),
    ("logo.jpg, PrepareDataUri 14000", "JPEG 200x200 12818:6su4OpvwiHVebcdb"),
    ("logo.jpg, PrepareFile PrepareJPEG 10000", "JPEG 200x200 9595:YKVs2rcrCOzTBoeL"),
    ("logo.jpg, PrepareFile PreparePNG 10000", "PNG 143x143 9678:90FYU7p/VDBYVQ5B"),
    ("logo.jpg, PrepareFile PrepareJPEG 20000", "JPEG 200x200 9595:YKVs2rcrCOzTBoeL"),
    ("logo.jpg, square, PrepareDataUri 12500", "JPEG 200x200 12066:jnhvufW6zhXJI079"),
    ("logo-large-rgba.png, PrepareFile PrepareAuto 261120", "PNG 1630x466 23418:f4ExBvkH8wecVU+N"),
    ("logo-large-rgba.png, PrepareDataUri 14000", "PNG 564x161 13522:8Ika4t8AGFZMWC+M"),
    ("logo-large-rgba.png, PrepareFile PrepareJPEG 10000", "JPEG 888x254 9819:K3yKZJkO15Yle6xn"),
    ("logo-large-rgba.png, PrepareFile PreparePNG 10000", "PNG 506x145 9962:V5w31olO3cin7AqK"),
    ("logo-large-rgba.png, PrepareFile PrepareJPEG 20000", "JPEG 1630x466 19894:/nnrG5DVVOQe+qWC"),
    ("logo-large-rgba.png, square, PrepareDataUri 12500", "PNG 466x466 4962:KQqAGDhfnKtj1W7p"),
    ("preview-issue1.png, PrepareFile PrepareAuto 261120", "JPEG 1200x600 64294:4pfdzF6M6rDtNeQA"),
    ("preview-issue1.png, PrepareDataUri 14000", "JPEG 922x461 13642:H/Vx0FJLmeoBIpin"),
    ("preview-issue1.png, PrepareFile PrepareJPEG 10000", "JPEG 531x266 9837:DJPPq+LRAmrEmoBN"),
    ("preview-issue1.png, PrepareFile PreparePNG 10000", "PNG 193x97 9833:qyybBBqWW9eIzox6"),
    ("preview-issue1.png, PrepareFile PrepareJPEG 20000", "JPEG 891x446 19478:FnbE6f8nCcrkB9vX"),
    ("preview-issue1.png, square, PrepareDataUri 12500", "JPEG 600x600 12214:2XYyiyTBwkpKwfjC"),
    ("progressive JPEG, PrepareFile PrepareAuto 261120", "JPEG 64x48 621:IC81NZoDzf5iZS60"),
    ("progressive JPEG, PrepareDataUri 14000", "JPEG 64x48 850:02Krzmam/Vhs8AEo"),
    ("baseline JPEG, PrepareFile PrepareAuto 261120", "JPEG 64x48 634:2ql2Y+xznUkW2SB8"),
    ("baseline JPEG, PrepareDataUri 14000", "JPEG 64x48 870:UtJyLLbGk3vmKILq"),
    ("grey JPEG, PrepareFile PrepareAuto 261120", "JPEG 64x48 499:h+apon92vc9JngsH"),
    ("grey JPEG, PrepareDataUri 14000", "JPEG 64x48 690:JVldpShFqt4qTVyL"),
    ("opaque PNG, PrepareFile PrepareAuto 261120", "JPEG 64x48 651:puIe6ndUwl7Tgus1"),
    ("opaque PNG, PrepareDataUri 14000", "JPEG 64x48 890:4x+F7WK1JCVGVkZs"),
    ("transparent PNG, PrepareFile PrepareAuto 261120", "PNG 64x48 143:hExIffEnGTCudES9"),
    ("transparent PNG, PrepareDataUri 14000", "PNG 64x48 214:iHcN94vAFBgWKsbg"),
    ("16-bit PNG, PrepareFile PrepareAuto 261120", "JPEG 96x80 907:uwmIeEzvh5OaPUEL"),
    ("16-bit PNG, PrepareDataUri 14000", "JPEG 96x80 1234:GT+rq7ngoubgPvft"),
    ("16-bit transparent PNG, PrepareFile PrepareAuto 261120", "PNG 96x80 270:ql7LDtn1t+AUaTcv"),
    ("16-bit transparent PNG, PrepareDataUri 14000", "PNG 96x80 382:A1qpJkAUfGk0K0pM"),
    ("opaque PNG (8640,8), PrepareFile PrepareAuto 261120", "JPEG 4320x4 536:jQDyQ/8EQp8UqYWG"),
    ("opaque PNG (8640,8), PrepareDataUri 12500", "JPEG 4320x4 738:olfOUAn9MZ/EmmHN"),
    ("opaque PNG (8640,8), PrepareDataUri 14000", "JPEG 4320x4 738:olfOUAn9MZ/EmmHN"),
    ("transparent PNG (8640,8), PrepareFile PrepareAuto 261120", "PNG 4320x4 146:17uq+rxtE+RRjkMo"),
    ("transparent PNG (8640,8), PrepareDataUri 12500", "PNG 4320x4 218:853bz53FLh6JLOXm"),
    ("transparent PNG (8640,8), PrepareDataUri 14000", "PNG 4320x4 218:853bz53FLh6JLOXm"),
    ("opaque PNG (8,8640), PrepareFile PrepareAuto 261120", "JPEG 4x4320 536:vIQZbBCL7eHAya4I"),
    ("opaque PNG (8,8640), PrepareDataUri 12500", "JPEG 4x4320 738:g1iPC+ghWdrPYRJr"),
    ("opaque PNG (8,8640), PrepareDataUri 14000", "JPEG 4x4320 738:g1iPC+ghWdrPYRJr"),
    ("transparent PNG (8,8640), PrepareFile PrepareAuto 261120", "PNG 4x4320 151:lXB5NopLxdZ7VC+t"),
    ("transparent PNG (8,8640), PrepareDataUri 12500", "PNG 4x4320 226:EbaES0Eu2xYWCK2b"),
    ("transparent PNG (8,8640), PrepareDataUri 14000", "PNG 4x4320 226:EbaES0Eu2xYWCK2b"),
    ("opaque PNG (4320,4), PrepareFile PrepareAuto 261120", "JPEG 4320x4 536:jQDyQ/8EQp8UqYWG"),
    ("opaque PNG (4320,4), PrepareDataUri 12500", "JPEG 4320x4 738:olfOUAn9MZ/EmmHN"),
    ("opaque PNG (4320,4), PrepareDataUri 14000", "JPEG 4320x4 738:olfOUAn9MZ/EmmHN"),
    ("transparent PNG (4320,4), PrepareFile PrepareAuto 261120", "PNG 4320x4 146:17uq+rxtE+RRjkMo"),
    ("transparent PNG (4320,4), PrepareDataUri 12500", "PNG 4320x4 218:853bz53FLh6JLOXm"),
    ("transparent PNG (4320,4), PrepareDataUri 14000", "PNG 4320x4 218:853bz53FLh6JLOXm"),
    ("JPEG (4320,16), PrepareFile PrepareJPEG 261120", "JPEG 4320x16 534:01unCSUAyodSREws"),
    ("JPEG (16,4320), PrepareFile PrepareJPEG 261120", "JPEG 16x4320 534:vJl5VMAya31VJllK"),
    ("JPEG (4321,16), PrepareFile PrepareJPEG 261120", "JPEG 2160x8 431:VZPBtZsQ7sGL45BV"),
    ("JPEG (16,4321), PrepareFile PrepareJPEG 261120", "JPEG 8x2160 431:B8goGrn9G4D3aUGV"),
    ("JPEG (8640,16), PrepareFile PrepareJPEG 261120", "JPEG 4320x8 534:zoumdsB28ayCJWaZ"),
    ("JPEG (16,8640), PrepareFile PrepareJPEG 261120", "JPEG 8x4320 534:VLkShpP4iyddNTAi"),
    ("JPEG (8641,16), PrepareFile PrepareJPEG 261120", "JPEG 4320x8 534:zoumdsB28ayCJWaZ"),
    ("JPEG (16,8641), PrepareFile PrepareJPEG 261120", "JPEG 8x4320 534:VLkShpP4iyddNTAi"),
    ("JPEG (17280,16), PrepareFile PrepareJPEG 261120", "JPEG 4320x4 534:3F8TZjFKacMsNsYZ"),
    ("JPEG (16,17280), PrepareFile PrepareJPEG 261120", "JPEG 4x4320 534:NL4lKePd9PcJDQpS"),
    ("JPEG (17281,16), PrepareFile PrepareJPEG 261120", "JPEG 4320x4 534:3F8TZjFKacMsNsYZ"),
    ("JPEG (16,17281), PrepareFile PrepareJPEG 261120", "JPEG 4x4320 534:NL4lKePd9PcJDQpS"),
    ("JPEG (17282,16), PrepareFile PrepareJPEG 261120", "JPEG 4320x4 534:3F8TZjFKacMsNsYZ"),
    ("JPEG (16,17282), PrepareFile PrepareJPEG 261120", "JPEG 4x4320 534:NL4lKePd9PcJDQpS"),
    ("JPEG (34561,16), PrepareFile PrepareJPEG 261120", "JPEG 4320x2 534:Z/8xVwNn27N9BkF+"),
    ("JPEG (16,34561), PrepareFile PrepareJPEG 261120", "JPEG 2x4320 534:EMIMu2mpn06ZJs2D"),
    ("JPEG (65500,16), PrepareFile PrepareJPEG 261120", "JPEG 4094x1 523:Ku9/WhsWh0Ut1ww6"),
    ("JPEG (16,65500), PrepareFile PrepareJPEG 261120", "JPEG 1x4094 523:hLq8zxeB4daHLQit"),
    ("orientation 1, PrepareFile PrepareJPEG 261120", "JPEG 64x48 651:6rbOcQp5Lekpt2S1"),
    ("orientation 1, PrepareDataUri 14000", "JPEG 64x48 890:Hk65/R1/NNa+KATw"),
    ("orientation 2, PrepareFile PrepareJPEG 261120", "JPEG 64x48 660:1dbwLSwqYgMvVrfz"),
    ("orientation 2, PrepareDataUri 14000", "JPEG 64x48 902:6oiLT31q2mESAwGi"),
    ("orientation 3, PrepareFile PrepareJPEG 261120", "JPEG 64x48 651:dzx9vlH2OcUufM+C"),
    ("orientation 3, PrepareDataUri 14000", "JPEG 64x48 890:CcmvuBwCAcSKDDTk"),
    ("orientation 4, PrepareFile PrepareJPEG 261120", "JPEG 64x48 660:swAIDFGW+9MyB6WC"),
    ("orientation 4, PrepareDataUri 14000", "JPEG 64x48 902:1enQede5wmUV1ExA"),
    ("orientation 5, PrepareFile PrepareJPEG 261120", "JPEG 48x64 662:vVqCgmcP8VVWSQ7Y"),
    ("orientation 5, PrepareDataUri 14000", "JPEG 48x64 906:1Ng1QHGt0zW0TBAA"),
    ("orientation 6, PrepareFile PrepareJPEG 261120", "JPEG 48x64 661:oSety5lh1c5rKpwI"),
    ("orientation 6, PrepareDataUri 14000", "JPEG 48x64 906:J+/cWLWnfr1O5vtZ"),
    ("orientation 7, PrepareFile PrepareJPEG 261120", "JPEG 48x64 657:YTbEGaOQp8I1W7/4"),
    ("orientation 7, PrepareDataUri 14000", "JPEG 48x64 898:UGtaRcwf0KUCLsWr"),
    ("orientation 8, PrepareFile PrepareJPEG 261120", "JPEG 48x64 667:fdYHZJOYWr/jmV9/"),
    ("orientation 8, PrepareDataUri 14000", "JPEG 48x64 914:erKeVkEepfwhp6Ja"),
    ("Display P3 JPEG, PrepareFile PrepareJPEG 261120", "JPEG 64x48 1111:4ihLoCNWztNtb6UD"),
    ("Display P3 JPEG, PrepareFile PreparePNG 261120", "PNG 64x48 3716:JdkHJ4nSeregqLnW"),
    ("Display P3 JPEG, PrepareDataUri 14000", "JPEG 64x48 1506:ulDjDS8/cQkaZqPk"),
    ("Display P3 JPEG, PrepareFile PrepareJPEG 4799", "JPEG 64x48 613:pBHFKb0fWU1P3/Rf"),
    ("Display P3 JPEG, PrepareFile PrepareJPEG 4800", "JPEG 64x48 1111:4ihLoCNWztNtb6UD"),
    ("Display P3 JPEG, PrepareDataUri 6399", "JPEG 64x48 842:y7WHS53ylQGiyKTu"),
    ("Display P3 JPEG, PrepareDataUri 6400", "JPEG 64x48 1506:ulDjDS8/cQkaZqPk"),
    ("Display P3 PNG, PrepareFile PrepareAuto 261120", "PNG 64x48 482:yfkfvxjDV5n/10a7"),
    ("Display P3 PNG, PrepareDataUri 14000", "PNG 64x48 666:qnhElntxArvsYHFo"),
    ("basi0g01.png", "ZhmF6D+UpWlRDe1D JPEG 32x32 881:mnJv5/eD/VM/lI5q"),
    ("basi0g02.png", "FmvWg3exGbXpPnPv JPEG 32x32 632:3f5Th78fm5Jkbdik"),
    ("basi0g04.png", "sFpLyOcHnIqg5JEI JPEG 32x32 459:7Igm1E1BgsrSV8Yz"),
    ("basi0g08.png", "mC+qJ36D9zyhW0ke JPEG 32x32 431:S5n5Ql5Mxjpf77BR"),
    ("basi0g16.png", "X0LfT9UNvqMZvZpM JPEG 32x32 504:ARahVZWytKgkjxJv"),
    ("basi2c08.png", "I6U8Z07FDVpeucP2 JPEG 32x32 558:5QGa5IIPRlDZLQBB"),
    ("basi2c16.png", "fEtz6CnwJ5NUm0SA JPEG 32x32 543:EVd8vbnJUCCVPNuJ"),
    ("basi3p01.png", "YUmW/rWX9iuRNhSl JPEG 32x32 671:GggRE2guANGKbnzA"),
    ("basi3p02.png", "o4NJd5GUjYt66PkV JPEG 32x32 938:EbOuXBHZmlCGQanM"),
    ("basi3p04.png", "p6vCEs8aRMhd83d3 JPEG 32x32 747:qBMPeUdNiRt70zWV"),
    ("basi3p08.png", "scMwLs6uZzjDbtr6 JPEG 32x32 724:AJMaRMFjXe25Y3Y4"),
    ("basi4a08.png", "5+FopAxThZVWhoE3 PNG 32x32 pixels:drlKcdPBg6Niws9q"),
    ("basi4a16.png", "8nfre+ppPyzorVVv PNG 32x32 pixels:6W8GMfOExFQoKBGT"),
    ("basi6a08.png", "bIi6lDIFHqY6DnXm PNG 32x32 pixels:LraiyzFm6cGIrdNx"),
    ("basi6a16.png", "Su5c1QNm6nq1W3or PNG 32x32 pixels:9pEtA0gE3GsAmv6g"),
    ("basn0g01.png", "ZhmF6D+UpWlRDe1D JPEG 32x32 881:mnJv5/eD/VM/lI5q"),
    ("basn0g02.png", "FmvWg3exGbXpPnPv JPEG 32x32 632:3f5Th78fm5Jkbdik"),
    ("basn0g04.png", "sFpLyOcHnIqg5JEI JPEG 32x32 459:7Igm1E1BgsrSV8Yz"),
    ("basn0g08.png", "mC+qJ36D9zyhW0ke JPEG 32x32 431:S5n5Ql5Mxjpf77BR"),
    ("basn0g16.png", "X0LfT9UNvqMZvZpM JPEG 32x32 504:ARahVZWytKgkjxJv"),
    ("basn2c08.png", "I6U8Z07FDVpeucP2 JPEG 32x32 558:5QGa5IIPRlDZLQBB"),
    ("basn2c16.png", "fEtz6CnwJ5NUm0SA JPEG 32x32 543:EVd8vbnJUCCVPNuJ"),
    ("basn3p01.png", "YUmW/rWX9iuRNhSl JPEG 32x32 671:GggRE2guANGKbnzA"),
    ("basn3p02.png", "o4NJd5GUjYt66PkV JPEG 32x32 938:EbOuXBHZmlCGQanM"),
    ("basn3p04.png", "p6vCEs8aRMhd83d3 JPEG 32x32 747:qBMPeUdNiRt70zWV"),
    ("basn3p08.png", "scMwLs6uZzjDbtr6 JPEG 32x32 724:AJMaRMFjXe25Y3Y4"),
    ("basn4a08.png", "5+FopAxThZVWhoE3 PNG 32x32 pixels:drlKcdPBg6Niws9q"),
    ("basn4a16.png", "8nfre+ppPyzorVVv PNG 32x32 pixels:6W8GMfOExFQoKBGT"),
    ("basn6a08.png", "bIi6lDIFHqY6DnXm PNG 32x32 pixels:LraiyzFm6cGIrdNx"),
    ("basn6a16.png", "Su5c1QNm6nq1W3or PNG 32x32 pixels:9pEtA0gE3GsAmv6g"),
    ("bgai4a08.png", "5+FopAxThZVWhoE3 PNG 32x32 pixels:drlKcdPBg6Niws9q"),
    ("bgai4a16.png", "8nfre+ppPyzorVVv PNG 32x32 pixels:6W8GMfOExFQoKBGT"),
    ("bgan6a08.png", "bIi6lDIFHqY6DnXm PNG 32x32 pixels:LraiyzFm6cGIrdNx"),
    ("bgan6a16.png", "Su5c1QNm6nq1W3or PNG 32x32 pixels:9pEtA0gE3GsAmv6g"),
    ("bgbn4a08.png", "5+FopAxThZVWhoE3 PNG 32x32 pixels:drlKcdPBg6Niws9q"),
    ("bggn4a16.png", "8nfre+ppPyzorVVv PNG 32x32 pixels:6W8GMfOExFQoKBGT"),
    ("bgwn6a08.png", "bIi6lDIFHqY6DnXm PNG 32x32 pixels:LraiyzFm6cGIrdNx"),
    ("bgyn6a16.png", "Su5c1QNm6nq1W3or PNG 32x32 pixels:9pEtA0gE3GsAmv6g"),
    ("ccwn2c08.png", "vEIvqfEcAxWuBZNU JPEG 32x32 1019:q9u5/TBYPepzgBny"),
    ("ccwn3p08.png", "9c4wyRTFcRxcqaL1 JPEG 32x32 1048:kYjdHmGuqQY2fMMb"),
    ("cdfn2c08.png", "gV+1nKqrXvXHiLxx JPEG 8x32 612:RnZdy/ipludD/26A"),
    ("cdhn2c08.png", "OI+KRyPeqUYU8+68 JPEG 32x8 616:RaXksxirbYkIafpg"),
    ("cdsn2c08.png", "i1/FMU0iCrdfbvkC JPEG 8x8 464:01NLngD4qJ+ZhctV"),
    ("cdun2c08.png", "naZ4VZ+D6QCainvL JPEG 32x32 1125:FWVYeBlg4fNr9UDa"),
    ("ch1n3p04.png", "p6vCEs8aRMhd83d3 JPEG 32x32 747:qBMPeUdNiRt70zWV"),
    ("ch2n3p08.png", "scMwLs6uZzjDbtr6 JPEG 32x32 724:AJMaRMFjXe25Y3Y4"),
    ("cm0n0g04.png", "jJb3MIHt0So6mzKV JPEG 32x32 935:NFwbEZfn/y2nmVT5"),
    ("cm7n0g04.png", "jJb3MIHt0So6mzKV JPEG 32x32 935:NFwbEZfn/y2nmVT5"),
    ("cm9n0g04.png", "jJb3MIHt0So6mzKV JPEG 32x32 935:NFwbEZfn/y2nmVT5"),
    ("cs3n2c16.png", "z/GlvCb88JzG/2VP JPEG 32x32 458:kR3aoj9UiDjVQNac"),
    ("cs3n3p08.png", "B6B/x986kQZoKNYt JPEG 32x32 512:nllpZzvzjxGlzAv6"),
    ("cs5n2c08.png", "gAIQ+8jUBaOYRCEL JPEG 32x32 485:5W3/uxWSogoFf6HB"),
    ("cs5n3p08.png", "gAIQ+8jUBaOYRCEL JPEG 32x32 485:5W3/uxWSogoFf6HB"),
    ("cs8n2c08.png", "z/GlvCb88JzG/2VP JPEG 32x32 458:kR3aoj9UiDjVQNac"),
    ("cs8n3p08.png", "z/GlvCb88JzG/2VP JPEG 32x32 458:kR3aoj9UiDjVQNac"),
    ("ct0n0g04.png", "jJb3MIHt0So6mzKV JPEG 32x32 935:NFwbEZfn/y2nmVT5"),
    ("ct1n0g04.png", "jJb3MIHt0So6mzKV JPEG 32x32 935:NFwbEZfn/y2nmVT5"),
    ("cten0g04.png", "Mq/uxnPkKjzLvLTU JPEG 32x32 649:mFMtQlsFp/e2Qk/1"),
    ("ctfn0g04.png", "H1KqK7w/h0gP6Wc0 JPEG 32x32 632:/uUcDvfKf7dCfWDb"),
    ("ctgn0g04.png", "gYNqO+kJRotydMHK JPEG 32x32 674:+5n/HGwWfP7eJeLP"),
    ("cthn0g04.png", "lIcu7xVhY+yw8OeT JPEG 32x32 630:dNGXoigUkwW9boim"),
    ("ctjn0g04.png", "pr+V98+rHPdt8iP1 JPEG 32x32 623:qBfE6BOKaptHUXS7"),
    ("ctzn0g04.png", "jJb3MIHt0So6mzKV JPEG 32x32 935:NFwbEZfn/y2nmVT5"),
    ("exif2c08.png", "Kdk4xecYZnoYUfeY JPEG 32x32 1038:jTQqhGVo4S42H4AM"),
    ("f00n0g08.png", "LrFwLJGAtnc15cEP JPEG 32x32 630:COaeEPbW7U2VK/3m"),
    ("f00n2c08.png", "MBj8vvkwJ5ywF97f JPEG 32x32 922:RIvmVCvZ+p5JbPEh"),
    ("f01n0g08.png", "hoyfvYcxvmX9EBTo JPEG 32x32 588:HyTMIeZ8BYbMSZyV"),
    ("f01n2c08.png", "cxs314nbgBJLh4Ye JPEG 32x32 865:nKGmG+Irfbs3ueF3"),
    ("f02n0g08.png", "0tsd3bg1R09Rf5Z4 JPEG 32x32 631:6g/PCxDGGBImgcwl"),
    ("f02n2c08.png", "w9MvgOD5X6sRU16p JPEG 32x32 916:cXWLGdOpzXtnT+cb"),
    ("f03n0g08.png", "F1ZAgzcdgxaQNl9N JPEG 32x32 627:2AsYB4pE8uMrlzXw"),
    ("f03n2c08.png", "fg0CTr/ESBx+Nc+2 JPEG 32x32 914:8aFrnDoBQvrgLPOU"),
    ("f04n0g08.png", "bjuPQt0YdBNYAFUs JPEG 32x32 612:1sorxTMlj3dWccKS"),
    ("f04n2c08.png", "wT7rVRqyWw7YQewd JPEG 32x32 878:4LoPsOk5wwDhsORF"),
    ("f99n0g04.png", "+R7XIBi58XIsz6vt JPEG 32x32 792:+NWP6XtipmhehdMr"),
    ("g03n0g16.png", "dPm4LBZASZCarHzd JPEG 32x32 630:8kpEU860mmOK0FsK"),
    ("g03n2c08.png", "oAq1KaQF1z7hvqoQ JPEG 32x32 794:x5cIadQNoJk/I37E"),
    ("g03n3p04.png", "i+mZsXBXlmuPQMCv JPEG 32x32 751:eV0TuA6UDJBhNdtf"),
    ("g04n0g16.png", "+qf5tBlOfAvp/ApT JPEG 32x32 638:GzhoMjNZ0M4gPXha"),
    ("g04n2c08.png", "RNwfPaHAkU1Yy2SS JPEG 32x32 789:xV4sgV6bNlKjNyrF"),
    ("g04n3p04.png", "2nKhO+i2EBJLyfm1 JPEG 32x32 761:cVCoDrtI91JwB9tX"),
    ("g05n0g16.png", "lZMl1VeHg70SUvmx JPEG 32x32 623:ILS/iSOfxtp0E48z"),
    ("g05n2c08.png", "u3kGIpJ709fNxsmX JPEG 32x32 775:huJ/jXnr7G++0S8l"),
    ("g05n3p04.png", "C3pDbCIZmGsIgTf8 JPEG 32x32 746:t3H8jRRNAKFqezmU"),
    ("g07n0g16.png", "86t+F+jhY5nqvryJ JPEG 32x32 617:g0CxTlpo+axY33dr"),
    ("g07n2c08.png", "X02tjYifKJMkExOV JPEG 32x32 776:3CK/C8yVvHkjgYkF"),
    ("g07n3p04.png", "5son04j4+WCKOXUS JPEG 32x32 754:0piO0P/iWuhN5L+G"),
    ("g10n0g16.png", "4I6UaogvMFXS3yjA JPEG 32x32 614:pFf4LhLZw6ajfFuw"),
    ("g10n2c08.png", "pPPbPwphn+NpR7I1 JPEG 32x32 739:zLI16kzmjtqUzxXZ"),
    ("g10n3p04.png", "WQegZcWVjNi+YW7r JPEG 32x32 728:Nj93IRfVizPhtRat"),
    ("g25n0g16.png", "/Tg9vs6Yx/5740p/ JPEG 32x32 577:NlWAfZ9CzpAEn1wY"),
    ("g25n2c08.png", "JGaSzYh8bQ2bF6Xw JPEG 32x32 712:y/vMRtYoenAQOVXt"),
    ("g25n3p04.png", "yUcEGDiKuuX7zQ9G JPEG 32x32 718:HzWELUSxZHn1p/xm"),
    ("oi1n0g16.png", "X0LfT9UNvqMZvZpM JPEG 32x32 504:ARahVZWytKgkjxJv"),
    ("oi1n2c16.png", "fEtz6CnwJ5NUm0SA JPEG 32x32 543:EVd8vbnJUCCVPNuJ"),
    ("oi2n0g16.png", "X0LfT9UNvqMZvZpM JPEG 32x32 504:ARahVZWytKgkjxJv"),
    ("oi2n2c16.png", "fEtz6CnwJ5NUm0SA JPEG 32x32 543:EVd8vbnJUCCVPNuJ"),
    ("oi4n0g16.png", "X0LfT9UNvqMZvZpM JPEG 32x32 504:ARahVZWytKgkjxJv"),
    ("oi4n2c16.png", "fEtz6CnwJ5NUm0SA JPEG 32x32 543:EVd8vbnJUCCVPNuJ"),
    ("oi9n0g16.png", "X0LfT9UNvqMZvZpM JPEG 32x32 504:ARahVZWytKgkjxJv"),
    ("oi9n2c16.png", "fEtz6CnwJ5NUm0SA JPEG 32x32 543:EVd8vbnJUCCVPNuJ"),
    ("pp0n2c16.png", "fEtz6CnwJ5NUm0SA JPEG 32x32 543:EVd8vbnJUCCVPNuJ"),
    ("pp0n6a08.png", "rQ51jE3A8rTkxqww PNG 32x32 pixels:Gs8+Lvo40RfpsdkX"),
    ("ps1n0g08.png", "mC+qJ36D9zyhW0ke JPEG 32x32 431:S5n5Ql5Mxjpf77BR"),
    ("ps1n2c16.png", "fEtz6CnwJ5NUm0SA JPEG 32x32 543:EVd8vbnJUCCVPNuJ"),
    ("ps2n0g08.png", "mC+qJ36D9zyhW0ke JPEG 32x32 431:S5n5Ql5Mxjpf77BR"),
    ("ps2n2c16.png", "fEtz6CnwJ5NUm0SA JPEG 32x32 543:EVd8vbnJUCCVPNuJ"),
    ("s01i3p01.png", "t9GzoRBMyGsc6jEH JPEG 1x1 336:GF8Igos7OCaiOCFh"),
    ("s01n3p01.png", "t9GzoRBMyGsc6jEH JPEG 1x1 336:GF8Igos7OCaiOCFh"),
    ("s02i3p01.png", "CCdPy/FkNO97qNvS JPEG 2x2 336:fmaH6TRs2rcFEyie"),
    ("s02n3p01.png", "CCdPy/FkNO97qNvS JPEG 2x2 336:fmaH6TRs2rcFEyie"),
    ("s03i3p01.png", "luEPDgSjKXEi0gHJ JPEG 3x3 356:JLmyl1nLJCnSgKvN"),
    ("s03n3p01.png", "luEPDgSjKXEi0gHJ JPEG 3x3 356:JLmyl1nLJCnSgKvN"),
    ("s04i3p01.png", "gaoM9xuZ8heFEwmY JPEG 4x4 400:ekxV6Oolbh805q06"),
    ("s04n3p01.png", "gaoM9xuZ8heFEwmY JPEG 4x4 400:ekxV6Oolbh805q06"),
    ("s05i3p02.png", "Rcin0g7jlXgDeLTF JPEG 5x5 447:WTaf4ykbMQchJR2e"),
    ("s05n3p02.png", "Rcin0g7jlXgDeLTF JPEG 5x5 447:WTaf4ykbMQchJR2e"),
    ("s06i3p02.png", "sv3HYyVfcbcfAl64 JPEG 6x6 448:Ew5nwaGK1RgCie8B"),
    ("s06n3p02.png", "sv3HYyVfcbcfAl64 JPEG 6x6 448:Ew5nwaGK1RgCie8B"),
    ("s07i3p02.png", "cYzPgBmupldljtrh JPEG 7x7 469:Qz3J0861Hg8HMk3T"),
    ("s07n3p02.png", "cYzPgBmupldljtrh JPEG 7x7 469:Qz3J0861Hg8HMk3T"),
    ("s08i3p02.png", "CedWv0j6UOsv+J/f JPEG 8x8 434:RuH3HLdx2r8hLLLa"),
    ("s08n3p02.png", "CedWv0j6UOsv+J/f JPEG 8x8 434:RuH3HLdx2r8hLLLa"),
    ("s09i3p02.png", "bsIHTjbeeRWr+XmQ JPEG 9x9 467:f1/y+ImCMGKBP1PD"),
    ("s09n3p02.png", "bsIHTjbeeRWr+XmQ JPEG 9x9 467:f1/y+ImCMGKBP1PD"),
    ("s32i3p04.png", "q90TKBI3kvS6isxm JPEG 32x32 1015:Lbt6BPiwdWKktrvP"),
    ("s32n3p04.png", "q90TKBI3kvS6isxm JPEG 32x32 1015:Lbt6BPiwdWKktrvP"),
    ("s33i3p04.png", "igwd4Hw363dERnh/ JPEG 33x33 1177:hU4H9M5KPYg2MElx"),
    ("s33n3p04.png", "igwd4Hw363dERnh/ JPEG 33x33 1177:hU4H9M5KPYg2MElx"),
    ("s34i3p04.png", "acRZaZgrOmWJ/cqY JPEG 34x34 1190:CRSWROUeQZet26KM"),
    ("s34n3p04.png", "acRZaZgrOmWJ/cqY JPEG 34x34 1190:CRSWROUeQZet26KM"),
    ("s35i3p04.png", "BS2+WAEG7TOo0v2k JPEG 35x35 1386:R+3p69ACaYtflzNo"),
    ("s35n3p04.png", "BS2+WAEG7TOo0v2k JPEG 35x35 1386:R+3p69ACaYtflzNo"),
    ("s36i3p04.png", "6HIFoX4VMcwu2cQw JPEG 36x36 1429:jlZH8s9kHBXlVWIP"),
    ("s36n3p04.png", "6HIFoX4VMcwu2cQw JPEG 36x36 1429:jlZH8s9kHBXlVWIP"),
    ("s37i3p04.png", "/I6YPHKPUdY+Zw9W JPEG 37x37 1361:2b9+aBNqcPLCBIZ0"),
    ("s37n3p04.png", "/I6YPHKPUdY+Zw9W JPEG 37x37 1361:2b9+aBNqcPLCBIZ0"),
    ("s38i3p04.png", "WsdLOz/VWs9g3HOf JPEG 38x38 1407:qqSnQr1NMJ+6Z1bT"),
    ("s38n3p04.png", "WsdLOz/VWs9g3HOf JPEG 38x38 1407:qqSnQr1NMJ+6Z1bT"),
    ("s39i3p04.png", "WU3v3iG29GI3adaL JPEG 39x39 1400:Et6wPrDqoJKCU9wX"),
    ("s39n3p04.png", "WU3v3iG29GI3adaL JPEG 39x39 1400:Et6wPrDqoJKCU9wX"),
    ("s40i3p04.png", "Sy2QQUpwsKfwf6F+ JPEG 40x40 1296:SRghDSItY0XWwtkb"),
    ("s40n3p04.png", "Sy2QQUpwsKfwf6F+ JPEG 40x40 1296:SRghDSItY0XWwtkb"),
    ("tbbn0g04.png", "hbkWkkcwFloqlmXQ PNG 32x32 pixels:HDbp1G/kRYL5S+Tb"),
    ("tbbn2c16.png", "mI7s8mhnpJVpLbXm PNG 32x32 pixels:BT650ot6yFw2ObUW"),
    ("tbbn3p08.png", "JYEDg6F3k24ILr2g PNG 32x32 pixels:REQD5EGST80DbIW6"),
    ("tbgn2c16.png", "mI7s8mhnpJVpLbXm PNG 32x32 pixels:BT650ot6yFw2ObUW"),
    ("tbgn3p08.png", "JYEDg6F3k24ILr2g PNG 32x32 pixels:REQD5EGST80DbIW6"),
    ("tbrn2c08.png", "mI7s8mhnpJVpLbXm PNG 32x32 pixels:BT650ot6yFw2ObUW"),
    ("tbwn0g16.png", "ulnOlWcqNPE8ei3k PNG 32x32 pixels:mxO88wGD3sbTDw2a"),
    ("tbwn3p08.png", "JYEDg6F3k24ILr2g PNG 32x32 pixels:REQD5EGST80DbIW6"),
    ("tbyn3p08.png", "JYEDg6F3k24ILr2g PNG 32x32 pixels:REQD5EGST80DbIW6"),
    ("tm3n3p02.png", "Oz9ovQ2PmLbm9NVZ PNG 32x32 pixels:nQiSjG2f792tyX8q"),
    ("tp0n0g08.png", "aTC/MjtfBFtpd/mc JPEG 32x32 906:asmiRBxIQHqlsPZP"),
    ("tp0n2c08.png", "E0IeHBaa+useEXDt JPEG 32x32 1162:ZdOnhzpIrDGTH9Kv"),
    ("tp0n3p08.png", "/P08avf8/D87zKL+ JPEG 32x32 1164:vG++31AwyeC86UfP"),
    ("tp1n3p08.png", "JYEDg6F3k24ILr2g PNG 32x32 pixels:REQD5EGST80DbIW6"),
    ("xc1n0g08.png", "FRefused \"Invalid IHDR data\" refused: Invalid IHDR data"),
    ("xc9n2c08.png", "FRefused \"Invalid IHDR data\" refused: Invalid IHDR data"),
    ("xcrn0g04.png", "FUnknownFormat \"unsupported image format\" refused: unsupported image format"),
    ("xcsn0g01.png", "FRefused \"IDAT: CRC error\" refused: IDAT: CRC error"),
    ("xd0n2c08.png", "FRefused \"Invalid IHDR data\" refused: Invalid IHDR data"),
    ("xd3n2c08.png", "FRefused \"Invalid IHDR data\" refused: Invalid IHDR data"),
    ("xd9n2c08.png", "FRefused \"Invalid IHDR data\" refused: Invalid IHDR data"),
    ("xdtn0g01.png", "FRefused \"IEND: out of place\" refused: IEND: out of place"),
    ("xhdn0g08.png", "FRefused \"IHDR: CRC error\" refused: IHDR: CRC error"),
    ("xlfn0g04.png", "FUnknownFormat \"unsupported image format\" refused: unsupported image format"),
    ("xs1n0g01.png", "FUnknownFormat \"unsupported image format\" refused: unsupported image format"),
    ("xs2n0g01.png", "FUnknownFormat \"unsupported image format\" refused: unsupported image format"),
    ("xs4n0g01.png", "FUnknownFormat \"unsupported image format\" refused: unsupported image format"),
    ("xs7n0g01.png", "FUnknownFormat \"unsupported image format\" refused: unsupported image format"),
    ("z00n2c08.png", "qd/2CF/oHuo3EAaB JPEG 32x32 543:nMRkHQmmLYRbXXPJ"),
    ("z03n2c08.png", "qd/2CF/oHuo3EAaB JPEG 32x32 543:nMRkHQmmLYRbXXPJ"),
    ("z06n2c08.png", "qd/2CF/oHuo3EAaB JPEG 32x32 543:nMRkHQmmLYRbXXPJ"),
    ("z09n2c08.png", "qd/2CF/oHuo3EAaB JPEG 32x32 543:nMRkHQmmLYRbXXPJ"),
    ("Rec709 RGB PNG", "iKCg+eWI6VoCxLdP JPEG 64x48 757:cJYHsUoMDkv0c+Ae"),
    ("Display P3 RGBA PNG", "0vJw2ERM7Cp73uuz PNG 64x48 pixels:lWGvdY2lHD5vENYk"),
    ("sGrey grey PNG", "iW0iWIM48GIF2LZY JPEG 64x48 536:YBQD+HCeHgV+exLC"),
    ("Rec709 grey PNG", "iW0iWIM48GIF2LZY JPEG 64x48 536:YBQD+HCeHgV+exLC"),
    ("sGrey RGB PNG", "0VBs0y+ZEXj9Cu0s JPEG 64x48 651:puIe6ndUwl7Tgus1")
  ]

picture :: B.ByteString -> Maybe (String, DynamicImage)
picture bytes = do
  encoded <- if "data:image/" `B.isPrefixOf` bytes then either (const Nothing) Just $ B64.decode $ B.drop 8 $ snd $ B.breakSubstring ";base64," bytes else Just bytes
  img <- either (const Nothing) Just $ decodeImage encoded
  pure (if "\x89PNG" `B.isPrefixOf` encoded then "PNG" else "JPEG", img)

masterPrepared :: B.ByteString -> Bool -> PrepareOutput -> IO (Either String B.ByteString)
masterPrepared input square output = runExceptT $ do
  (decoded, decodedProfile) <- ExceptT $ decodeResizable input
  let img = if square then cropToSquare decoded else decoded
  fmap LB.toStrict $ ExceptT $ case output of
    PrepareDataUri maxSize -> resizeImageDataUri (fromIntegral maxSize) img decodedProfile
    PrepareFile format maxSize -> resizeImage (masterFormat format img) (fromIntegral maxSize) img decodedProfile
  where
    masterFormat PrepareAuto = imageFormat
    masterFormat PrepareJPEG = const IFJpeg
    masterFormat PreparePNG = const IFPng
