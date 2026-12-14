{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

module MediaSandboxTests where

import Codec.Picture (DynamicImage (..), Image (..), Pixel8, PixelCMYK8 (..), PixelRGB8 (..), PixelRGBA8 (..), convertRGBA8, dynamicMap, generateImage, pixelMap)
import Codec.Picture.Bitmap (encodeBitmap)
import Codec.Picture.Gif (GifDelay, GifLooping (..), decodeGif, decodeGifImages, encodeGifImage, encodeGifImages)
import Codec.Picture.JPEGTurbo (encodeRGB)
import Codec.Picture.Jpg (decodeJpeg, encodeDirectJpegAtQualityWithMetadata)
import Codec.Picture.Png (decodePng, encodePng)
import Codec.Picture.Tiff (encodeTiff)
import Control.Concurrent (forkIO, getNumCapabilities, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Monad (forM, forM_, replicateM, replicateM_, void, when)
import Data.Bits (complement, shiftR)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Unsafe as BU
import Data.Either (isLeft, isRight)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf, isSuffixOf, sort)
import qualified Data.Vector.Storable as V
import qualified Data.Vector.Storable.Mutable as VM
import Data.Word (Word64, Word8)
import Foreign (castPtr, copyBytes)
import GHC.Float (castFloatToWord32)
import Simplex.Chat.Image (ImageFormat (..), decodeResizable, imageFormat, resizeImage, resizeImageDataUri)
import Simplex.Chat.MediaSandbox
import System.Directory (listDirectory)
import System.FilePath ((</>))
import System.Info (arch, os)
import Test.Hspec

mediaSandboxTests :: Spec
mediaSandboxTests = do
  describe "readers" $ do
    it "should decode JPEG, PNG, GIF, BMP and TIFF as JuicyPixels does" testSameAsJuicyPixels
    it "should decode or refuse every test image of mozjpeg, libspng and libtiff" testLibraryImages
    it "should decode JPEG at the scale of the box, 1/8 to 1" testJpegScales
    it "should decode what was received of a cut-off JPEG and PNG" testCutOff
    it "should refuse malformed JPEG, PNG, TIFF, BMP, GIF and WebP pictures" testMalformed
    it "should report camera RAW, BigTIFF and HEIC as unsupported" testUnsupported
    it "should read the EXIF orientation of JPEG, TIFF and WebP" testOrientations
    it "should show CMYK JPEGs inverted, with and without Adobe's marker" testCmyk
    it "should convert the colours of other ICC profiles to sRGB or Display P3" testOtherProfiles
    it "should read TIFF floating-point samples as 8 bits" testTiffFloats
    it "should refuse a progressive JPEG of more than 500 scans" testScanLimit
  describe "host" $ do
    it "should refuse a decode over the memory limit, the deadline or the pixel limit" testLimits
    it "should refuse a module trap, an access out of bounds after a message and a recursion past the call depth limit" testTraps
    it "should refuse invalid outputs of the module" testModuleOutputChecks
    it "should stop an endless loop and a recursion at the deadline" testNeverEnding
    it "should stop concurrent calls each at its own deadline" testDeadlinesOfConcurrentCalls
    it "should run four calls at once, and a waiting call with its whole deadline" testWaitingCalls
    it "should run two prepares at once, and display calls beside them" testDisplayBesidePrepares
    it "should stop a call at the deadline when the read callback returns" testDeadlineInReadCallback
    it "should stop the growth of memory at the deadline" testGrowthDeadline
    it "should refuse calls without a deadline" testCallsWithoutDeadline
    it "should fail calls while another handler replaces a signal handler of the host" testReplacedHandlers
    it "should decode and trap in concurrent calls" testConcurrent
  describe "frames" $ do
    it "should write a JPEG, PNG, BMP, TIFF or WebP still as the decoded picture, premultiplied" testStillFrames
    it "should write the frames of a GIF animation as JuicyPixels decodes them" testGifFrames
    it "should write frames in the EXIF orientation with their colour profile" testOrientedFrames
  describe "prepare" $ do
    it "should prepare pictures to send with master's bytes" testPrepareAsMaster
    it "should prepare pictures fitted within a box, oriented and cropped to a square" testPrepareFitted
    it "should read pictures through a reader as from bytes" testReaderSameAsBytes
    it "should fail without a refusal when a read fails" testReaderFailures
  describe "bitmap file header" $
    it "should write the file header of a DIB with a core, info or V5 header, with and without a colour table" testBmpFileHeader

jpegDir :: FilePath
jpegDir = "cbits/media-sandbox/mozjpeg/testimages"

pngDir :: FilePath
pngDir = "cbits/media-sandbox/libspng/tests/images"

tiffDir :: FilePath
tiffDir = "cbits/media-sandbox/libtiff/test/images"

testSameAsJuicyPixels :: IO ()
testSameAsJuicyPixels = do
  let grey = generateImage (\x y -> fromIntegral (x * 3 + y * 5)) 37 23 :: Image Pixel8
      rgba = gradient (37, 23)
      rgb = pixelMap (\(PixelRGBA8 r g b _) -> PixelRGB8 r g b) rgba
      jpeg = BL.toStrict $ encodeDirectJpegAtQualityWithMetadata 90 mempty grey
  Right (ImageY8 expected) <- pure $ decodeJpeg jpeg
  Right (ImageY8 actual, _) <- sandboxed wholeBox jpeg
  (imageWidth actual, imageHeight actual) `shouldBe` (37, 23)
  V.and (V.zipWith (\a b -> abs (fromIntegral a - fromIntegral b :: Int) <= 3) (imageData actual) (imageData expected)) `shouldBe` True
  forM_
    [ ("PNG", BL.toStrict $ encodePng rgba, ImageRGBA8 rgba),
      ("BMP", BL.toStrict $ encodeBitmap rgb, ImageRGB8 rgb),
      ("TIFF", BL.toStrict $ encodeTiff rgb, ImageRGB8 rgb)
    ]
    \(name, input, image) -> (name,) . fmap (rgba8 . fst) <$> sandboxed wholeBox input `shouldReturn` (name, Right (rgba8 image))
  let gif = BL.toStrict $ encodeGifImage grey
  Right decodedGif <- pure $ decodeGif gif
  fmap (rgba8 . fst) <$> sandboxed wholeBox gif `shouldReturn` Right (rgba8 decodedGif)

testLibraryImages :: IO ()
testLibraryImages = do
  files <- concat <$> sequence [testFiles jpegDir ".jpg", testFiles pngDir ".png", testFiles tiffDir ".tiff", testFiles tiffDir ".tif"]
  length files `shouldSatisfy` (> 100)
  forM_ files \file -> do
    result <- sandboxed wholeBox =<< B.readFile file
    case result of
      Right _ -> pure ()
      Left e -> (file, sandboxFailure e) `shouldBe` (file, False)

testJpegScales :: IO ()
testJpegScales = forM_ [(37, 23), (1001, 999), (65500, 1)] \(w, h) -> do
  jpeg <- encodeRGB 100 Nothing (generateImage (\_ _ -> PixelRGB8 200 100 50) w h)
  forM_ [1, 2, 4, 8] \eighths -> do
    let size = ((w * eighths + 7) `div` 8, (h * eighths + 7) `div` 8)
    sandboxed size jpeg >>= \case
      Right (ImageRGB8 (Image iw ih pixels), _) -> do
        (iw, ih) `shouldBe` size
        and (zipWith closeEnough (V.toList pixels) (cycle [200, 100, 50])) `shouldBe` True
      _ -> expectationFailure "not decoded as RGB"
  where
    closeEnough a b = abs (fromIntegral a - b :: Int) <= 2

testCutOff :: IO ()
testCutOff = do
  let jpeg = BL.toStrict $ encodeDirectJpegAtQualityWithMetadata 90 mempty $ photo (64, 64)
      png = BL.toStrict $ encodePng $ gradient (16, 16)
      decode = fmap (fmap (samples . fst)) . sandboxed wholeBox
      row (_, w, _, v) y = V.slice (y * w * 3) (w * 3) v
      headerEnd = scanStart jpeg
  full <- decode jpeg >>= either (fail . show) pure
  decode (B.take 2 jpeg) `shouldReturn` Left (FRefused "no image in JPEG")
  decode (B.take (B.length jpeg - 1) jpeg) `shouldReturn` Right full
  received <- decode (B.take (headerEnd + (B.length jpeg - headerEnd) `div` 2) jpeg) >>= either (fail . show) pure
  map (row received) [0 .. 7] `shouldBe` map (row full) [0 .. 7]
  row received 63 `shouldBe` V.replicate (64 * 3) 128
  fullPng <- decode png >>= either (fail . show) pure
  forM_ [0 .. B.length png - 1] \n -> do
    cut <- decode $ B.take n png
    if n < pngPixelsEnd png then cut `shouldSatisfy` isLeft else cut `shouldBe` Right fullPng

testMalformed :: IO ()
testMalformed = do
  jpeg <- encodeRGB 100 Nothing $ photo (37, 23)
  webps <- mapM B.readFile ["cbits/media-sandbox/libwebp/examples/test.webp", "tests/fixtures/webp/animated.webp"]
  let withWidth w = jpegOfSize (w, 23) jpeg
      gif = BL.toStrict $ encodeGifImage (generateImage (\x y -> fromIntegral (x * 3 + y * 5)) 37 23 :: Image Pixel8)
      inputs = [jpeg, BL.toStrict $ encodePng $ gradient (37, 23), BL.toStrict $ encodeTiff $ photo (37, 23), BL.toStrict $ encodeBitmap $ photo (37, 23), gif] <> webps
  forM_ [B.empty, "not a JPEG", "\xFF\xD8\xFF\xD9", withWidth 0, withWidth 65501] \input ->
    void <$> sandboxed wholeBox input >>= (`shouldSatisfy` isLeft)
  void <$> sandboxed wholeBox "\xFF\xD8\xFF\xD9" `shouldReturn` Left (FRefused "no image in JPEG")
  readImageHeader defaultLimits (withWidth 65500) `shouldReturn` Right (ImageHeader JPEG 65500 23 1 1 1)
  void <$> sandboxed wholeBox "\0\0\1\0" `shouldReturn` Left FUnsupported
  forM_ inputs \input -> forM_ [0, 7 .. B.length input - 1] \i ->
    sandboxed wholeBox (flipByte i input) >>= \case
      Right _ -> pure ()
      Left e -> sandboxFailure e `shouldBe` False

testUnsupported :: IO ()
testUnsupported = do
  let tiff = BL.toStrict $ encodeTiff $ photo (37, 23)
  readImageHeader defaultLimits tiff >>= (`shouldSatisfy` isRight)
  forM_
    [ tiffWith [(256, 3, 16), (50706, 1, 0x00040101)],
      tiffWith [(254, 4, 1), (256, 3, 16), (330, 4, 64)],
      tiffWith [(256, 3, 16), (262, 3, 32803)],
      B.take 8 tiff <> "CR\2\0" <> B.drop 12 tiff,
      "II+\0\8\0\0\0" <> B.replicate 16 0,
      "\0\0\0\x18" <> "ftypheic" <> B.replicate 12 0
    ]
    \input -> readImageHeader defaultLimits input `shouldReturn` Left FUnsupported
  let pyramid = tiffWith [(256, 3, 2), (257, 3, 1), (258, 3, 8), (259, 3, 1), (262, 3, 1), (273, 4, 134), (277, 3, 1), (278, 3, 1), (279, 4, 2), (330, 4, 8)] <> "\1\2"
  readImageHeader defaultLimits pyramid `shouldReturn` Right (ImageHeader TIFF 2 1 1 1 1)

testOrientations :: IO ()
testOrientations = do
  jpeg <- encodeRGB 90 Nothing $ photo (37, 23)
  webp <- B.readFile "cbits/media-sandbox/libwebp/examples/test.webp"
  forM_ [1 .. 8] \orientation -> do
    fmap headerOrientation <$> readImageHeader defaultLimits (jpegWithExif orientation jpeg) `shouldReturn` Right orientation
    fmap headerOrientation <$> readImageHeader defaultLimits (greyTiff orientation (3, 2)) `shouldReturn` Right orientation
    fmap headerOrientation <$> readImageHeader defaultLimits (webpWithExif orientation webp) `shouldReturn` Right orientation
  fmap headerOrientation <$> readImageHeader defaultLimits jpeg `shouldReturn` Right 1
  fmap headerOrientation <$> readImageHeader defaultLimits webp `shouldReturn` Right 1
  where
    headerOrientation ImageHeader {orientation} = orientation

testCmyk :: IO ()
testCmyk = do
  let cmyk = BL.toStrict $ encodeDirectJpegAtQualityWithMetadata 100 mempty $ generateImage (\_ _ -> PixelCMYK8 255 128 0 255) 16 16
      adobe = B.take 2 cmyk <> "\xFF\xEE\0\x0E" <> "Adobe" <> "\0\x64\0\0\0\0\0" <> B.drop 2 cmyk
  forM_ [("Adobe" :: String, adobe), ("plain", cmyk)] \(name, jpeg) -> do
    frames <- either (fail . show) pure =<< openFrames (options defaultLimits wholeBox) (const Still) jpeg
    Right (pixels, _) <- readFrame frames PremultipliedRGBA (16, 16)
    closeFrames frames
    (name, near [255, 128, 0, 255] (V.take 4 pixels)) `shouldBe` (name, True)

testOtherProfiles :: IO ()
testOtherProfiles = do
  rec709 <- B.readFile "cbits/media-sandbox/compact-icc-profiles/profiles/Rec709-v4.icc"
  adobeRgb <- B.readFile "cbits/media-sandbox/compact-icc-profiles/profiles/AdobeCompat-v4.icc"
  jpeg <- encodeRGB 100 Nothing $ generateImage (\_ _ -> PixelRGB8 128 128 128) 16 16
  frames <- either (fail . show) pure =<< openFrames (options defaultLimits wholeBox) (const Still) (jpegWithIcc rec709 jpeg)
  framesProfile frames `shouldBe` CPNone
  Right (pixels, _) <- readFrame frames PremultipliedRGBA (16, 16)
  closeFrames frames
  near [140, 140, 140, 255] (V.take 4 pixels) `shouldBe` True
  wide <- either (fail . show) pure =<< openFrames (options defaultLimits wholeBox) (const Still) (jpegWithIcc adobeRgb jpeg)
  framesProfile wide `shouldBe` CPDisplayP3
  closeFrames wide

testTiffFloats :: IO ()
testTiffFloats = forM_ [(32, foldMap (le 4 . fromIntegral . castFloatToWord32) [0.25, 1.5, -1, 0.5]), (16, foldMap (le 2) [0x3400, 0x3E00, 0xBC00, 0x3800])] \(bits, samples) -> do
  let tiff = tiffWith [(256, 3, 4), (257, 3, 1), (258, 3, bits), (259, 3, 1), (262, 3, 1), (273, 4, 134), (277, 3, 1), (278, 3, 1), (279, 4, B.length samples), (339, 3, 3)] <> samples
  fmap (rgba8 . fst) <$> sandboxed wholeBox tiff `shouldReturn` Right (V.fromList $ concatMap (\v -> [v, v, v, 255]) [64, 255, 0, 128])

testScanLimit :: IO ()
testScanLimit = do
  jpeg <- encodeRGB 90 Nothing $ photo (32, 32)
  let sos = B.length $ fst $ B.breakSubstring "\xFF\xDA" jpeg
      scan = B.take (scanStart jpeg + scanLength (B.drop (scanStart jpeg) jpeg) - sos) $ B.drop sos jpeg
      scans n = B.take sos jpeg <> B.concat (replicate n scan) <> B.drop sos jpeg
  void <$> sandboxed wholeBox (scans 100) >>= (`shouldSatisfy` isRight)
  void <$> sandboxed wholeBox (scans 600) `shouldReturn` Left (FRefused "Progressive JPEG image has more than 500 scans")
  where
    scanLength s = length $ takeWhile (\i -> not (B.index s i == 0xFF && B.index s (i + 1) /= 0 && (B.index s (i + 1) < 0xD0 || B.index s (i + 1) > 0xD7))) [0 .. B.length s - 2]

near :: [Int] -> V.Vector Word8 -> Bool
near expected actual = length expected == V.length actual && and (zipWith (\e a -> abs (e - fromIntegral a) <= 4) expected (V.toList actual))

testLimits :: IO ()
testLimits = do
  let png = BL.toStrict $ encodePng $ generateImage (\x y -> PixelRGBA8 (fromIntegral x) (fromIntegral y) 0 255) 4096 4096
  void <$> sandboxedWith defaultLimits {memoryLimitMB = 16} wholeBox png `shouldReturn` Left FTooLarge
  void <$> sandboxedWith defaultLimits wholeBox png >>= (`shouldSatisfy` isRight)
  progressive <- encodeRGB 90 Nothing $ generateImage (\x y -> PixelRGB8 (fromIntegral x) (fromIntegral y) (fromIntegral $ x + y)) 3000 1500
  void <$> sandboxedWith defaultLimits {memoryLimitMB = 16} wholeBox progressive `shouldReturn` Left FTooLarge
  void <$> sandboxedWith defaultLimits wholeBox progressive >>= (`shouldSatisfy` isRight)
  void <$> sandboxedWith defaultLimits {memoryLimitMB = 1} wholeBox png `shouldReturn` Left FTooLarge
  void <$> sandboxedWith defaultLimits {timeoutMs = 1} wholeBox png `shouldReturn` Left (FRefused "deadline exceeded")
  forM_ [(0, 1), (1, 0), (2 ^ (32 :: Int), 1)] \b -> void <$> sandboxed b png `shouldReturn` Left (FRefused "invalid decode options")
  jpeg <- B.readFile $ jpegDir </> "testorig.jpg"
  void <$> decodeImage (options defaultLimits wholeBox) {maxPixels = maxBound} (jpegOfSize (37838, 37838) jpeg) `shouldReturn` Left FTooLarge
  let gif = BL.toStrict $ encodeGifImage (generateImage (\_ _ -> 0) 2 2 :: Image Pixel8)
  readImageHeader defaultLimits (B.take 6 gif <> le 2 16385 <> B.drop 8 gif) `shouldReturn` Left FTooLarge
  fmap (\(h, _, _) -> h) <$> decodeImage (options defaultLimits wholeBox) jpeg `shouldReturn` Right (ImageHeader JPEG 227 149 1 1 1)

testTraps :: IO ()
testTraps = do
  loadSandboxByte small 0 `shouldReturn` Right 0
  loadSandboxByte small maxBound `shouldReturn` Left (FRefused "sandbox trap 1")
  treeSandbox small 200 `shouldReturn` Left (FRefused "sandbox trap 10")
  let png = BL.toStrict $ encodePng (generateImage (\_ _ -> 0) 16 16 :: Image Pixel8)
  trapAfterFailures small (flipByte 32 png) `shouldReturn` Left (FRefused "sandbox trap 1")
  where
    small = defaultLimits {memoryLimitMB = 16}

testModuleOutputChecks :: IO ()
testModuleOutputChecks = do
  header [0, 1, 100, 200, 1, 1, 1] "" `shouldReturn` Right (ImageHeader JPEG 100 200 1 1 1)
  header [0, 4, 100, 200, 3, 0, 1] "" `shouldReturn` Right (ImageHeader GIF 100 200 3 0 1)
  header [0, 6, 100, 200, 1, 1, 8] "" `shouldReturn` Right (ImageHeader TIFF 100 200 1 1 8)
  header [at + 28, 0, 1, 1, 1, 1, 1] "unsupported image format\0" `shouldReturn` Left FUnsupported
  header [at + 28, 1, 1, 1, 1, 1, 1] "no image in JPEG\0" `shouldReturn` Left (FRefused "no image in JPEG")
  forM_ [[0, 0, 1, 1, 1, 1, 1], [0, 7, 1, 1, 1, 1, 1], [0, 3, 0, 1, 1, 1, 1], [0, 3, 65536, 1, 1, 1, 1], [0, 4, 1, 1, 0, 1, 1], [0, 4, 1, 1, 3, 65537, 1], [0, 1, 1, 1, 1, 1, 0], [0, 1, 1, 1, 1, 1, 9], [maxBound, 1, 1, 1, 1, 1, 1], [at + 28, 1, 1, 1, 1, 1, 1], [at + 28, 0, 1, 1, 1, 1, 1]] \fields ->
    header fields "\0" `shouldReturn` Left (FRefused "invalid sandbox output")
  forM_ [(1, 1), (1, 2), (2, 3), (3, 3), (4, 3), (5, 3), (6, 3)] \(fmt, layout) ->
    output 0 fmt (2, 3) [0, 2, 3, layout, pixels, 0, 0, 0, 0] "" `shouldReturn` Right ()
  output 0 2 (4, 6) [0, 2, 3, 2, pixels, 0, 0, 0, 0] "" `shouldReturn` Right ()
  output 0 1 (2, 3) [at + 36, 2, 3, 2, pixels, 0, 0, 0, 0] "invalid decode options\0" `shouldReturn` Left (FRefused "invalid decode options")
  forM_
    [ (0, 1, (2, 3), [0, 2, 3, 3, pixels, 0, 0, 0, 0]),
      (0, 2, (2, 3), [0, 2, 3, 1, pixels, 0, 0, 0, 0]),
      (0, 1, (2, 3), [0, 2, 3, 0, pixels, 0, 0, 0, 0]),
      (0, 2, (2, 3), [0, 3, 3, 2, pixels, 0, 0, 0, 0]),
      (0, 2, (2, 3), [0, 2, 0, 2, pixels, 0, 0, 0, 0]),
      (0, 2, (2, 3), [0, 2, 3, 2, maxBound - 8, 0, 0, 0, 0]),
      (0, 3, (65535, 65535), [0, 65535, 65535, 3, pixels, 0, 0, 0, 0]),
      (0, 2, (2, 3), [0, 2, 3, 2, pixels, pixels, 64 * 1048576 + 1, 0, 0]),
      (0, 2, (2, 3), [0, 2, 3, 2, pixels, maxBound, 16, 0, 0]),
      (15, 3, (2, 3), [0, 2, 3, 2, pixels, 0, 0, pixels, 16]),
      (0, 1, (2, 3), [maxBound, 2, 3, 2, pixels, 0, 0, 0, 0])
    ]
    \(size, fmt, request, fields) -> output size fmt request fields "\0" `shouldReturn` Left (FRefused "invalid sandbox output")
  forM_ [[0, 0, 0, 2, 3], [0, 1, 1, 1, 1]] \fields -> start fields "" `shouldReturn` Right ()
  forM_ [[0, 2, 0, 2, 3], [0, 0, 2, 2, 3], [maxBound, 0, 0, 2, 3], [0, 0, 0, 3, 3], [0, 0, 0, 2, 0]] \fields -> start fields "\0" `shouldReturn` Left (FRefused "invalid sandbox output")
  frame (2, 3) [0, 2, 3, pixels, 40] "" `shouldReturn` Right ()
  forM_ [((2, 3), [0, 3, 3, pixels, 40]), ((2, 3), [0, 2, 3, maxBound - 8, 40]), ((2, 3), [0, 2, 3, pixels, 16777216]), ((2, 3), [maxBound, 2, 3, pixels, 40])] \(size, fields) ->
    frame size fields "\0" `shouldReturn` Left (FRefused "invalid sandbox output")
  where
    small = defaultLimits {memoryLimitMB = 16}
    at = 65536
    pixels = at + 64
    header fields text = readSandboxHeader small at (words32 fields <> text)
    output size fmt request fields text = readSandboxOutput small size fmt request at (words32 fields <> text)
    start fields text = readSandboxStart small (2, 3) at (words32 fields <> text)
    frame size fields text = readSandboxFrame small size at (words32 fields <> text)
    words32 = foldMap (le 4 . fromIntegral)

testNeverEnding :: IO ()
testNeverEnding = do
  (deadline, t1) <- timed $ spinSandbox defaultLimits {timeoutMs = 100}
  deadline `shouldBe` Left (FRefused "deadline exceeded")
  t1 `shouldSatisfy` \t -> t >= 0.1 && t < 1
  (recursionDeadline, t2) <- timed $ treeSandbox defaultLimits {timeoutMs = 100} 30
  recursionDeadline `shouldBe` Left (FRefused "deadline exceeded")
  t2 `shouldSatisfy` \t -> t >= 0.1 && t < 1

testDeadlinesOfConcurrentCalls :: IO ()
testDeadlinesOfConcurrentCalls = do
  capabilities <- getNumCapabilities
  calls <- forM [1 .. max 2 (min 8 capabilities)] \i -> do
    done <- newEmptyMVar
    let timeout = 50 * i
    _ <- forkIO $ putMVar done . (timeout,) =<< timed (spinSandbox defaultLimits {timeoutMs = timeout})
    pure done
  forM_ calls \done -> do
    (timeout, (status, t)) <- takeMVar done
    let deadline = fromIntegral timeout / 1000
    status `shouldBe` Left (FRefused "deadline exceeded")
    t `shouldSatisfy` \s -> s >= deadline && s < deadline + 0.9

testWaitingCalls :: IO ()
testWaitingCalls = do
  calls <- replicateM 8 do
    done <- newEmptyMVar
    _ <- forkIO $ putMVar done =<< timed (spinSandbox defaultLimits {timeoutMs = 200})
    pure done
  results <- mapM takeMVar calls
  map fst results `shouldBe` replicate 8 (Left (FRefused "deadline exceeded"))
  sort (map snd results) `shouldSatisfy` \ts -> all (< 0.4) (take 4 ts) && all (>= 0.35) (drop 4 ts)

testDisplayBesidePrepares :: IO ()
testDisplayBesidePrepares = do
  jpeg <- B.readFile $ jpegDir </> "testorig.jpg"
  entered <- newEmptyMVar
  release <- newEmptyMVar
  count <- newIORef (0 :: Int)
  let prepare = PrepareOptions defaultLimits maxImagePixels (HalvedWithin 4320) False (const [PrepareFile PrepareAuto 261120])
  results <- replicateM 4 do
    first <- newIORef True
    let blocked =
          (bytesInput jpeg)
            { inputRead = \offset p n -> do
                isFirst <- atomicModifyIORef' first (False,)
                when isFirst do
                  modifyIORef' count (+ 1)
                  putMVar entered ()
                  readMVar release
                inputRead (bytesInput jpeg) offset p n
            }
    done <- newEmptyMVar
    _ <- forkIO $ putMVar done =<< prepareImageFrom prepare blocked
    pure done
  replicateM_ 2 $ takeMVar entered
  frames <- either (fail . show) pure =<< openFrames (options defaultLimits wholeBox) (const Still) jpeg
  fmap snd <$> readFrame frames PremultipliedRGBA (framesSize frames) `shouldReturn` Right 0
  closeFrames frames
  readIORef count `shouldReturn` 2
  putMVar release ()
  replicateM_ 2 $ takeMVar entered
  mapM takeMVar results >>= (`shouldSatisfy` all isRight)

testDeadlineInReadCallback :: IO ()
testDeadlineInReadCallback = do
  png <- B.readFile $ pngDir </> "basn2c08.png"
  let slow = (bytesInput png) {inputRead = \offset p n -> threadDelay 300000 >> inputRead (bytesInput png) offset p n}
  (result, t) <- timed $ decodeImageFrom (options defaultLimits {timeoutMs = 100} wholeBox) slow
  void result `shouldBe` Left (FRefused "deadline exceeded")
  t `shouldSatisfy` \s -> s >= 0.3 && s < 1.2

testGrowthDeadline :: IO ()
testGrowthDeadline = do
  growSandbox defaultLimits {memoryLimitMB = 16, timeoutMs = 600000} 0 >>= (`shouldSatisfy` isRight)
  growSandbox defaultLimits {memoryLimitMB = 1024, timeoutMs = 1} 0 `shouldReturn` Left (FRefused "deadline exceeded")

testCallsWithoutDeadline :: IO ()
testCallsWithoutDeadline = do
  jpeg <- B.readFile $ jpegDir </> "testorig.jpg"
  let unlimited = defaultLimits {timeoutMs = 0}
      prepare = PrepareOptions unlimited maxImagePixels (HalvedWithin 4320) False (const [PrepareFile PrepareAuto 261120])
  void <$> readImageHeader unlimited jpeg `shouldReturn` Left (FRefused "invalid argument")
  void <$> sandboxedWith unlimited wholeBox jpeg `shouldReturn` Left (FRefused "invalid argument")
  void <$> openFrames (options unlimited wholeBox) (const Still) jpeg `shouldReturn` Left (FRefused "invalid argument")
  void <$> prepareImage prepare jpeg `shouldReturn` Left (FRefused "invalid argument")

testReplacedHandlers :: IO ()
testReplacedHandlers
  | os == "mingw32" = pendingWith "the handlers of Windows are vectored exception handlers"
  | otherwise = do
      forM_ [0, 1, 2] \replaced -> (replaced,) <$> loadSandboxReplaced small replaced `shouldReturn` (replaced, Left (FTransient "signal handler replaced"))
      loadSandboxByte small 0 `shouldReturn` Right 0
  where
    small = defaultLimits {memoryLimitMB = 16}

testConcurrent :: IO ()
testConcurrent = do
  inputs <- mapM B.readFile . take 8 =<< testFiles pngDir ".png"
  expected <- forM inputs \input -> fmap (samples . fst) <$> sandboxed wholeBox input
  results <- replicateM 8 do
    done <- newEmptyMVar
    _ <- forkIO $ putMVar done =<< forM [1 :: Int .. 40] \i ->
      if even i
        then (== Left (FRefused "sandbox trap 1")) <$> loadSandboxByte defaultLimits {memoryLimitMB = 16} maxBound
        else (== expected) <$> forM inputs \input -> fmap (samples . fst) <$> sandboxed wholeBox input
    pure done
  forM_ results \done -> takeMVar done >>= (`shouldBe` True) . and

testStillFrames :: IO ()
testStillFrames = do
  jpeg <- B.readFile $ jpegDir </> "testorig.jpg"
  pngs <- mapM (B.readFile . (pngDir </>)) ["basn6a08.png", "basn2c08.png", "basn0g08.png", "tbrn2c08.png", "basn2c16.png", "basn3p08.png", "basi2c08.png"]
  webp <- B.readFile "cbits/media-sandbox/libwebp/examples/test.webp"
  let inputs = jpeg : pngs <> [BL.toStrict $ encodeBitmap $ photo (37, 23), BL.toStrict $ encodeTiff $ photo (37, 23), webp]
  forM_ inputs \input -> forM_ [id, halve] \scale -> do
    size <- either (fail . show) (pure . scale . headerSize) =<< readImageHeader defaultLimits input
    let decodeOptions = options defaultLimits size
    (header, image, _) <- either (fail . show) pure =<< decodeImage decodeOptions input
    frames <- either (fail . show) pure =<< openFrames decodeOptions (const Still) input
    framesSize frames `shouldBe` size
    framesHeader frames `shouldBe` header
    framesProfile frames `shouldBe` CPNone
    rgba <- readFrame frames PremultipliedRGBA size
    bgra <- readFrame frames PremultipliedBGRA size
    closeFrames frames
    rgba `shouldBe` Right (premultipliedImage image, 0)
    bgra `shouldBe` Right (swapRedBlue $ premultipliedImage image, 0)

testGifFrames :: IO ()
testGifFrames = do
  let size = (40, 30)
      frames = [generateImage (\x y -> fromIntegral ((x + y + i * 7) `mod` 4)) 40 30 :: Image Pixel8 | i <- [0 .. 3]]
      delays = [10, 20, 30, 40] :: [GifDelay]
  gif <- either fail (pure . BL.toStrict) $ encodeGifImages LoopingForever [(greyPalette, d, f) | (d, f) <- zip delays frames]
  Right expected <- pure $ decodeGifImages gif
  opened <- either (fail . show) pure =<< openFrames (options defaultLimits wholeBox) (const Animation) gif
  frameCount (framesHeader opened) `shouldBe` 4
  decoded <- replicateM 4 $ readFrame opened PremultipliedRGBA size
  closeFrames opened
  map (fmap fst) decoded `shouldBe` map (Right . premultipliedImage) expected
  map (fmap snd) decoded `shouldBe` map (Right . (* 10) . fromIntegral) delays
  where
    greyPalette = generateImage (\x _ -> let v = fromIntegral (x * 85) in PixelRGB8 v v v) 4 1

testOrientedFrames :: IO ()
testOrientedFrames = do
  jpeg <- encodeRGB 100 Nothing $ generateImage quadrant 64 32
  displayP3 <- B.readFile "src/Simplex/Chat/Image/DisplayP3-v4.icc"
  forM_ orientedQuadrants \(orientation, size, colours) -> do
    frames <- either (fail . show) pure =<< openFrames (options defaultLimits wholeBox) (const Still) (jpegWithIcc displayP3 $ jpegWithExif orientation jpeg)
    framesSize frames `shouldBe` size
    framesProfile frames `shouldBe` CPDisplayP3
    Right (pixels, 0) <- readFrame frames PremultipliedRGBA size
    closeFrames frames
    (orientation, quadrants size pixels) `shouldBe` (orientation, colours)
  where
    quadrant x y = case (x < 32, y < 16) of
      (True, True) -> PixelRGB8 255 0 0
      (False, True) -> PixelRGB8 0 255 0
      (True, False) -> PixelRGB8 0 0 255
      (False, False) -> PixelRGB8 255 255 255

testPrepareAsMaster :: IO ()
testPrepareAsMaster
  | arch /= "x86_64" = pendingWith "master's Neon code paths encode other bytes on Arm"
  | otherwise = forM_ ["tests/fixtures/test.jpg", "tests/fixtures/logo-large-rgba.png", "tests/fixtures/preview-issue1.png"] \file -> do
      input <- B.readFile file
      Right (img, profile) <- decodeResizable input
      Right masterFile <- resizeImage (imageFormat img) 261120 img profile
      Right masterUri <- resizeImageDataUri 14000 img profile
      prepared <- prepareImage (PrepareOptions defaultLimits maxImagePixels (HalvedWithin 4320) False (const [PrepareFile PrepareAuto 261120, PrepareDataUri 14000])) input
      case prepared of
        Right (_, [Right Prepared {preparedBytes = sandboxFile}, Right Prepared {preparedFormat, preparedBytes = sandboxUri}]) -> do
          (file, sandboxFile == BL.toStrict masterFile) `shouldBe` (file, True)
          let (prefix, base64) = B.breakSubstring "," $ BL.toStrict masterUri
          (file, prefix) `shouldBe` (file, if preparedFormat == PreparedPNG then "data:image/png;base64" else "data:image/jpg;base64")
          (file, B64.decode (B.drop 1 base64) == Right sandboxUri) `shouldBe` (file, True)
        _ -> expectationFailure $ file <> ": " <> show (void <$> prepared)

testPrepareFitted :: IO ()
testPrepareFitted = do
  jpeg <- encodeRGB 95 Nothing $ photo (200, 100)
  forM_ [(jpeg, False, (64, 32)), (jpeg, True, (32, 32)), (jpegWithExif 6 jpeg, False, (32, 64)), (jpegWithExif 6 jpeg, True, (32, 32))] \(input, square, size) -> do
    prepared <- prepareImage (PrepareOptions defaultLimits maxImagePixels (FittedWithin 64) square (const [PrepareFile PreparePNG 1048576])) input
    case prepared of
      Right (_, [Right Prepared {preparedFormat = PreparedPNG, preparedBytes}]) -> dynamicMap (\i -> (imageWidth i, imageHeight i)) <$> decodePng preparedBytes `shouldBe` Right size
      _ -> expectationFailure $ show (void <$> prepared)

testReaderSameAsBytes :: IO ()
testReaderSameAsBytes = do
  progressive <- encodeRGB 90 Nothing $ photo (801, 599)
  let gif = BL.toStrict $ encodeGifImage (generateImage (\x y -> fromIntegral (x * y)) 37 23 :: Image Pixel8)
      inputs = [progressive, BL.toStrict $ encodePng $ gradient (500, 300), gif, BL.toStrict $ encodeBitmap $ photo (37, 23), BL.toStrict $ encodeTiff $ photo (37, 23)]
      prepare = PrepareOptions defaultLimits maxImagePixels (HalvedWithin 4320) False (const [PrepareFile PrepareAuto 261120, PrepareDataUri 14000])
  forM_ inputs \input -> do
    readCalls <- newIORef (0 :: Int)
    let reader = (bytesInput input) {inputRead = \offset p n -> modifyIORef' readCalls (+ 1) >> inputRead (bytesInput input) offset p n}
    fromBytesHeader <- readImageHeader defaultLimits input
    readImageHeaderFrom defaultLimits reader `shouldReturn` fromBytesHeader
    fromBytes <- fmap described <$> decodeImage (options defaultLimits wholeBox) input
    fmap described <$> decodeImageFrom (options defaultLimits wholeBox) reader `shouldReturn` fromBytes
    preparedFromBytes <- prepareImage prepare input
    prepareImageFrom prepare reader `shouldReturn` preparedFromBytes
    readIORef readCalls >>= (`shouldSatisfy` (> 0))
  where
    described (header, img, metadata) = (header, samples img, metadata)

testReaderFailures :: IO ()
testReaderFailures = do
  progressive <- encodeRGB 90 Nothing $ photo (801, 599)
  let inputs = [progressive, BL.toStrict $ encodePng $ gradient (500, 300), BL.toStrict $ encodeTiff $ photo (37, 23)]
  forM_ inputs \input -> forM_ [0, B.length input `div` 3, B.length input - 1] \cut -> do
    let failing = (bytesInput input) {inputRead = \offset p n -> if toInteger offset + toInteger n > toInteger cut then pure False else inputRead (bytesInput input) offset p n}
        throwing = (bytesInput input) {inputRead = \offset p n -> if toInteger offset + toInteger n > toInteger cut then fail "read failed" else inputRead (bytesInput input) offset p n}
    void <$> decodeImageFrom (options defaultLimits wholeBox) failing `shouldReturn` Left (FTransient "input read error")
    void <$> decodeImageFrom (options defaultLimits wholeBox) throwing `shouldReturn` Left (FTransient "input read error")

testBmpFileHeader :: IO ()
testBmpFileHeader = forM_ dibs \(name, dib, offset) ->
  (name, bmpFileHeader dib) `shouldBe` (name, "BM" <> le 4 (14 + B.length dib) <> le 4 0 <> le 4 offset)
  where
    dibs =
      [ ("core, 24 bits" :: String, core 24 <> pixels, 14 + 12),
        ("core, 8 bits", core 8 <> B.replicate (256 * 3) 0 <> pixels, 14 + 12 + 256 * 3),
        ("info, 24 bits", info 40 24 0 0 <> pixels, 14 + 40),
        ("info, 8 bits", info 40 8 0 0 <> B.replicate 1024 0 <> pixels, 14 + 40 + 1024),
        ("info, 8 bits, 16 colours", info 40 8 0 16 <> B.replicate 64 0 <> pixels, 14 + 40 + 64),
        ("info, 32 bits, bit fields", info 40 32 3 0 <> B.replicate 12 0 <> pixels, 14 + 40 + 12),
        ("info, 32 bits, alpha bit fields", info 40 32 6 0 <> B.replicate 16 0 <> pixels, 14 + 40 + 16),
        ("V5, 32 bits, bit fields", info 124 32 3 0 <> pixels, 14 + 124),
        ("V5, 8 bits", info 124 8 0 0 <> B.replicate 1024 0 <> pixels, 14 + 124 + 1024),
        ("V5, 4 bits, 3 colours", info 124 4 0 3 <> B.replicate 12 0 <> pixels, 14 + 124 + 12)
      ]
    pixels = B.replicate 16 7
    core bits = le 4 12 <> le 2 2 <> le 2 2 <> le 2 1 <> le 2 bits
    info size bits compression colours = B.take size $ le 4 size <> le 4 2 <> le 4 2 <> le 2 1 <> le 2 bits <> le 4 compression <> le 4 0 <> le 4 0 <> le 4 0 <> le 4 colours <> le 4 0 <> B.replicate 84 0

type Samples = (String, Int, Int, V.Vector Word8)

maxImagePixels :: Int
maxImagePixels = 2 ^ (28 :: Int)

testFiles :: FilePath -> String -> IO [FilePath]
testFiles dir ext = map (dir </>) . sort . filter (ext `isSuffixOf`) <$> listDirectory dir

options :: CallLimits -> (Int, Int) -> DecodeOptions
options l b = DecodeOptions {limits = l, maxPixels = maxImagePixels, box = b}

wholeBox :: (Int, Int)
wholeBox = (65535, 65535)

sandboxed :: (Int, Int) -> ByteString -> IO (Either Failure (DynamicImage, Metadata))
sandboxed = sandboxedWith defaultLimits

sandboxedWith :: CallLimits -> (Int, Int) -> ByteString -> IO (Either Failure (DynamicImage, Metadata))
sandboxedWith l b input = fmap (\(_, img, metadata) -> (img, metadata)) <$> decodeImage (options l b) input

sandboxFailure :: Failure -> Bool
sandboxFailure = \case
  FRefused e -> any (`isPrefixOf` e) ["sandbox trap", "invalid sandbox output", "deadline exceeded"]
  _ -> False

headerSize :: ImageHeader -> (Int, Int)
headerSize ImageHeader {width = w, height = h} = (w, h)

samples :: DynamicImage -> Samples
samples = \case
  ImageY8 (Image w h v) -> ("Y8", w, h, v)
  ImageRGB8 (Image w h v) -> ("RGB8", w, h, v)
  ImageRGBA8 (Image w h v) -> ("RGBA8", w, h, v)
  ImageCMYK8 (Image w h v) -> ("CMYK8", w, h, v)
  _ -> ("other", 0, 0, V.empty)

rgba8 :: DynamicImage -> V.Vector Word8
rgba8 = imageData . convertRGBA8

gradient :: (Int, Int) -> Image PixelRGBA8
gradient (w, h) = generateImage (\x y -> PixelRGBA8 (fromIntegral $ x * 7 + y * 3) (fromIntegral $ x * y) (fromIntegral $ x + y * 11) (fromIntegral $ x * 5 + y * 13)) w h

photo :: (Int, Int) -> Image PixelRGB8
photo (w, h) = generateImage (\x y -> PixelRGB8 (fromIntegral $ x * 3) (fromIntegral $ y * 5) (fromIntegral $ (x * y) `shiftR` 3)) w h

halve :: (Int, Int) -> (Int, Int)
halve (w, h) = ((w + 1) `div` 2, (h + 1) `div` 2)

pngPixelsEnd :: ByteString -> Int
pngPixelsEnd png = maximum [at + 8 + len | (at, len, kind) <- chunks 8, kind == "IDAT"]
  where
    chunks at
      | at + 8 > B.length png = []
      | otherwise = let len = B.foldl' (\n b -> n * 256 + fromIntegral b) 0 (B.take 4 $ B.drop at png) in (at, len, B.take 4 $ B.drop (at + 4) png) : chunks (at + 12 + len)

flipByte :: Int -> ByteString -> ByteString
flipByte i input = B.take i input <> B.singleton (complement $ B.index input i) <> B.drop (i + 1) input

scanStart :: ByteString -> Int
scanStart jpeg = sos + 2 + fromIntegral (B.index jpeg (sos + 2)) * 256 + fromIntegral (B.index jpeg (sos + 3))
  where
    sos = B.length $ fst $ B.breakSubstring "\xFF\xDA" jpeg

jpegOfSize :: (Int, Int) -> ByteString -> ByteString
jpegOfSize (w, h) jpeg = go 2
  where
    go i
      | B.index jpeg (i + 1) `elem` [0xC0, 0xC1, 0xC2] = B.take (i + 5) jpeg <> be16 h <> be16 w <> B.drop (i + 9) jpeg
      | otherwise = go (i + 2 + 256 * fromIntegral (B.index jpeg (i + 2)) + fromIntegral (B.index jpeg (i + 3)))
    be16 v = B.pack [fromIntegral (v `shiftR` 8), fromIntegral v]

bytesInput :: ByteString -> InputReader
bytesInput bytes = InputReader {inputSize = fromIntegral $ B.length bytes, inputRead = readBytes}
  where
    readBytes offset destination size
      | toInteger offset + toInteger size > toInteger (B.length bytes) = pure False
      | otherwise = True <$ BU.unsafeUseAsCString (B.drop (fromIntegral offset) bytes) \source -> copyBytes destination (castPtr source) size

le :: Int -> Int -> ByteString
le n v = B.pack [fromIntegral (v `shiftR` (8 * i)) | i <- [0 .. n - 1]]

be :: Int -> Int -> ByteString
be n = B.reverse . le n

exifTiff :: Int -> ByteString
exifTiff orientation = "MM\0*" <> be 4 8 <> be 2 1 <> be 2 0x0112 <> be 2 3 <> be 4 1 <> be 2 orientation <> be 2 0 <> be 4 0

jpegWithExif :: Int -> ByteString -> ByteString
jpegWithExif orientation jpeg = B.take 2 jpeg <> "\xFF\xE1" <> be 2 (8 + B.length tiff) <> "Exif\0\0" <> tiff <> B.drop 2 jpeg
  where
    tiff = exifTiff orientation

jpegWithIcc :: ByteString -> ByteString -> ByteString
jpegWithIcc icc jpeg = B.take 2 jpeg <> "\xFF\xE2" <> be 2 (16 + B.length icc) <> "ICC_PROFILE\0\1\1" <> icc <> B.drop 2 jpeg

webpWithExif :: Int -> ByteString -> ByteString
webpWithExif orientation webp = "RIFF" <> le 4 (4 + B.length chunks) <> "WEBP" <> chunks
  where
    chunks = "VP8X" <> le 4 10 <> B.pack [8, 0, 0, 0] <> le 3 (width - 1) <> le 3 (height - 1) <> B.drop 12 webp <> "EXIF" <> le 4 (B.length tiff) <> tiff
    tiff = exifTiff orientation
    frame = B.drop 20 webp
    width = B.foldr (\b n -> n * 256 + fromIntegral b) 0 (B.take 2 $ B.drop 6 frame) `mod` 16384
    height = B.foldr (\b n -> n * 256 + fromIntegral b) 0 (B.take 2 $ B.drop 8 frame) `mod` 16384

webpWithCanvas :: (Int, Int) -> ByteString -> ByteString
webpWithCanvas (w, h) webp = B.take 24 webp <> le 3 (w - 1) <> le 3 (h - 1) <> B.drop 30 webp

tiffWith :: [(Int, Int, Int)] -> ByteString
tiffWith entries = "II*\0" <> le 4 8 <> le 2 (length entries) <> foldMap (\(tag, kind, value) -> le 2 tag <> le 2 kind <> le 4 1 <> le 4 value) entries <> le 4 0

greyTiff :: Int -> (Int, Int) -> ByteString
greyTiff orientation (w, h) = tiffWith entries <> B.pack [fromIntegral (x * 40 + y) | y <- [0 .. h - 1], x <- [0 .. w - 1]]
  where
    entries = [(256, 3, w), (257, 3, h), (258, 3, 8), (259, 3, 1), (262, 3, 1), (273, 4, 8 + 2 + 12 * 10 + 4), (274, 3, orientation), (277, 3, 1), (278, 3, h), (279, 4, w * h)]

orientedQuadrants :: [(Int, (Int, Int), [(Word8, Word8, Word8)])]
orientedQuadrants =
  [ (1, (64, 32), [red, green, blue, white]),
    (2, (64, 32), [green, red, white, blue]),
    (3, (64, 32), [white, blue, green, red]),
    (4, (64, 32), [blue, white, red, green]),
    (5, (32, 64), [red, blue, green, white]),
    (6, (32, 64), [blue, red, white, green]),
    (7, (32, 64), [white, green, blue, red]),
    (8, (32, 64), [green, white, red, blue])
  ]
  where
    red = (255, 0, 0)
    green = (0, 255, 0)
    blue = (0, 0, 255)
    white = (255, 255, 255)

quadrants :: (Int, Int) -> V.Vector Word8 -> [(Word8, Word8, Word8)]
quadrants (w, h) pixels = [(level 0 x y, level 1 x y, level 2 x y) | y <- [h `div` 4, 3 * h `div` 4], x <- [w `div` 4, 3 * w `div` 4]]
  where
    level c x y = if pixels V.! ((y * w + x) * 4 + c) > 127 then 255 else 0

timed :: IO a -> IO (a, Double)
timed action = do
  start <- sandboxNowNs
  result <- action
  end <- sandboxNowNs
  pure (result, fromIntegral (end - start) / 1e9)

foreign import ccall unsafe "sandbox_now_ns" sandboxNowNs :: IO Word64

readFrame :: Frames -> PixelFormat -> (Int, Int) -> IO (Either String (V.Vector Word8, Int))
readFrame frames pixelFormat (w, h) = do
  buffer <- VM.new (w * h * 4)
  duration <- VM.unsafeWith buffer \p -> nextFrame frames pixelFormat p (w * 4)
  pixels <- V.freeze buffer
  pure $ (pixels,) <$> duration

premultipliedImage :: DynamicImage -> V.Vector Word8
premultipliedImage = premultipliedSamples . rgba8

premultipliedSamples :: V.Vector Word8 -> V.Vector Word8
premultipliedSamples rgba = V.imap channel rgba
  where
    channel i c
      | i `mod` 4 == 3 = c
      | otherwise = fromIntegral ((fromIntegral c * fromIntegral (rgba V.! (i - i `mod` 4 + 3)) + 127) `div` (255 :: Int))

swapRedBlue :: V.Vector Word8 -> V.Vector Word8
swapRedBlue rgba = V.imap (\i _ -> rgba V.! (i - i `mod` 4 + [2, 1, 0, 3] !! (i `mod` 4))) rgba
