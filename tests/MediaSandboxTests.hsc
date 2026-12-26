{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

module MediaSandboxTests where

import Codec.Picture (DynamicImage (..), Image (..), Pixel, Pixel8, PixelCMYK8 (..), PixelRGB8 (..), PixelRGBA8 (..), convertRGBA8, dynamicMap, generateImage, pixelMap)
import Codec.Picture.Bitmap (encodeBitmap)
import Codec.Picture.Gif (GifDelay, GifLooping (..), decodeGif, decodeGifImages, encodeGifImage, encodeGifImages)
import Codec.Picture.JPEGTurbo (DecodeOptions (DecodeOptions), JpegHeader (..), Scale (..), encodeRGB, readJpegHeader)
import qualified Codec.Picture.JPEGTurbo as JPEGTurbo
import Codec.Picture.Jpg (decodeJpeg, encodeDirectJpegAtQualityWithMetadata)
import Codec.Picture.Png (decodePng, encodeDynamicPng, encodePng)
import Codec.Picture.Tiff (encodeTiff)
import Control.Concurrent (forkIO, forkOS, getNumCapabilities, threadDelay)
import Control.Concurrent.MVar (isEmptyMVar, newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Exception (AllocationLimitExceeded, bracket, try)
import Control.Monad (forM, forM_, replicateM, replicateM_, unless, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bits (complement, shiftR)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Unsafe as BU
import Data.Either (isLeft, isRight)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf, isSuffixOf, sort)
import Data.Maybe (fromMaybe, isNothing)
import qualified Data.Vector.Storable as V
import qualified Data.Vector.Storable.Mutable as VM
import Data.Word (Word32, Word64, Word8)
import Foreign (Ptr, allocaArray, allocaBytes, castPtr, copyBytes, finalizeForeignPtr, freeStablePtr, newStablePtr, nullPtr, peek, peekArray, peekByteOff, sizeOf, with, withArrayLen, withForeignPtr)
import Foreign.C (CInt (..), CSize (..), CString, peekCAString)
import GHC.Float (castFloatToWord32)
import Simplex.Chat.Picture
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.File (CryptoFile (..), CryptoFileArgs (..))
import qualified Simplex.Messaging.Crypto.File as CF
import System.Directory (canonicalizePath, doesDirectoryExist, getSymbolicLinkTarget, listDirectory)
import System.Environment (getEnvironment, getExecutablePath, setEnv)
import System.Exit (ExitCode (..), die, exitSuccess)
import System.FilePath ((</>))
import System.IO (IOMode (..), hClose)
import System.IO.Error (tryIOError)
import System.Info (os)
import System.Mem (disableAllocationLimit, enableAllocationLimit, getAllocationCounter, performMajorGC, setAllocationCounter)
import System.Process (CreateProcess (..), createPipe, proc, readCreateProcessWithExitCode)
import qualified System.Timeout as T
import Test.Hspec
import qualified TurboJPEG2 as TJ2
import UnliftIO.Temporary (withSystemTempDirectory)

#include "sandbox.h"

mediaSandboxTests :: Spec
mediaSandboxTests = do
  describe "readers" $ do
    it "should decode JPEG, PNG, GIF, BMP and TIFF as JuicyPixels does" testSameAsJuicyPixels
    it "should decode or refuse every test image of mozjpeg, libspng, libpng and libtiff" testLibraryImages
    it "should fit a JPEG decoded at a DCT scale to each box" testJpegScales
    it "should decode JPEG with the pixels of hs-jpeg-turbo at each DCT scale whose frame fits its box unresized" testSameAsJpegTurbo
    it "should decode what was received of a cut-off JPEG and PNG" testCutOff
    it "should refuse malformed JPEG, PNG, TIFF, BMP, GIF and WebP pictures" testMalformed
    it "should report HEIC and camera RAW as unsupported, and AVIF, JPEG XL, ICO, PSD, BigTIFF and other signatures as unknown formats" testUnsupported
    it "should read the EXIF orientation of JPEG, TIFF and WebP" testOrientations
    it "should read a WebP's canvas from a prefix that ends before its image, and refuse a prefix that ends before its EXIF chunk" testWebpPrefixes
    it "should show CMYK JPEGs inverted, with and without Adobe's marker" testCmyk
    it "should show and prepare CMYK and YCCK JPEGs and CMYK TIFFs in the colours of their CMYK profile, in sRGB or in Display P3 for inks beyond sRGB, and the JPEGs without a profile in their plain colours" testCmykProfiles
    it "should show and prepare every pixel of contiguous and planar tiled CMYK TIFFs in the colours of their CMYK profile, a tile clipped at the right edge included" testCmykTiles
    it "should show and prepare CMYK JPEGs and TIFFs with an RGB Display P3 profile in their plain colours of sRGB, not Display P3" testCmykRgbProfiles
    it "should convert the colours of other ICC profiles to sRGB or Display P3" testOtherProfiles
    it "should convert every colour of each v4 RGB profile of Compact-ICC-Profiles through tables within one level of skcms" testColourTables
    it "should mix the channels of colour pixels whose grey profile holds a colour matrix, as skcms does" testGreyProfileOfColourMatrix
    it "should convert colour pixels whose grey profile holds A2B from their first channel, as skcms does" testGreyProfileWithA2B
    it "should read TIFF floating-point samples as 8 bits" testTiffFloats
    it "should read TIFF RGBA floating-point samples with associated alpha" testTiffFloatAlpha
    it "should convert TIFF floating-point samples of a linear sRGB profile to sRGB" testTiffFloatLinearSrgb
    it "should convert TIFF floating-point samples of a linear Display P3 profile to Display P3" testTiffFloatDisplayP3
    it "should convert the colours of a TIFF shown smaller after its reduction" testTiffConvertedAfterReduction
    it "should convert the colours of a JPEG resized from its DCT scale after its reduction" testJpegConvertedAfterReduction
    it "should refuse a progressive JPEG of more than 500 scans" testScanLimit
  describe "host" $ do
    it "should refuse a decode over the memory limit or the pixel limit" testLimits
    it "should read the header of an input up to 64 KiB from an encoder within 320 KiB above the module's initial memory, and refuse one that needs more as too large" testHeaderMemory
    it "should refuse a module trap, an access out of bounds after a message and a recursion past the call depth limit" testTraps
    it "should refuse invalid outputs of the module" testModuleOutputChecks
    it "should refuse a frame larger than its box, except a WebP still within libwebp's 1/256 of the picture's side" testFrameBoxes
    it "should write a still's rows in its orientation, only in order, within its frame and module memory, during its frame" testStripChecks
    it "should stop an endless loop and a recursion at the deadline" $ alone "testNeverEnding"
    it "should stop a header read of an input up to 64 KiB after 50 ms of CPU time in its module, without its reads and on Linux also on a CPU shared with two busy threads, after at least 0.1 s, or at its deadline, and a larger one at its deadline" $ alone "testHeaderDeadline"
    it "should give each display call and prepare call the deadline of its kind and the picture's pixels, within its maximum" $ alone "testCallDeadlines"
    it "should stop concurrent calls each at its own deadline" $ alone "testDeadlinesOfConcurrentCalls"
    it "should run four calls at once, and a waiting call with its whole deadline" $ alone "testWaitingCalls"
    it "should start a call's deadline when a host thread takes it, not when its limits are made" $ alone "testDeadlineFromItsHostThread"
    it "should run two prepares at once, and display calls beside them" $ alone "testDisplayBesidePrepares"
    it "should run three calls of inputs over 64 KiB at once, and a small open beside them" $ alone "testSmallBesideLarge"
    it "should read a small header on the host thread kept for header reads, beside four decodes" $ alone "testHeaderBesideDecodes"
    it "should run picked calls one at a time, a still's frame included, and other calls beside them" $ alone "testPickedCallsOneAtATime"
    it "should stop a call at the deadline when the read callback returns" $ alone "testDeadlineInReadCallback"
    it "should stop the growth of memory at the deadline" testGrowthDeadline
    it "should refuse calls without a deadline" testCallsWithoutDeadline
    it "should pass the host the deadlines of the limit sets and the CPU time of a header read for a normal phone, 1.5 times in 32-bit builds" testSlowPhoneFactor
    it "should fail calls while another handler replaces a signal handler of the host" $
      if os == "mingw32" then pendingWith "the handlers of Windows are vectored exception handlers" else alone "testReplacedHandlers"
    it "should complete decodes while their host threads receive the deadline signal from elsewhere every millisecond" $
      if os == "mingw32" then pendingWith "the host stops calls on Windows by suspending their threads, without signals" else alone "testDecodesUnderSignals"
    it "should fail a call whose new host thread cannot store its worker, and start the next call on a new one" $ alone "testWorkerNotStored"
    it "should run each call at its caller's nice on the same host thread" $
      if os == "linux" then alone "testCallerPriority" else pendingWith "the host sets the nice of its threads on Linux and Android, and the QoS class on Apple platforms"
    it "should decode and trap in concurrent calls" testConcurrent
    it "should truncate f32x4 lanes to u32x4 with saturation as WebAssembly does" testTruncSat
  describe "frames" $ do
    it "should write a JPEG, PNG, BMP, TIFF or WebP still at its size, as RGBA and BGRA and into rows longer than its width, and free it after its frame; refuse a buffer of fewer rows" testStillFrames
    it "should write a halved PNG still as the average of 2 by 2 pixels" testHalvedFrames
    it "should write a PNG still with opaque, transparent and partly transparent pixels in one row, premultiplied" testOpaqueAndTransparentPixels
    it "should write a PNG still scaled by a fraction as the alpha-weighted average of the area of each pixel" testScaledFrames
    it "should write PNG stills of the benchmark's row lengths and fixtures, scaled within 1080 x 1920 and 4320 x 4320, as that average" testScaledBenchFrames
    it "should write the frames of a GIF animation as JuicyPixels decodes them" testGifFrames
    it "should write frames in the EXIF orientation with their colour profile" testOrientedFrames
    it "should write the frames of each path and orientation with their digests: as before streaming, and resized JPEGs by stb_image_resize2" testFramesAsBefore
    it "should decode a still in strips of rows, without its whole frame in the module" testStillPeaks
    it "should read a still's input at its frame and an animation's only until its start" testInputLifetime
    it "should close a picture's file when its frames are closed, collected, or started as an animation" testInputFileClosed
  describe "prepare" $ do
    it "should prepare pictures fitted within a box, oriented and cropped to a square" testPrepareFitted
    it "should read pictures through a reader as from bytes" testReaderSameAsBytes
    it "should fail without a refusal when a read fails" testReaderFailures
    it "should read a pipe through a temporary file, and refuse a pipe over maxFileBytes" $ alone "testPipeInputs"
    it "should wait for a pipe slower than its deadline, while other picked calls run" $ alone "testSlowPipe"
    it "should read an encrypted file as its bytes, and refuse its frame, animation or prepared outputs when its tag differs" testEncryptedInputs
    it "should read an encrypted file backwards within the deadline of its plain file" $ alone "testEncryptedBackwardReads"
    it "should check the tag of an encrypted file read at its end and then its start without decrypting it again" testEncryptedCheckAfterEnd
    it "should read an encrypted file at an offset after an exception interrupted a read from there" testEncryptedReadAfterException
  describe "bitmap file header" $
    it "should read a DIB with a core, info or V5 header, with and without a colour table, as its BMP file" testDib

aloneTests :: [(String, IO ())]
aloneTests =
  [ ("testNeverEnding", testNeverEnding),
    ("testHeaderDeadline", testHeaderDeadline),
    ("testCallDeadlines", testCallDeadlines),
    ("testDeadlinesOfConcurrentCalls", testDeadlinesOfConcurrentCalls),
    ("testWaitingCalls", testWaitingCalls),
    ("testDeadlineFromItsHostThread", testDeadlineFromItsHostThread),
    ("testDisplayBesidePrepares", testDisplayBesidePrepares),
    ("testSmallBesideLarge", testSmallBesideLarge),
    ("testHeaderBesideDecodes", testHeaderBesideDecodes),
    ("testPickedCallsOneAtATime", testPickedCallsOneAtATime),
    ("testDeadlineInReadCallback", testDeadlineInReadCallback),
    ("testReplacedHandlers", testReplacedHandlers),
    ("testDecodesUnderSignals", testDecodesUnderSignals),
    ("testWorkerNotStored", testWorkerNotStored),
    ("testCallerPriority", testCallerPriority),
    ("testPipeInputs", testPipeInputs),
    ("testSlowPipe", testSlowPipe),
    ("testEncryptedBackwardReads", testEncryptedBackwardReads)
  ]

alone :: String -> Expectation
alone name = do
  exe <- getExecutablePath
  environment <- getEnvironment
  (code, out, err) <- readCreateProcessWithExitCode (proc exe []) {env = Just $ (aloneVariable, name) : environment} ""
  unless (code == ExitSuccess) $ expectationFailure $ name <> " in a child process, " <> show code <> ":\n" <> out <> err
  putStr out

runAlone :: String -> IO ()
runAlone name = maybe (die $ "no test " <> name) (>> exitSuccess) $ lookup name aloneTests

aloneVariable :: String
aloneVariable = "SANDBOX_TEST_ALONE"

jpegDir :: FilePath
jpegDir = "cbits/media-sandbox/hs-jpeg-turbo/jpeg-turbo/cbits/mozjpeg/testimages"

pngDir :: FilePath
pngDir = "cbits/media-sandbox/hs-jpeg-turbo/JuicyPixels-spng/cbits/libspng/tests/images"

tiffDir :: FilePath
tiffDir = "cbits/media-sandbox/libtiff/test/images"

testSameAsJuicyPixels :: IO ()
testSameAsJuicyPixels = do
  let grey = generateImage (\x y -> fromIntegral (x * 3 + y * 5)) 37 23 :: Image Pixel8
      rgba = gradient (37, 23)
      rgb = pixelMap (\(PixelRGBA8 r g b _) -> PixelRGB8 r g b) rgba
      jpeg = BL.toStrict $ encodeDirectJpegAtQualityWithMetadata 90 mempty grey
  Right expected <- pure $ decodeJpeg jpeg
  Right (_, size, actual) <- framesOf defaultLimits wholeBox (InputBytes jpeg)
  size `shouldBe` (37, 23)
  V.and (V.zipWith (\a b -> abs (fromIntegral a - fromIntegral b :: Int) <= 3) actual (rgba8 expected)) `shouldBe` True
  forM_
    [ ("PNG" :: String, BL.toStrict $ encodePng rgba, ImageRGBA8 rgba),
      ("BMP", BL.toStrict $ encodeBitmap rgb, ImageRGB8 rgb),
      ("TIFF", BL.toStrict $ encodeTiff rgb, ImageRGB8 rgb)
    ]
    \(name, input, image) -> (name,) <$> pixelsOf input `shouldReturn` (name, Right (premultipliedImage image))
  let gif = BL.toStrict $ encodeGifImage grey
  Right decodedGif <- pure $ decodeGif gif
  pixelsOf gif `shouldReturn` Right (premultipliedImage decodedGif)

testLibraryImages :: IO ()
testLibraryImages = do
  files <- concat <$> sequence ([testFiles jpegDir ".jpg", testFiles pngDir ".png", testFiles tiffDir ".tiff", testFiles tiffDir ".tif"] <> [testFiles ("cbits/media-sandbox/libpng/contrib" </> dir) ".png" | dir <- ["pngsuite", "pngsuite/interlaced", "testpngs", "testpngs/badpal", "testpngs/crashers"]])
  length files `shouldSatisfy` (> 100)
  forM_ files \file -> do
    result <- pixelsOf =<< B.readFile file
    case result of
      Right _ -> pure ()
      Left e -> (file, sandboxFailure e) `shouldBe` (file, False)

testJpegScales :: IO ()
testJpegScales = forM_ [(37, 23), (1001, 999), (65500, 1)] \(w, h) -> do
  jpeg <- encodeRGB 100 Nothing (generateImage (\_ _ -> PixelRGB8 200 100 50) w h)
  forM_ (map (\eighths -> (scaled w eighths, scaled h eighths)) [1, 2, 3, 4, 6, 8] <> [(50, 50)]) \size ->
    framesOf defaultLimits size (InputBytes jpeg) >>= \case
      Right (_, frameSize, pixels) -> do
        (size, frameSize) `shouldBe` (size, fittedTo size (w, h))
        and (zipWith closeEnough (V.toList pixels) (cycle [200, 100, 50, 255])) `shouldBe` True
      Left e -> expectationFailure $ show e
  where
    closeEnough a b = abs (fromIntegral a - b :: Int) <= 2
    scaled side eighths = (side * eighths + 7) `div` 8
    fittedTo (bw, bh) (pw, ph) =
      let scale = minimum [1, fromIntegral bw / fromIntegral pw, fromIntegral bh / fromIntegral ph] :: Double
          side v = max 1 (floor (fromIntegral v * scale + 0.5))
       in (side pw, side ph)

testSameAsJpegTurbo :: IO ()
testSameAsJpegTurbo = do
  files <- forM (["tests/fixtures/test.jpg", "tests/fixtures/logo.jpg"] <> map (jpegDir </>) ["testorig.jpg", "testimgint.jpg", "testimgari.jpg"]) \path -> (path,) <$> B.readFile path
  generated <- sequence [(name <> " " <> show size,) <$> subsampledJpeg TJ2.TJPF_RGB subsampling 90 (photo size) | (name, subsampling) <- subsamplings, size <- [(5, 3), (33, 31), (129, 67), (136, 72)]]
  noisy <- sequence [(name <> " noise at " <> show quality,) <$> subsampledJpeg TJ2.TJPF_RGB subsampling quality (noise (136, 72)) | (name, subsampling) <- subsamplings, quality <- [50, 100]]
  forM_ (files <> generated <> noisy) \(name, jpeg) -> do
    Right JpegHeader {jpegWidth = w, jpegHeight = h} <- readJpegHeader jpeg
    forM_ [(d, scale, (scaled w d, scaled h d)) | (d, scale) <- [(1, Full), (2, Half), (4, Quarter), (8, Eighth)], unresized (w, h) (scaled w d, scaled h d)] \(d, scale, size) -> do
      Right expected <- JPEGTurbo.decodeJpeg (DecodeOptions scale maxImagePixels 128) jpeg
      Right (_, frameSize, pixels) <- framesOf defaultLimits size (InputBytes jpeg)
      (name, d, frameSize, V.length $ V.filter id $ V.zipWith (/=) pixels (rgba8 expected)) `shouldBe` (name, d, size, 0)
  where
    subsamplings = [("4:4:4", TJ2.TJSAMP_444), ("4:2:2", TJ2.TJSAMP_422), ("4:2:0", TJ2.TJSAMP_420), ("4:4:0", TJ2.TJSAMP_440), ("4:1:1", TJ2.TJSAMP_411), ("grey", TJ2.TJSAMP_GRAY)]
    scaled side d = (side + d - 1) `div` d
    unresized (w, h) (sw, sh) =
      let scale = minimum [1, fromIntegral sw / fromIntegral w, fromIntegral sh / fromIntegral h] :: Double
          side v = max 1 (floor (fromIntegral v * scale + 0.5))
       in (side w, side h) == (sw, sh)

testCutOff :: IO ()
testCutOff = do
  let jpeg = BL.toStrict $ encodeDirectJpegAtQualityWithMetadata 90 mempty $ photo (64, 64)
      png = BL.toStrict $ encodePng $ gradient (16, 16)
      row v y = V.slice (y * 64 * 4) (64 * 4) v
      headerEnd = scanStart jpeg
  full <- pixelsOf jpeg >>= either (fail . show) pure
  pixelsOf (B.take 2 jpeg) `shouldReturn` Left (FRefused "no image in JPEG")
  pixelsOf (B.take (B.length jpeg - 1) jpeg) `shouldReturn` Right full
  received <- pixelsOf (B.take (headerEnd + (B.length jpeg - headerEnd) `div` 2) jpeg) >>= either (fail . show) pure
  map (row received) [0 .. 7] `shouldBe` map (row full) [0 .. 7]
  row received 63 `shouldBe` V.fromList (concat $ replicate 64 [128, 128, 128, 255])
  fullPng <- pixelsOf png >>= either (fail . show) pure
  cuts <- forM [0 .. B.length png - 1] \n -> pixelsOf $ B.take n png
  let shownFrom = length $ takeWhile isLeft cuts
  shownFrom `shouldSatisfy` \n -> n > pngPixelsEnd png - 8 && n <= pngPixelsEnd png
  drop shownFrom cuts `shouldSatisfy` all (== Right fullPng)

testMalformed :: IO ()
testMalformed = do
  jpeg <- encodeRGB 100 Nothing $ photo (37, 23)
  webps <- mapM B.readFile ["cbits/media-sandbox/libwebp/examples/test.webp", "tests/fixtures/webp/animated.webp"]
  let withWidth w = jpegOfSize (w, 23) jpeg
      gif = BL.toStrict $ encodeGifImage (generateImage (\x y -> fromIntegral (x * 3 + y * 5)) 37 23 :: Image Pixel8)
      inputs = [jpeg, BL.toStrict $ encodePng $ gradient (37, 23), BL.toStrict $ encodeTiff $ photo (37, 23), BL.toStrict $ encodeBitmap $ photo (37, 23), gif] <> webps
  forM_ [withWidth 0, withWidth 65501] \input ->
    pixelsOf input >>= (`shouldSatisfy` isLeft)
  pixelsOf "\xFF\xD8\xFF\xD9" `shouldReturn` Left (FRefused "no image in JPEG")
  headerOf defaultLimits (InputBytes $ withWidth 65500) `shouldReturn` Right (ImageHeader JPEG 65500 23 1 1 1)
  forM_ inputs \input -> forM_ [0, 7 .. B.length input - 1] \i ->
    pixelsOf (flipByte i input) >>= \case
      Right _ -> pure ()
      Left e -> sandboxFailure e `shouldBe` False

testUnsupported :: IO ()
testUnsupported = do
  let tiff = BL.toStrict $ encodeTiff $ photo (37, 23)
      isoMedia brand = "\0\0\0\x18" <> "ftyp" <> brand <> B.replicate 12 0
      padded signature = signature <> B.replicate 16 0
  headerOf defaultLimits (InputBytes tiff) >>= (`shouldSatisfy` isRight)
  forM_
    ( [ tiffWith [(256, 3, 16), (50706, 1, 0x00040101)],
        tiffWith [(254, 4, 1), (256, 3, 16), (330, 4, 64)],
        tiffWith [(256, 3, 16), (262, 3, 32803)],
        tiffWith [(256, 3, 16), (262, 3, 34892)],
        B.take 8 tiff <> "CR\2\0" <> B.drop 12 tiff,
        isoMedia "crx ",
        padded "FUJIFILMCCD-RAW 0201"
      ]
        <> map padded ["IIRO", "IIRS", "MMOR", "MMSR", "IIU\0", "MM\0U"]
        <> map isoMedia ["heic", "heix", "hevc", "hevx", "heim", "heis", "mif1", "msf1"]
    )
    \input -> (input,) <$> headerOf defaultLimits (InputBytes input) `shouldReturn` (input, Left FUnsupported)
  forM_
    [ isoMedia "avif",
      isoMedia "avis",
      padded "\xFF\x0A",
      padded "\0\0\0\x0CJXL \r\n\x87\n",
      "\0\0\1\0",
      padded "\0\0\1\0\1\0",
      padded "8BPS\0\1",
      padded "II+\0\8\0\0\0",
      padded "MM\0+\0\8\0\0",
      B.empty,
      "not a JPEG"
    ]
    \input -> (input,) <$> headerOf defaultLimits (InputBytes input) `shouldReturn` (input, Left (FUnknownFormat "unsupported image format"))
  let pyramid = tiffWith [(256, 3, 2), (257, 3, 1), (258, 3, 8), (259, 3, 1), (262, 3, 1), (273, 4, 134), (277, 3, 1), (278, 3, 1), (279, 4, 2), (330, 4, 8)] <> "\1\2"
  headerOf defaultLimits (InputBytes pyramid) `shouldReturn` Right (ImageHeader TIFF 2 1 1 1 1)

testOrientations :: IO ()
testOrientations = do
  jpeg <- encodeRGB 90 Nothing $ photo (37, 23)
  webp <- B.readFile "cbits/media-sandbox/libwebp/examples/test.webp"
  forM_ [1 .. 8] \orientation -> do
    fmap headerOrientation <$> headerOf defaultLimits (InputBytes $ jpegWithExif orientation jpeg) `shouldReturn` Right orientation
    fmap headerOrientation <$> headerOf defaultLimits (InputBytes $ greyTiff orientation (3, 2)) `shouldReturn` Right orientation
    fmap headerOrientation <$> headerOf defaultLimits (InputBytes $ webpWithExif orientation webp) `shouldReturn` Right orientation
  fmap headerOrientation <$> headerOf defaultLimits (InputBytes jpeg) `shouldReturn` Right 1
  fmap headerOrientation <$> headerOf defaultLimits (InputBytes webp) `shouldReturn` Right 1
  where
    headerOrientation ImageHeader {orientation} = orientation

testWebpPrefixes :: IO ()
testWebpPrefixes = do
  webp <- B.readFile "cbits/media-sandbox/libwebp/examples/test.webp"
  lossless <- B.readFile "cbits/media-sandbox/libwebp/webp_js/test_webp_wasm.webp"
  let chunks = "VP8X" <> le 4 10 <> B.pack [0x20, 0, 0, 0] <> le 3 299 <> le 3 199 <> "ICCP" <> le 4 20000 <> B.replicate 20000 0 <> B.drop 12 webp
      iccp = "RIFF" <> le 4 (4 + B.length chunks) <> "WEBP" <> chunks
  headerOf defaultLimits (InputBytes $ B.take 16384 iccp) `shouldReturn` Right (ImageHeader WebP 300 200 1 1 1)
  headerOf defaultLimits (InputBytes $ B.take 16384 $ webpWithExif 6 lossless) `shouldReturn` Left (FRefused "WebP orientation past the input")
  fmap (\ImageHeader {orientation} -> orientation) <$> headerOf defaultLimits (InputBytes $ webpWithExif 6 lossless) `shouldReturn` Right 6

testCmyk :: IO ()
testCmyk = do
  let cmyk = BL.toStrict $ encodeDirectJpegAtQualityWithMetadata 100 mempty $ generateImage (\_ _ -> PixelCMYK8 255 128 0 255) 16 16
      adobe = B.take 2 cmyk <> "\xFF\xEE\0\x0E" <> "Adobe" <> "\0\x64\0\0\0\0\0" <> B.drop 2 cmyk
  forM_ [("Adobe" :: String, adobe), ("plain", cmyk)] \(name, jpeg) -> do
    frames <- openFrames jpeg
    Right (pixels, _) <- readFrame frames PremultipliedRGBA (16, 16)
    closeFrames frames
    (name, near [255, 128, 0, 255] (V.take 4 pixels)) `shouldBe` (name, True)

testCmykProfiles :: IO ()
testCmykProfiles = do
  let cmyk = generateImage (\_ _ -> PixelCMYK8 255 128 0 128) 16 16
  ycck <- subsampledJpeg TJ2.TJPF_CMYK TJ2.TJSAMP_444 100 cmyk
  let jpegs = [BL.toStrict $ encodeDirectJpegAtQualityWithMetadata 100 mempty cmyk, ycck]
      profiled = map (jpegWithIcc (cmykProfile 0.04)) jpegs
      tiffs = [cmykTiff planar (cmykProfile 0.04) [0, 127, 255, 127] | planar <- [False, True]]
      wide = map (jpegWithIcc (cmykProfile (-0.02))) jpegs <> [cmykTiff planar (cmykProfile (-0.02)) [0, 127, 255, 127] | planar <- [False, True]]
      plain = [s * 128 `div` 255 | s <- [255, 128, 0]] <> [255]
      converted = [encodedSrgb (0.04 + 0.92 * fromIntegral (s * 128) / 65025) | s <- [255, 128, 0 :: Int]] <> [255]
      cases = map (,plain) jpegs <> map (,converted) (profiled <> tiffs)
  forM_ [(input, box, expected) | (input, expected) <- cases, box <- [wholeBox, (3, 3)]] \(input, box, expected) -> do
    Right (_, _, pixels) <- framesOf defaultLimits box (InputBytes input)
    (box, expected, V.take 4 pixels, near expected (V.take 4 pixels)) `shouldBe` (box, expected, V.take 4 pixels, True)
  forM_ [(input, box, expected) | (input, expected) <- cases, box <- [displayBox, FittedWithin 8]] \(input, box, expected) -> do
    Right (_, [Right png, Right jpeg]) <- prepare defaultLimits (InputBytes input) box False (const [PrepareFile PreparePNG 1048576, PrepareFile PrepareJPEG 1048576])
    Right firstPixels <- pure $ map (V.take 4 . rgba8) <$> sequence [decodePng png, decodeJpeg jpeg]
    (box, expected, firstPixels, all (near expected) firstPixels) `shouldBe` (box, expected, firstPixels, True)
  profiles <- forM (profiled <> tiffs <> wide) \input -> do
    Right (_, [Right png, Right jpeg]) <- prepare defaultLimits (InputBytes input) displayBox False (const [PrepareFile PreparePNG 1048576, PrepareFile PrepareJPEG 1048576])
    opened <- mapM openFrames [input, png, jpeg]
    map framesProfile opened <$ mapM_ closeFrames opened
  profiles `shouldBe` map (replicate 3) (replicate 4 CPNone <> replicate 4 CPDisplayP3)

testCmykTiles :: IO ()
testCmykTiles = forM_ [False, True] \planar -> do
  let tiff = tiledCmykTiff planar (cmykProfile 0.04) (w, h) ink
  Right (_, size, shown) <- framesOf defaultLimits wholeBox (InputBytes tiff)
  Right png <- prepareOne defaultLimits (InputBytes tiff) False (PrepareFile PreparePNG 1048576)
  Right prepared <- pure $ rgba8 <$> decodePng png
  (planar, size, mismatched shown, mismatched prepared) `shouldBe` (planar, (w, h), [], [])
  where
    (w, h) = (20, 4)
    ink x y c = [8 * x + 30 * y, 60 * y, 8 * (w - 1 - x) + 30 * y, 3 * x + 15 * y] !! c
    colour x y = [encodedSrgb (0.04 + 0.92 * fromIntegral ((255 - ink x y c) * (255 - ink x y 3)) / 65025) | c <- [0 .. 2]] <> [255]
    mismatched pixels = [(x, y) | y <- [0 .. h - 1], x <- [0 .. w - 1], not $ near (colour x y) (V.take 4 $ V.drop ((y * w + x) * 4) pixels)]

testCmykRgbProfiles :: IO ()
testCmykRgbProfiles = do
  displayP3 <- B.readFile "cbits/media-sandbox/compact-icc-profiles/profiles/DisplayP3-v4.icc"
  let jpeg = BL.toStrict $ encodeDirectJpegAtQualityWithMetadata 100 mempty $ generateImage (\_ _ -> PixelCMYK8 255 128 0 128) 16 16
      plain = [s * 128 `div` 255 | s <- [255, 128, 0]] <> [255]
  forM_ [input | icc <- [displayP3, linearTrc displayP3], input <- jpegWithIcc icc jpeg : [cmykTiff planar icc [0, 127, 255, 127] | planar <- [False, True]]] \input -> do
    forM_ [wholeBox, (3, 3)] \box -> do
      Right (_, frames) <- open defaultLimits (InputBytes input) box
      Right (pixels, _) <- readFrame frames PremultipliedRGBA (framesSize frames)
      closeFrames frames
      (box, framesProfile frames, V.take 4 pixels, near plain (V.take 4 pixels)) `shouldBe` (box, CPNone, V.take 4 pixels, True)
    Right png <- prepareOne defaultLimits (InputBytes input) False (PrepareFile PreparePNG 1048576)
    Right image <- pure $ decodePng png
    prepared <- openFrames png
    closeFrames prepared
    (framesProfile prepared, V.take 4 $ rgba8 image, near plain (V.take 4 $ rgba8 image)) `shouldBe` (CPNone, V.take 4 $ rgba8 image, True)

testOtherProfiles :: IO ()
testOtherProfiles = do
  rec709 <- B.readFile "cbits/media-sandbox/compact-icc-profiles/profiles/Rec709-v4.icc"
  adobeRgb <- B.readFile "cbits/media-sandbox/compact-icc-profiles/profiles/AdobeCompat-v4.icc"
  jpeg <- encodeRGB 100 Nothing $ generateImage (\_ _ -> PixelRGB8 128 128 128) 16 16
  frames <- openFrames $ jpegWithIcc rec709 jpeg
  framesProfile frames `shouldBe` CPNone
  Right (pixels, _) <- readFrame frames PremultipliedRGBA (16, 16)
  closeFrames frames
  near [140, 140, 140, 255] (V.take 4 pixels) `shouldBe` True
  wide <- openFrames $ jpegWithIcc adobeRgb jpeg
  framesProfile wide `shouldBe` CPDisplayP3
  closeFrames wide

testColourTables :: IO ()
testColourTables =
  forM_ profiles \name -> do
    icc <- B.readFile $ "cbits/media-sandbox/compact-icc-profiles/profiles" </> name
    measured <- colourTableError defaultLimits icc
    (name, measured) `shouldSatisfy` either (const False) (<= 1) . snd
  where
    profiles =
      [ "AdobeCompat-v4.icc",
        "AppleCompat-v4.icc",
        "ColorMatchCompat-v4.icc",
        "DCI-P3-v4.icc",
        "ProPhoto-v4.icc",
        "Rec2020-g24-v4.icc",
        "Rec2020-v4.icc",
        "Rec2020Compat-v4.icc",
        "Rec601NTSC-v4.icc",
        "Rec601PAL-v4.icc",
        "Rec709-v4.icc",
        "WideGamutCompat-v4.icc"
      ]

testGreyProfileOfColourMatrix :: IO ()
testGreyProfileOfColourMatrix = do
  rec709 <- B.readFile "cbits/media-sandbox/compact-icc-profiles/profiles/Rec709-v4.icc"
  jpeg <- encodeRGB 100 Nothing $ generateImage (\_ _ -> PixelRGB8 255 0 0) 16 16
  frames <- openFrames $ jpegWithIcc (B.take 16 rec709 <> "GRAY" <> B.drop 20 rec709) jpeg
  Right (pixels, _) <- readFrame frames PremultipliedRGBA (16, 16)
  closeFrames frames
  (V.take 4 pixels, near [179, 130, 35, 255] (V.take 4 pixels)) `shouldBe` (V.take 4 pixels, True)

testGreyProfileWithA2B :: IO ()
testGreyProfileWithA2B = do
  jpeg <- encodeRGB 100 Nothing $ generateImage (\_ _ -> PixelRGB8 128 32 224) 16 16
  Right plain <- pixelsOf jpeg
  Right pixels <- pixelsOf $ jpegWithIcc greyProfileWithA2B jpeg
  let level = encodedSrgb (fromIntegral (V.head plain) / 255)
      expected = [level, level, level, 255]
  (expected, V.take 4 pixels, and (zipWith (\e a -> abs (e - fromIntegral a) <= 1) expected (V.toList $ V.take 4 pixels)))
    `shouldBe` (expected, V.take 4 pixels, True)

greyProfileWithA2B :: ByteString
greyProfileWithA2B = header <> be 4 2 <> tag "kTRC" kTrcAt kTrc <> tag "A2B0" a2bAt a2b <> kTrc <> a2b
  where
    header = be 4 size <> be 4 0 <> be 4 0x02100000 <> "mntrGRAYXYZ " <> B.replicate 12 0 <> "acsp" <> B.replicate 28 0 <> foldMap (be 4) [0xF6D6, 0x10000, 0xD32D] <> B.replicate 48 0
    kTrc = "curv" <> be 4 0 <> be 4 0
    a2b =
      "mft2" <> be 4 0 <> B.pack [1, 3, 2, 0] <> foldMap (be 4) [0x10000, 0, 0, 0, 0x10000, 0, 0, 0, 0x10000] <> be 2 2 <> be 2 2
        <> foldMap (be 2) ([0, 65535] <> [0, 0, 0, 63189, 65535, 54060] <> concat (replicate 3 [0, 65535]))
    kTrcAt = 128 + 4 + 2 * 12
    a2bAt = kTrcAt + B.length kTrc
    size = a2bAt + B.length a2b
    tag name at bytes = name <> be 4 at <> be 4 (B.length bytes)

cmykProfile :: Double -> ByteString
cmykProfile cyanRed = header <> be 4 1 <> "A2B0" <> be 4 144 <> be 4 (B.length a2b) <> a2b
  where
    header = be 4 (144 + B.length a2b) <> be 4 0 <> be 4 0x02100000 <> "prtrCMYKXYZ " <> B.replicate 12 0 <> "acsp" <> B.replicate 28 0 <> foldMap (be 4) [0xF6D6, 0x10000, 0xD32D] <> B.replicate 48 0
    a2b =
      "mft2" <> be 4 0 <> B.pack [4, 3, 2, 0] <> foldMap (be 4) [0x10000, 0, 0, 0, 0x10000, 0, 0, 0, 0x10000] <> be 2 2 <> be 2 2
        <> foldMap (be 2) (concat (replicate 4 [0, 65535]) <> concatMap xyz [(c, m, y, k) | c <- [0, 1], m <- [0, 1], y <- [0, 1], k <- [0, 1]] <> concat (replicate 3 [0, 65535]))
    xyz (c, m, y, k) = [round $ 65535 * sum (zipWith (*) row [if (c, k) == (1, 0) then cyanRed else light c k, light m k, light y k]) | row <- srgbToXyzD50]
    light ink key = 0.04 + 0.92 * (1 - ink) * (1 - key)
    srgbToXyzD50 = [[0.4361, 0.3851, 0.1431], [0.2225, 0.7169, 0.0606], [0.0139, 0.0971, 0.7141]]

encodedSrgb :: Double -> Int
encodedSrgb y = round $ 255 * (if y <= 0.0031308 then 12.92 * y else 1.055 * y ** (1 / 2.4) - 0.055)

testTiffFloats :: IO ()
testTiffFloats = forM_ [(32, foldMap (le 4 . fromIntegral . castFloatToWord32) [0.25, 1.5, -1, 0.5]), (16, foldMap (le 2) [0x3400, 0x3E00, 0xBC00, 0x3800])] \(bits, values) -> do
  let tiff = tiffWith [(256, 3, 4), (257, 3, 1), (258, 3, bits), (259, 3, 1), (262, 3, 1), (273, 4, 134), (277, 3, 1), (278, 3, 1), (279, 4, B.length values), (339, 3, 3)] <> values
  pixelsOf tiff `shouldReturn` Right (V.fromList $ concatMap (\v -> [v, v, v, 255]) [64, 255, 0, 128])

testTiffFloatAlpha :: IO ()
testTiffFloatAlpha = do
  Right pixels <- pixelsOf $ rgbFloatTiff True Nothing [0.25, 0.5, 0.125, 0.5, 1, 0, 0, 1]
  (near [64, 128, 32, 128] (V.take 4 pixels), near [255, 0, 0, 255] (V.drop 4 pixels)) `shouldBe` (True, True)

testTiffFloatLinearSrgb :: IO ()
testTiffFloatLinearSrgb = do
  scRgb <- B.readFile "cbits/media-sandbox/compact-icc-profiles/profiles/scRGB-v2.icc"
  floatColours (rgbFloatTiff False (Just scRgb) [0.214, 1, 0]) `shouldReturn` (CPNone, True)

testTiffFloatDisplayP3 :: IO ()
testTiffFloatDisplayP3 = do
  displayP3 <- linearTrc <$> B.readFile "cbits/media-sandbox/compact-icc-profiles/profiles/DisplayP3-v4.icc"
  floatColours (rgbFloatTiff False (Just displayP3) [0.214, 1, 0]) `shouldReturn` (CPDisplayP3, True)

testTiffConvertedAfterReduction :: IO ()
testTiffConvertedAfterReduction = do
  scRgb <- B.readFile "cbits/media-sandbox/compact-icc-profiles/profiles/scRGB-v2.icc"
  let tiff = rgbTiff scRgb 2 [0, 0, 0, 255, 255, 255, 0, 0, 0, 255, 255, 255]
  Right (_, size, pixels) <- framesOf defaultLimits (1, 1) (InputBytes tiff)
  (size, near [188, 188, 188, 255] pixels) `shouldBe` ((1, 1), True)

testJpegConvertedAfterReduction :: IO ()
testJpegConvertedAfterReduction = do
  scRgb <- B.readFile "cbits/media-sandbox/compact-icc-profiles/profiles/scRGB-v2.icc"
  jpeg <- encodeRGB 100 Nothing $ generateImage (\x y -> if even (x `div` 8 + y `div` 8) then PixelRGB8 0 0 0 else PixelRGB8 255 255 255) 64 64
  Right (_, size, pixels) <- framesOf defaultLimits (1, 1) (InputBytes $ jpegWithIcc scRgb jpeg)
  (size, near [188, 188, 188, 255] pixels) `shouldBe` ((1, 1), True)

floatColours :: ByteString -> IO (ColourProfile, Bool)
floatColours tiff = do
  frames <- openFrames tiff
  Right (pixels, _) <- readFrame frames PremultipliedRGBA (1, 1)
  closeFrames frames
  pure (framesProfile frames, near [128, 255, 0, 255] pixels)

testScanLimit :: IO ()
testScanLimit = do
  jpeg <- encodeRGB 90 Nothing $ photo (32, 32)
  let sos = B.length $ fst $ B.breakSubstring "\xFF\xDA" jpeg
      scan = B.take (scanStart jpeg + scanLength (B.drop (scanStart jpeg) jpeg) - sos) $ B.drop sos jpeg
      scans n = B.take sos jpeg <> B.concat (replicate n scan) <> B.drop sos jpeg
  pixelsOf (scans 100) >>= (`shouldSatisfy` isRight)
  void <$> pixelsOf (scans 600) `shouldReturn` Left (FRefused "Progressive JPEG image has more than 500 scans")
  where
    scanLength s = length $ takeWhile (\i -> not (B.index s i == 0xFF && B.index s (i + 1) /= 0 && (B.index s (i + 1) < 0xD0 || B.index s (i + 1) > 0xD7))) [0 .. B.length s - 2]

near :: [Int] -> V.Vector Word8 -> Bool
near expected actual = length expected == V.length actual && and (zipWith (\e a -> abs (e - fromIntegral a) <= 4) expected (V.toList actual))

testLimits :: IO ()
testLimits = do
  let png = BL.toStrict $ encodePng $ generateImage (\x y -> PixelRGBA8 (fromIntegral x) (fromIntegral y) 0 255) 4096 4096
      canvas = BL.toStrict $ encodeGifImage (generateImage (\_ _ -> 0) 4096 4096 :: Image Pixel8)
      decoded l input = void <$> framesOf l wholeBox (InputBytes input)
  decoded defaultLimits {memoryMB = 16} png >>= (`shouldSatisfy` isRight)
  decoded defaultLimits {memoryMB = 16} canvas `shouldReturn` Left FTooLarge
  decoded defaultLimits {memoryMB = 512} canvas >>= (`shouldSatisfy` isRight)
  progressive <- encodeRGB 90 Nothing $ generateImage (\x y -> PixelRGB8 (fromIntegral x) (fromIntegral y) (fromIntegral $ x + y)) 3000 1500
  decoded defaultLimits {memoryMB = 8} progressive `shouldReturn` Left FTooLarge
  decoded defaultLimits {memoryMB = 512} progressive >>= (`shouldSatisfy` isRight)
  decoded defaultLimits {memoryMB = 1} png `shouldReturn` Left FTooLarge
  forM_ [(0, 1), (1, 0), (2 ^ (32 :: Int), 1)] \b -> void <$> framesOf defaultLimits b (InputBytes png) `shouldReturn` Left (FRefused "invalid picture box")
  jpeg <- B.readFile $ jpegDir </> "testorig.jpg"
  decoded defaultLimits {maxPixels = maxBound} (jpegOfSize (37838, 37838) jpeg) `shouldReturn` Left FTooLarge
  let gif = BL.toStrict $ encodeGifImage (generateImage (\_ _ -> 0) 2 2 :: Image Pixel8)
  headerOf defaultLimits (InputBytes $ B.take 6 gif <> le 2 16385 <> B.drop 8 gif) `shouldReturn` Left FTooLarge
  fmap (\(header, _, _) -> header) <$> framesOf defaultLimits wholeBox (InputBytes jpeg) `shouldReturn` Right (ImageHeader JPEG 227 149 1 1 1)

testHeaderMemory :: IO ()
testHeaderMemory = do
  jpeg <- encodeRGB 20 Nothing $ photo (400, 300)
  sent <- B.readFile "tests/fixtures/test.jpg"
  logo <- B.readFile "tests/fixtures/logo-large-rgba.png"
  lossless <- B.readFile "cbits/media-sandbox/libwebp/webp_js/test_webp_wasm.webp"
  webp <- B.readFile "cbits/media-sandbox/libwebp/examples/test.webp"
  let exif = B.take 2 jpeg <> "\xFF\xE1" <> be 2 (65534 - B.length jpeg) <> "Exif\0\0" <> B.replicate (65526 - B.length jpeg) 0 <> B.drop 2 jpeg
      gifs = [g | side <- [400, 396 .. 8], let g = BL.toStrict $ encodeGifImage (pixelMap (\(PixelRGB8 r _ _) -> r) (noise (side, side))), B.length g <= 65536]
      inputs = [exif, BL.toStrict $ encodeBitmap $ photo (128, 170), B.take 65536 lossless, webp, B.take 16384 sent, B.take 16384 logo] <> take 1 gifs
      markers = B.take 2 jpeg <> B.concat (replicate 14000 "\xFF\xE1\0\2") <> B.drop 2 jpeg
  (length inputs, all ((<= 65536) . B.length) inputs) `shouldBe` (7, True)
  forM_ inputs \input -> headerOf defaultLimits (InputBytes input) >>= (`shouldSatisfy` isRight)
  B.length markers `shouldSatisfy` (<= 65536)
  headerOf defaultLimits (InputBytes markers) `shouldReturn` Left FTooLarge

testTraps :: IO ()
testTraps = do
  loadSandboxByte small 0 `shouldReturn` Right 0
  loadSandboxByte small maxBound `shouldReturn` Left (FRefused "sandbox trap 1")
  treeSandbox small 200 `shouldReturn` Left (FRefused "sandbox trap 10")
  let png = BL.toStrict $ encodePng (generateImage (\_ _ -> 0) 16 16 :: Image Pixel8)
  trapAfterFailures small (flipByte 0 png) `shouldReturn` Left (FRefused "sandbox trap 1")
  where
    small = defaultLimits {memoryMB = 16}

testModuleOutputChecks :: IO ()
testModuleOutputChecks = do
  header [0, 1, 100, 200, 1, 1, 1] "" `shouldReturn` Right (ImageHeader JPEG 100 200 1 1 1)
  header [0, 4, 100, 200, 3, 0, 1] "" `shouldReturn` Right (ImageHeader GIF 100 200 3 0 1)
  header [0, 6, 100, 200, 1, 1, 8] "" `shouldReturn` Right (ImageHeader TIFF 100 200 1 1 8)
  header [at + 28, #{const FORMAT_UNSUPPORTED}, 1, 1, 1, 1, 1] "unsupported image format\0" `shouldReturn` Left FUnsupported
  header [at + 28, #{const FORMAT_UNKNOWN}, 1, 1, 1, 1, 1] "unsupported image format\0" `shouldReturn` Left (FUnknownFormat "unsupported image format")
  header [at + 28, 1, 1, 1, 1, 1, 1] "no image in JPEG\0" `shouldReturn` Left (FRefused "no image in JPEG")
  forM_ [[0, 0, 1, 1, 1, 1, 1], [0, 7, 1, 1, 1, 1, 1], [0, 3, 0, 1, 1, 1, 1], [0, 3, 65536, 1, 1, 1, 1], [0, 4, 1, 1, 0, 1, 1], [0, 4, 1, 1, 3, 65537, 1], [0, 1, 1, 1, 1, 1, 0], [0, 1, 1, 1, 1, 1, 9], [maxBound, 1, 1, 1, 1, 1, 1], [at + 28, 1, 1, 1, 1, 1, 1], [at + 28, 0, 1, 1, 1, 1, 1]] \fields ->
    header fields "\0" `shouldReturn` Left (FRefused "invalid sandbox output")
  headerAfter [#{const FORMAT_UNSUPPORTED}, #{const FORMAT_JPEG}] [at + 28, #{const FORMAT_UNSUPPORTED}, 1, 1, 1, 1, 1] "unsupported image format\0" `shouldReturn` Left FUnsupported
  forM_
    [ ([], [0, 1, 100, 200, 1, 1, 1], ""),
      ([#{const FORMAT_PNG}], [0, 1, 100, 200, 1, 1, 1], ""),
      ([#{const FORMAT_JPEG}], [at + 28, #{const FORMAT_UNSUPPORTED}, 1, 1, 1, 1, 1], "unsupported image format\0"),
      ([#{const FORMAT_JPEG}, #{const FORMAT_UNSUPPORTED}], [at + 28, #{const FORMAT_UNSUPPORTED}, 1, 1, 1, 1, 1], "unsupported image format\0"),
      ([#{const FORMAT_JPEG}], [at + 28, #{const FORMAT_UNKNOWN}, 1, 1, 1, 1, 1], "unsupported image format\0"),
      ([], [at + 28, #{const FORMAT_UNSUPPORTED}, 1, 1, 1, 1, 1], "unsupported image format\0")
    ]
    \(formats, fields, text) -> headerAfter formats fields text `shouldReturn` Left (FRefused "invalid sandbox output")
  forM_ [[0, 0, 0, 2, 3], [0, 1, 1, 1, 1]] \fields -> start fields "" `shouldReturn` Right ()
  forM_ [[0, 2, 0, 2, 3], [0, 0, 2, 2, 3], [maxBound, 0, 0, 2, 3], [0, 0, 0, 3, 3], [0, 0, 0, 2, 0]] \fields -> start fields "\0" `shouldReturn` Left (FRefused "invalid sandbox output")
  frame (2, 3) [0, 2, 3, pixels, 40] "" `shouldReturn` Right ()
  forM_ [((2, 3), [0, 3, 3, pixels, 40]), ((2, 3), [0, 2, 3, maxBound - 8, 40]), ((2, 3), [0, 2, 3, pixels, 16777216]), ((2, 3), [maxBound, 2, 3, pixels, 40])] \(size, fields) ->
    frame size fields "\0" `shouldReturn` Left (FRefused "invalid sandbox output")
  prepared 1 [0, 1, 0, 1, out, 16, 0, 0, 0, 0] jpeg `shouldReturn` Right (16, "")
  prepared 1 [0, 1, 0, 2, out, 8, 0, 0, 0, 0] png `shouldReturn` Right (8, "")
  uris [0, 2, 0, 1, out, 4, 0, 1, out, 6] `shouldReturn` Right (4, "")
  uris [0, 2, 0, 1, out, 4, 0, 1, out, 7] `shouldReturn` Left (FRefused "invalid sandbox output")
  prepared 1 [0, 1, out, 0, 0, 0, 0, 0, 0, 0] "picture too large\0" `shouldReturn` Right (0, "picture too large")
  prepared 1 [out, 1, 0, 0, 0, 0, 0, 0, 0, 0] "no image in JPEG\0" `shouldReturn` Left (FRefused "no image in JPEG")
  forM_
    [ [0, 2, 0, 1, out, 4, 0, 1, out, 4],
      [0, 1, 0, 0, out, 4, 0, 0, 0, 0],
      [0, 1, 0, 3, out, 4, 0, 0, 0, 0],
      [0, 1, 0, 1, out, 0, 0, 0, 0, 0],
      [0, 1, 0, 1, out, 17, 0, 0, 0, 0],
      [0, 1, 0, 1, maxBound - 8, 4, 0, 0, 0, 0],
      [0, 1, 0, 2, out, 8, 0, 0, 0, 0],
      [0, 1, maxBound, 0, 0, 0, 0, 0, 0, 0]
    ]
    \fields -> prepared 1 fields jpeg `shouldReturn` Left (FRefused "invalid sandbox output")
  where
    small = defaultLimits {memoryMB = 16}
    at = 65536
    pixels = at + 64
    out = at + 40
    jpeg = "\xFF\xD8\xFF" <> B.replicate 29 0
    png = "\x89PNG\r\n\x1a\n"
    header fields = headerAfter [fields !! 1] fields
    headerAfter formats fields text = readSandboxHeader small at (words32 fields <> text) formats
    start fields text = readSandboxStart small #{const FORMAT_JPEG} (2, 3) 1 (2, 3) #{const PLAYBACK_STILL} at (words32 fields <> text)
    frame size fields text = readSandboxFrame small size at (words32 fields <> text)
    prepared count fields bytes = readSandboxPrepared small count 16 at (words32 fields <> bytes)
    uris fields = readSandboxPrepared small 2 30 at (words32 fields <> jpeg)
    words32 = foldMap (le 4 . fromIntegral)

testFrameBoxes :: IO ()
testFrameBoxes =
  forM_
    [ (jpeg, still, (40, 60), 1, (2, 3), (2, 3), True),
      (jpeg, still, (40, 60), 1, (2, 3), (3, 3), False),
      (jpeg, still, (40, 60), 1, (2, 3), (2, 4), False),
      (jpeg, still, (40, 60), 6, (3, 2), (3, 2), True),
      (jpeg, still, (40, 60), 6, (2, 3), (3, 2), False),
      (jpeg, animation, (40, 60), 1, (2, 3), (3, 3), False),
      (gif, animation, (40, 60), 1, (2, 3), (3, 3), False),
      (webp, still, (40, 60), 1, (2, 3), (2, 3), True),
      (webp, still, (40, 60), 1, (2, 3), (3, 3), False),
      (webp, still, (40, 60), 6, (3, 2), (3, 2), True),
      (webp, still, (40, 60), 6, (3, 2), (3, 3), False),
      (webp, still, (1024, 60), 1, (2, 3), (4, 3), True),
      (webp, still, (1024, 60), 1, (2, 3), (5, 3), False),
      (webp, animation, (40, 60), 1, (2, 3), (3, 3), False)
    ]
    \(kind, playback, sides, rotation, box, (w, h), accepted) -> do
      started <- readSandboxStart defaultLimits {memoryMB = 16} kind sides rotation box playback 65536 (foldMap (le 4 . fromIntegral) ([0, 0, 0, w, h] :: [Word32]))
      (kind, playback, sides, rotation, box, (w, h), isRight started) `shouldBe` (kind, playback, sides, rotation, box, (w, h), accepted)
  where
    (jpeg, gif, webp) = (#{const FORMAT_JPEG}, #{const FORMAT_GIF}, #{const FORMAT_WEBP}) :: (Word32, Word32, Word32)
    (still, animation) = (#{const PLAYBACK_STILL}, #{const PLAYBACK_ANIMATION}) :: (Word32, Word32)

testStripChecks :: IO ()
testStripChecks = do
  forM_ [(o, pixelFormat) | o <- [1 .. 8], pixelFormat <- [PremultipliedRGBA, PremultipliedBGRA]] \(o, pixelFormat) ->
    (o, pixelFormat,) <$> writeRows o pixelFormat True [(0, 2), (2, 1)]
      `shouldReturn` (o, pixelFormat, Right $ (if pixelFormat == PremultipliedBGRA then swapRedBlue else id) $ orientedSource o)
  forM_ [(True, [(1, 1)]), (True, [(0, 1), (0, 1)]), (True, [(0, 0)]), (True, [(0, 4)]), (True, [(1, 3)]), (True, [(0, 2)]), (False, [(0, 3)])] \(still, strips) ->
    (still, strips,) <$> writeRows 1 PremultipliedRGBA still strips `shouldReturn` (still, strips, Left (FRefused "invalid sandbox output"))
  writeStrips 1 PremultipliedRGBA True [(maxBound - 8, 0, 1)] `shouldReturn` Left (FRefused "invalid sandbox output")
  where
    (w, h) = (5, 3)
    at = 65536
    source = B.pack [fromIntegral (i * 4 + c) | i <- [0 .. w * h - 1], c <- [0 .. 3 :: Int]]
    writeRows :: Int -> PixelFormat -> Bool -> [(Int, Int)] -> IO (Either Failure (V.Vector Word8))
    writeRows orientation pixelFormat still strips = writeStrips orientation pixelFormat still [(at + 64 + fromIntegral (y * w * 4), fromIntegral y, fromIntegral n) | (y, n) <- strips]
    writeStrips :: Int -> PixelFormat -> Bool -> [(Word32, Word32, Word32)] -> IO (Either Failure (V.Vector Word8))
    writeStrips orientation pixelFormat still strips = do
      let (fw, fh) = if orientation >= 5 then (h, w) else (w, h)
          bytes = foldMap (le 4) [0, fw, fh, 0, 0] <> B.replicate 44 0 <> source
      buffer <- VM.replicate (fw * fh * 4) 0
      r <- BU.unsafeUseAsCStringLen bytes \(buf, len) -> withArrayLen (concatMap (\(a, y, n) -> [a, y, n]) strips) \count stripsPtr -> VM.unsafeWith buffer \pixels ->
        testCall defaultLimits {memoryMB = 16} \l message ->
          sandboxWriteRows l (fromIntegral w) (fromIntegral h) (fromIntegral orientation) (pixelCode pixelFormat) (if still then 1 else 0) at (castPtr buf) (fromIntegral len) stripsPtr (fromIntegral $ count `div` 3) pixels (fromIntegral $ fw * 4) message
      written <- V.freeze buffer
      pure $ written <$ r
    pixelCode :: PixelFormat -> Word32
    pixelCode = \case
      PremultipliedRGBA -> #{const PIXELS_RGBA}
      PremultipliedBGRA -> #{const PIXELS_BGRA}
    orientedSource :: Int -> V.Vector Word8
    orientedSource orientation =
      let (ow, oh) = if orientation >= 5 then (h, w) else (w, h)
       in V.fromList [B.index source ((sy * w + sx) * 4 + c) | y <- [0 .. oh - 1], x <- [0 .. ow - 1], let (sx, sy) = sourceOf orientation x y, c <- [0 .. 3]]
    sourceOf :: Int -> Int -> Int -> (Int, Int)
    sourceOf orientation x y = case orientation of
      2 -> (w - 1 - x, y)
      3 -> (w - 1 - x, h - 1 - y)
      4 -> (x, h - 1 - y)
      5 -> (y, x)
      6 -> (y, h - 1 - x)
      7 -> (w - 1 - y, h - 1 - x)
      8 -> (w - 1 - y, x)
      _ -> (x, y)

testNeverEnding :: IO ()
testNeverEnding = do
  (deadline, t1) <- timed $ spinSandbox defaultLimits {displayTime = fixed 100}
  deadline `shouldBe` Left (FRefused "deadline exceeded")
  t1 `shouldSatisfy` \t -> t >= 0.1 * deadlineFactor && t < 1
  (recursionDeadline, t2) <- timed $ treeSandbox defaultLimits {displayTime = fixed 100} 30
  recursionDeadline `shouldBe` Left (FRefused "deadline exceeded")
  t2 `shouldSatisfy` \t -> t >= 0.1 * deadlineFactor && t < 1

testHeaderDeadline :: IO ()
testHeaderDeadline = do
  (small, t1) <- timed $ headerSpin 65536
  small `shouldBe` Left (FRefused "deadline exceeded")
  t1 `shouldSatisfy` \t -> t >= 0.05 * deadlineFactor && t < 1
  (large, t2) <- timed $ headerSpin 65537
  large `shouldBe` Left (FRefused "deadline exceeded")
  t2 `shouldSatisfy` \t -> t >= 2 * deadlineFactor && t < 2 * deadlineFactor + 1
  header <- headerOf defaultLimits (InputBytes bmp)
  (slowRead, t3) <- timed $ headerOf defaultLimits $ readerInput bmp \offset p n -> threadDelay 200000 >> bytesReader bmp offset p n
  slowRead `shouldBe` header
  t3 `shouldSatisfy` (>= 0.2)
  (stalled, t4) <- timed $ headerOf defaultLimits {displayTime = fixed 1000} $ readerInput bmp \offset p n -> threadDelay (round $ 1500000 * deadlineFactor) >> bytesReader bmp offset p n
  stalled `shouldBe` Left (FRefused "deadline exceeded")
  t4 `shouldSatisfy` \t -> t >= 1.5 * deadlineFactor && t < 1.5 * deadlineFactor + 1
  (busyRead, t5) <- timed $ headerOf defaultLimits $ readerInput bmp \offset p n -> busyFor 200000000 >> bytesReader bmp offset p n
  busyRead `shouldBe` header
  t5 `shouldSatisfy` (>= 0.2)
  when (os == "linux") do
    sandboxCrowdOneCpu 2 `shouldReturn` 0
    (starved, t6) <- timed $ headerSpin 65536
    sandboxEndCrowd
    starved `shouldBe` Left (FRefused "deadline exceeded")
    t6 `shouldSatisfy` \t -> t >= 0.1 * deadlineFactor && t < 1
  where
    headerSpin size = testCallAs CallHeader defaultLimits {displayTime = fixed 2000} \l -> sandboxSpin l size
    bmp = BL.toStrict $ encodeBitmap $ photo (37, 23)
    busyFor ns = sandboxNowNs >>= \start -> let spin = sandboxNowNs >>= \now -> when (now - start < ns) spin in spin

testCallDeadlines :: IO ()
testCallDeadlines = do
  jpeg <- encodeRGB 90 Nothing $ photo (37, 23)
  let limits = defaultLimits {displayTime = TimeLimit 300 20 600, prepareTime = TimeLimit 700 40 1500}
  forM_ [(CallDisplay, [300, 500, 600]), (CallPrepare, [700, 1100, 1500])] \(call, deadlines) -> forM_ (zip [jpeg, jpegOfSize (4000, 2500) jpeg, jpegOfSize (16000, 16000) jpeg] deadlines) \(input, ms) ->
    withSession call limits (InputBytes input) (\session _ _ stepMs _ _ -> round stepMs <$ liftIO (finalizeForeignPtr session)) `shouldReturn` Right (ms :: Int)
  (prepareSpin, t) <- timed $ testCallAs CallPrepare limits \l -> sandboxSpin l 0
  prepareSpin `shouldBe` Left (FRefused "deadline exceeded")
  t `shouldSatisfy` \s -> s >= 0.7 * deadlineFactor && s < 1.6

testDeadlinesOfConcurrentCalls :: IO ()
testDeadlinesOfConcurrentCalls = do
  capabilities <- getNumCapabilities
  calls <- forM [1 .. max 2 (min 8 capabilities)] \i -> do
    done <- newEmptyMVar
    let timeout = 50 * i
    _ <- forkIO $ putMVar done . (timeout,) =<< timed (spinSandbox defaultLimits {displayTime = fixed $ fromIntegral timeout})
    pure done
  forM_ calls \done -> do
    (timeout, (status, t)) <- takeMVar done
    let deadline = fromIntegral timeout / 1000 * deadlineFactor
    status `shouldBe` Left (FRefused "deadline exceeded")
    t `shouldSatisfy` \s -> s >= deadline && s < deadline + 0.9

testWaitingCalls :: IO ()
testWaitingCalls = do
  origin <- sandboxNowNs
  calls <- replicateM 8 do
    done <- newEmptyMVar
    _ <- forkIO $ putMVar done =<< spanned origin (spinSandbox defaultLimits {displayTime = fixed 200})
    pure done
  results <- mapM takeMVar calls
  map fst results `shouldBe` replicate 8 (Left (FRefused "deadline exceeded"))
  let spans = map snd results
  (sort (map (uncurry subtract) spans), spans) `shouldSatisfy` \(ts, _) -> all (< 0.4 * deadlineFactor) (take 4 ts) && all (>= 0.35 * deadlineFactor) (drop 4 ts)
  where
    spanned origin action = do
      begin <- sandboxNowNs
      result <- action
      end <- sandboxNowNs
      pure (result, (seconds begin, seconds end))
      where
        seconds t = fromIntegral (t - origin) / 1e9 :: Double

testDeadlineFromItsHostThread :: IO ()
testDeadlineFromItsHostThread = do
  inCall <- newEmptyMVar
  result <- testCall defaultLimits {displayTime = fixed 200} \l message -> do
    threadDelay 300000
    (status, t) <- timed $ sandboxSpin l 0 message
    status <$ putMVar inCall t
  result `shouldBe` Left (FRefused "deadline exceeded")
  takeMVar inCall >>= (`shouldSatisfy` \t -> t >= 0.2 * deadlineFactor && t < 1.1)

testDisplayBesidePrepares :: IO ()
testDisplayBesidePrepares = do
  jpeg <- B.readFile $ jpegDir </> "testorig.jpg"
  entered <- newEmptyMVar
  release <- newEmptyMVar
  count <- newIORef (0 :: Int)
  results <- replicateM 4 do
    first <- newIORef True
    let blocked = readerInput jpeg \offset p n -> do
          isFirst <- atomicModifyIORef' first (False,)
          when isFirst do
            atomicModifyIORef' count \c -> (c + 1, ())
            putMVar entered ()
            readMVar release
          bytesReader jpeg offset p n
    done <- newEmptyMVar
    _ <- forkIO $ putMVar done =<< prepare defaultLimits blocked displayBox False (const [PrepareFile PrepareAuto 261120])
    pure done
  replicateM_ 2 $ takeMVar entered
  shown <- newEmptyMVar
  _ <- forkIO do
    frames <- openFrames jpeg
    putMVar shown =<< fmap snd <$> readFrame frames PremultipliedRGBA (framesSize frames)
    closeFrames frames
  beside <- T.timeout 10000000 $ takeMVar shown
  running <- readIORef count
  putMVar release ()
  replicateM_ 2 $ takeMVar entered
  beside `shouldBe` Just (Right 0)
  running `shouldBe` 2
  mapM takeMVar results >>= (`shouldSatisfy` all isRight)

testSmallBesideLarge :: IO ()
testSmallBesideLarge = do
  large <- B.readFile "tests/fixtures/test.jpg"
  small <- B.readFile $ jpegDir </> "testorig.jpg"
  entered <- newEmptyMVar
  release <- newEmptyMVar
  count <- newIORef (0 :: Int)
  results <- replicateM 4 do
    first <- newIORef True
    let blocked = readerInput large \offset p n -> do
          isFirst <- atomicModifyIORef' first (False,)
          when isFirst do
            atomicModifyIORef' count \c -> (c + 1, ())
            putMVar entered ()
            readMVar release
          bytesReader large offset p n
    done <- newEmptyMVar
    _ <- forkIO $ putMVar done =<< framesOf defaultLimits wholeBox blocked
    pure done
  replicateM_ 3 $ takeMVar entered
  shown <- newEmptyMVar
  _ <- forkIO $ putMVar shown =<< pixelsOf small
  beside <- T.timeout 10000000 $ takeMVar shown
  running <- readIORef count
  putMVar release ()
  takeMVar entered
  fmap isRight beside `shouldBe` Just True
  running `shouldBe` 3
  mapM takeMVar results >>= (`shouldSatisfy` all isRight)

testHeaderBesideDecodes :: IO ()
testHeaderBesideDecodes = do
  small <- B.readFile $ jpegDir </> "testorig.jpg"
  sent <- B.readFile "tests/fixtures/test.jpg"
  uri <- either fail pure =<< prepareOne defaultLimits (InputBytes sent) False (PrepareDataUri 14000)
  preview <- either fail pure $ B64.decode $ B.drop 8 $ snd $ B.breakSubstring ";base64," uri
  idle <- sort <$> replicateM 21 (snd <$> timed (openHeader defaultLimits (InputBytes preview)))
  entered <- newEmptyMVar
  release <- newEmptyMVar
  results <- replicateM 4 do
    first <- newIORef True
    let blocked = readerInput small \offset p n -> do
          isFirst <- atomicModifyIORef' first (False,)
          when isFirst do
            putMVar entered ()
            readMVar release
          bytesReader small offset p n
    done <- newEmptyMVar
    _ <- forkIO $ putMVar done =<< framesOf defaultLimits wholeBox blocked
    pure done
  replicateM_ 4 $ takeMVar entered
  fifth <- newEmptyMVar
  _ <- forkIO $ putMVar fifth =<< pixelsOf small
  threadDelay 100000
  headerRead <- newEmptyMVar
  _ <- forkIO $ putMVar headerRead =<< timed (openHeader defaultLimits (InputBytes preview))
  beside <- T.timeout 10000000 $ takeMVar headerRead
  fifthWaited <- isEmptyMVar fifth
  putMVar release ()
  putStrLn $
    "Header read of a preview of " <> show (B.length preview) <> " bytes, a data URI of " <> show (B.length uri) <> " characters: "
      <> ms (idle !! 10) <> " ms alone, the median of 21; " <> maybe "no result" (ms . snd) beside <> " ms beside four decodes"
  fmap (isRight . fst) beside `shouldBe` Just True
  fmap ((< 0.05) . snd) beside `shouldBe` Just True
  fifthWaited `shouldBe` True
  mapM takeMVar results >>= (`shouldSatisfy` all isRight)
  takeMVar fifth >>= (`shouldSatisfy` isRight)
  where
    ms s = show (fromIntegral (round (s * 10000) :: Int) / 10 :: Double)

testPickedCallsOneAtATime :: IO ()
testPickedCallsOneAtATime = do
  jpeg <- B.readFile $ jpegDir </> "testorig.jpg"
  (_, still) <- either (fail . show) pure =<< open pickedTest (InputBytes jpeg) wholeBox
  entered <- newEmptyMVar
  release <- newEmptyMVar
  first <- newIORef True
  let blocked = readerInput jpeg \offset p n -> do
        isFirst <- atomicModifyIORef' first (False,)
        when isFirst do
          putMVar entered ()
          readMVar release
        bytesReader jpeg offset p n
  held <- forked $ prepare pickedTest blocked displayBox False (const [PrepareFile PrepareAuto 261120])
  T.timeout 10000000 (takeMVar entered) `shouldReturn` Just ()
  opened <- forked $ framesOf pickedTest wholeBox (InputBytes jpeg)
  frame <- forked $ readFrame still PremultipliedRGBA (framesSize still)
  shown <- forked $ framesOf defaultLimits wholeBox (InputBytes jpeg)
  beside <- T.timeout 10000000 $ takeMVar shown
  openWaited <- isNothing <$> T.timeout 1000000 (readMVar opened)
  frameWaited <- isEmptyMVar frame
  putMVar release ()
  done <- T.timeout 10000000 $ (,,) <$> takeMVar held <*> takeMVar opened <*> takeMVar frame
  fmap isRight beside `shouldBe` Just True
  (openWaited, frameWaited) `shouldBe` (True, True)
  fmap (\(p, o, f) -> (isRight p, isRight o, snd <$> f)) done `shouldBe` Just (True, True, Right 0)
  where
    forked action = do
      result <- newEmptyMVar
      _ <- forkIO $ putMVar result =<< action
      pure result

testDeadlineInReadCallback :: IO ()
testDeadlineInReadCallback = do
  png <- B.readFile $ pngDir </> "basn2c08.png"
  let slow = readerInput png \offset p n -> threadDelay 300000 >> bytesReader png offset p n
  (result, t) <- timed $ framesOf defaultLimits {displayTime = fixed 100} wholeBox slow
  void result `shouldBe` Left (FRefused "deadline exceeded")
  t `shouldSatisfy` \s -> s >= 0.3 && s < 1.2

testGrowthDeadline :: IO ()
testGrowthDeadline = do
  growSandbox defaultLimits {memoryMB = 16, displayTime = fixed 600000} 0 >>= (`shouldSatisfy` isRight)
  growSandbox defaultLimits {memoryMB = 1024, displayTime = fixed 1} 0 `shouldReturn` Left (FRefused "deadline exceeded")

testCallsWithoutDeadline :: IO ()
testCallsWithoutDeadline = do
  jpeg <- B.readFile $ jpegDir </> "testorig.jpg"
  let unlimited = defaultLimits {displayTime = fixed 0, prepareTime = fixed 0}
  void <$> open unlimited (InputBytes jpeg) wholeBox `shouldReturn` Left (FRefused "invalid argument")
  void <$> prepare unlimited (InputBytes jpeg) displayBox False (const [PrepareFile PrepareAuto 261120]) `shouldReturn` Left (FRefused "invalid argument")

testSlowPhoneFactor :: IO ()
testSlowPhoneFactor =
  forM_ [(CallHeader, previewLimits, 50), (CallHeader, othersLimits, 1000), (CallHeader, pickedLimits, 2000), (CallPrepare, previewLimits, 50), (CallPrepare, othersLimits, 2000), (CallPrepare, pickedLimits, 4000)] \(call, limits, ms) ->
    (ms,) <$> withCallLimits call limits (\l -> (,) <$> #{peek sandbox_limits, timeout_ns} l <*> #{peek sandbox_limits, header_cpu_ns} l) `shouldReturn` (ms, (nanoseconds ms, nanoseconds 50))
  where
    nanoseconds :: Double -> Word64
    nanoseconds ms = round $ ms * 1000000 * deadlineFactor

testReplacedHandlers :: IO ()
testReplacedHandlers = do
  forM_ [0, 1, 2] \replaced -> (replaced,) <$> loadSandboxReplaced small replaced `shouldReturn` (replaced, Left (FTransient "signal handler replaced"))
  loadSandboxByte small 0 `shouldReturn` Right 0
  where
    small = defaultLimits {memoryMB = 16}

testDecodesUnderSignals :: IO ()
testDecodesUnderSignals = do
  jpeg <- B.readFile $ jpegDir </> "testorig.jpg"
  expected <- pixelsOf jpeg
  warm <- replicateM 4 do
    done <- newEmptyMVar
    _ <- forkIO $ putMVar done =<< pixelsOf jpeg
    pure done
  mapM_ takeMVar warm
  sent <- newEmptyMVar
  _ <- forkOS $ putMVar sent =<< sandboxSignalWorkers 2000
  results <- replicateM 4 do
    done <- newEmptyMVar
    _ <- forkIO $ putMVar done =<< decodeWhileSending sent (pixelsOf jpeg) expected 0
    pure done
  decoded <- mapM takeMVar results
  signals <- takeMVar sent
  (all snd decoded, sum (map fst decoded) > 0, signals > 0) `shouldBe` (True, True, True)
  where
    decodeWhileSending sent decode expected n =
      isEmptyMVar sent >>= \sending ->
        if not sending
          then pure (n :: Int, True)
          else decode >>= \r -> if r == expected then decodeWhileSending sent decode expected (n + 1) else pure (n, False)

testWorkerNotStored :: IO ()
testWorkerNotStored = do
  failNextWorkerSet
  loadSandboxByte small 0 `shouldReturn` Left (FTransient "out of memory")
  loadSandboxByte small 0 `shouldReturn` Right 0
  where
    small = defaultLimits {memoryMB = 16}

testCallerPriority :: IO ()
testCallerPriority = do
  Right (base, first, worker, _) <- onOwnThread $ callPriority 0
  first `shouldBe` base
  Right (raised, second, sameWorker, lowered) <- onOwnThread $ callPriority 10
  (sameWorker, second) `shouldBe` (worker, raised)
  Right (_, third, lastWorker, _) <- onOwnThread $ callPriority 0
  lastWorker `shouldBe` worker
  if lowered
    then third `shouldBe` base
    else putStrLn $ "A thread may not lower its nice here, so the host thread stays at " <> show third <> " after the call from nice " <> show base
  where
    onOwnThread action = do
      done <- newEmptyMVar
      _ <- forkOS $ putMVar done =<< action
      takeMVar done
    callPriority :: CInt -> IO (Either Failure (CInt, CInt, CInt, Bool))
    callPriority raise = with 0 \caller -> with 0 \nice -> with 0 \tid -> with 0 \lowered -> do
      r <- testCall defaultLimits {memoryMB = 16} \l message -> sandboxCallPriority l raise caller nice tid lowered message
      traverse (const $ (,,,) <$> peek caller <*> peek nice <*> peek tid <*> ((/= 0) <$> peek lowered)) r

testConcurrent :: IO ()
testConcurrent = do
  inputs <- mapM B.readFile . take 8 =<< testFiles pngDir ".png"
  expected <- mapM pixelsOf inputs
  results <- replicateM 8 do
    done <- newEmptyMVar
    _ <- forkIO $ putMVar done =<< forM [1 :: Int .. 40] \i ->
      if even i
        then (== Left (FRefused "sandbox trap 1")) <$> loadSandboxByte defaultLimits {memoryMB = 16} maxBound
        else (== expected) <$> mapM pixelsOf inputs
    pure done
  forM_ results \done -> takeMVar done >>= (`shouldBe` True) . and

testTruncSat :: IO ()
testTruncSat = do
  let lanes = [0 / 0, -(0 / 0), -1 / 0, -2147483648, -1, -0.5, -0, 0, 1.5, 2147483520, 2147483648, 3e9, 4294967040, 4294967296, 1e10, 1 / 0] :: [Float]
  truncated <- withArrayLen lanes \n p -> allocaArray n \q -> truncSatLanes p q (fromIntegral n) >> peekArray n q
  truncated `shouldBe` [0, 0, 0, 0, 0, 0, 0, 0, 1, 2147483520, 2147483648, 3000000000, 4294967040, 4294967295, 4294967295, 4294967295]

testStillFrames :: IO ()
testStillFrames = do
  jpeg <- B.readFile $ jpegDir </> "testorig.jpg"
  pngs <- mapM (B.readFile . (pngDir </>)) ["basn6a08.png", "basn2c08.png", "basn0g08.png", "tbrn2c08.png", "basn2c16.png", "basn3p08.png", "basi2c08.png"]
  webp <- B.readFile "cbits/media-sandbox/libwebp/examples/test.webp"
  let inputs = jpeg : pngs <> [BL.toStrict $ encodeBitmap $ photo (37, 23), BL.toStrict $ encodeTiff $ photo (37, 23), webp]
  forM_ inputs \input -> do
    header <- either (fail . show) pure =<< headerOf defaultLimits (InputBytes input)
    forM_ [id, halve] \scale -> do
      let size = scale $ headerSize header
      (_, frames) <- either (fail . show) pure =<< open defaultLimits (InputBytes input) size
      framesSize frames `shouldBe` size
      framesHeader frames `shouldBe` header
      framesProfile frames `shouldBe` CPNone
      rgba <- readFrame frames PremultipliedRGBA size
      readFrame frames PremultipliedRGBA size `shouldReturn` Left (FRefused "image is closed")
      closeFrames frames
      (_, again) <- either (fail . show) pure =<< open defaultLimits (InputBytes input) size
      bgra <- readFrame again PremultipliedBGRA size
      closeFrames again
      (_, short) <- either (fail . show) pure =<< open defaultLimits (InputBytes input) size
      fmap snd <$> readFrame short PremultipliedRGBA (fst size, snd size - 1) `shouldReturn` Left (FRefused "invalid argument")
      closeFrames short
      (_, padded) <- either (fail . show) pure =<< open defaultLimits (InputBytes input) size
      readPaddedFrame padded size 12 `shouldReturn` ((,V.replicate (snd size * 12) 0xA5) . fst <$> rgba)
      closeFrames padded
      fmap snd rgba `shouldBe` Right 0
      fmap (swapRedBlue . fst) rgba `shouldBe` fmap fst bgra

testHalvedFrames :: IO ()
testHalvedFrames =
  forM_ [ImageRGB8 $ photo (32, 32), ImageY8 (generateImage (\x y -> fromIntegral (x * 7 + y * 3)) 32 32)] \image -> do
    png <- either fail (pure . BL.toStrict) $ encodeDynamicPng image
    framesOf defaultLimits (16, 16) (InputBytes png) `shouldReturn` Right (pngHeader, (16, 16), averaged $ rgba8 image)
  where
    pngHeader = ImageHeader PNG 32 32 1 1 1
    averaged v = V.fromList [fromIntegral ((sum [fromIntegral (v V.! (((2 * y + dy) * 32 + 2 * x + dx) * 4 + c)) | dy <- [0, 1], dx <- [0, 1]] + 2) `div` (4 :: Int)) | y <- [0 .. 15], x <- [0 .. 15], c <- [0 .. 3]]

testOpaqueAndTransparentPixels :: IO ()
testOpaqueAndTransparentPixels = do
  png <- either fail (pure . BL.toStrict) $ encodeDynamicPng image
  pixelsOf png `shouldReturn` Right (premultipliedImage image)
  where
    image = ImageRGBA8 $ generateImage (\x y -> PixelRGBA8 (fromIntegral $ x * 16 + 7) (fromIntegral $ 255 - x * 13) (fromIntegral $ x * 5 + y * 40) (alpha x y)) 16 3
    alpha :: Int -> Int -> Word8
    alpha x y = fromIntegral $ case y of
      0 -> 255
      1 -> if even x then 255 else x * 16 + 1
      _ -> x * 17

testScaledFrames :: IO ()
testScaledFrames = do
  png <- either fail (pure . BL.toStrict) $ encodeDynamicPng image
  framesOf defaultLimits (16, 16) (InputBytes png) `shouldReturn` Right (ImageHeader PNG 37 23 1 1 1, (16, 10), premultipliedSamples $ areaAverage (37, 23) (rgba8 image) (16, 10))
  where
    image = ImageRGBA8 $ gradient (37, 23)

testScaledBenchFrames :: IO ()
testScaledBenchFrames = do
  screenshot <- encoded $ ImageRGB8 $ photo (5120, 64)
  transparent <- encoded $ ImageRGBA8 $ gradient (2000, 64)
  logo <- B.readFile "tests/fixtures/logo-large-rgba.png"
  preview <- B.readFile "tests/fixtures/preview-issue1.png"
  forM_
    [ (screenshot, (1080, 1920), (1080, 14)),
      (screenshot, (4320, 4320), (4320, 54)),
      (transparent, (1080, 1920), (1080, 35)),
      (logo, (1080, 1920), (1080, 309)),
      (preview, (1080, 1920), (1080, 540))
    ]
    \(png, box, size) -> do
      image <- either fail pure $ decodePng png
      let expected = premultipliedSamples $ areaAverage (dynamicMap (\i -> (imageWidth i, imageHeight i)) image) (rgba8 image) size
      Right (_, scaled, pixels) <- framesOf defaultLimits box (InputBytes png)
      (box, scaled, V.length $ V.filter id $ V.zipWith (/=) pixels expected) `shouldBe` (box, size, 0)
  where
    encoded = either fail (pure . BL.toStrict) . encodeDynamicPng

areaAverage :: (Int, Int) -> V.Vector Word8 -> (Int, Int) -> V.Vector Word8
areaAverage (w, h) rgba (sw, sh) = V.fromList [fromIntegral v | ys <- map (covering h sh) [0 .. sh - 1], xs <- columns, v <- average xs ys]
  where
    columns = map (covering w sw) [0 .. sw - 1]
    covering side scaled o =
      [(i, k) | i <- [o * side `div` scaled .. ((o + 1) * side - 1) `div` scaled], let k = min ((i + 1) * scaled) ((o + 1) * side) - max (i * scaled) (o * side), k > 0]
    average xs ys =
      let covered = [(kx * ky, (y * w + x) * 4) | (y, ky) <- ys, (x, kx) <- xs]
          alpha = sum [k * at (i + 3) | (k, i) <- covered]
          channel c = if alpha == 0 then 0 else (sum [k * at (i + 3) * at (i + c) | (k, i) <- covered] + alpha `div` 2) `div` alpha
       in map channel [0, 1, 2] <> [(alpha + w * h `div` 2) `div` (w * h)]
    at i = fromIntegral (rgba V.! i) :: Int

testGifFrames :: IO ()
testGifFrames = do
  let size = (40, 30)
      frames = [generateImage (\x y -> fromIntegral ((x + y + i * 7) `mod` 4)) 40 30 :: Image Pixel8 | i <- [0 .. 3]]
      delays = [10, 20, 30, 40] :: [GifDelay]
  gif <- either fail (pure . BL.toStrict) $ encodeGifImages LoopingForever [(greyPalette, d, f) | (d, f) <- zip delays frames]
  Right expected <- pure $ decodeGifImages gif
  opened <- openFrames gif
  frameCount (framesHeader opened) `shouldBe` 4
  decoded <- replicateM 4 $ readFrame opened PremultipliedRGBA size
  closeFrames opened
  map (fmap fst) decoded `shouldBe` map (Right . premultipliedImage) expected
  map (fmap snd) decoded `shouldBe` map (Right . (* 10)) delays
  where
    greyPalette = generateImage (\x _ -> let v = fromIntegral (x * 85) in PixelRGB8 v v v) 4 1

testOrientedFrames :: IO ()
testOrientedFrames = do
  jpeg <- encodeRGB 100 Nothing $ generateImage quadrant 64 32
  displayP3 <- B.readFile "cbits/media-sandbox/compact-icc-profiles/profiles/DisplayP3-v4.icc"
  forM_ orientedQuadrants \(orientation, size, colours) -> do
    frames <- openFrames $ jpegWithIcc displayP3 $ jpegWithExif orientation jpeg
    framesSize frames `shouldBe` size
    framesProfile frames `shouldBe` CPDisplayP3
    Right (pixels, 0) <- readFrame frames PremultipliedRGBA size
    closeFrames frames
    (orientation, quadrants size pixels) `shouldBe` (orientation, colours)
  (_, fitted) <- either (fail . show) pure =<< open defaultLimits (InputBytes $ jpegWithExif 6 jpeg) (24, 48)
  framesSize fitted `shouldBe` (24, 48)
  fmap snd <$> readFrame fitted PremultipliedRGBA (24, 48) `shouldReturn` Right 0
  closeFrames fitted
  where
    quadrant x y = case (x < 32, y < 16) of
      (True, True) -> PixelRGB8 255 0 0
      (False, True) -> PixelRGB8 0 255 0
      (True, False) -> PixelRGB8 0 0 255
      (False, False) -> PixelRGB8 255 255 255

testFramesAsBefore :: IO ()
testFramesAsBefore = do
  cases <- frameCases
  digests <- forM cases \(name, input, box) -> (name,) . unwords <$> forM [PremultipliedRGBA, PremultipliedBGRA] (frameDigest input box)
  digests `shouldBe` frameDigestsBefore

frameCases :: IO [(String, ByteString, (Int, Int))]
frameCases = do
  jpeg <- encodeRGB 90 Nothing $ photo (136, 72)
  rec709 <- B.readFile "cbits/media-sandbox/compact-icc-profiles/profiles/Rec709-v4.icc"
  pngs <- forM ["basn6a08.png", "basi2c08.png", "basi6a08.png", "basn2c16.png"] \file -> (file,) <$> B.readFile (pngDir </> file)
  webp <- B.readFile "cbits/media-sandbox/libwebp/examples/test.webp"
  animated <- B.readFile "tests/fixtures/webp/animated.webp"
  lossless <- B.readFile "cbits/media-sandbox/libwebp/webp_js/test_webp_wasm.webp"
  let baseline = BL.toStrict $ encodeDirectJpegAtQualityWithMetadata 90 mempty $ photo (136, 72)
      cmyk = BL.toStrict $ encodeDirectJpegAtQualityWithMetadata 100 mempty $ generateImage (\x y -> PixelCMYK8 (fromIntegral $ x * 3) (fromIntegral $ y * 5) 0 (fromIntegral $ x + y)) 40 30
      jpegBoxes = [("whole", wholeBox), ("half", (68, 36)), ("fit", (100, 100)), ("small", (50, 50)), ("tiny", (8, 8))]
      scaledBoxes = [("whole", wholeBox), ("scaled", (16, 16))]
      gif = BL.toStrict $ encodeGifImage (generateImage (\x y -> fromIntegral (x * 3 + y * 5)) 37 70 :: Image Pixel8)
  pure $
    [("jpeg " <> b, jpeg, box) | (b, box) <- jpegBoxes]
      <> [("baseline " <> b, baseline, box) | (b, box) <- jpegBoxes]
      <> [("jpeg orientation " <> show o <> " " <> b, jpegWithExif o jpeg, box) | o <- [1 .. 8], (b, box) <- [("whole", wholeBox), ("fit", (100, 100))]]
      <> [("jpeg rec709 " <> b, jpegWithIcc rec709 jpeg, box) | (b, box) <- jpegBoxes]
      <> [("cmyk " <> b, cmyk, box) | (b, box) <- [("whole", wholeBox), ("fit", (30, 30))]]
      <> [("png gradient " <> b, BL.toStrict $ encodePng $ gradient (37, 70), box) | (b, box) <- scaledBoxes]
      <> [("png photo " <> b, BL.toStrict $ encodePng $ photo (37, 70), box) | (b, box) <- scaledBoxes]
      <> [(file <> " " <> b, png, box) | (file, png) <- pngs, (b, box) <- scaledBoxes]
      <> [("tiff " <> b, BL.toStrict $ encodeTiff $ photo (37, 70), box) | (b, box) <- scaledBoxes]
      <> [("tiff orientation " <> show o <> " " <> b, greyTiff o (37, 70), box) | o <- [1 .. 8], (b, box) <- scaledBoxes]
      <> [("tiff float", rgbFloatTiff True Nothing [0.25, 0.5, 0.125, 0.5, 1, 0, 0, 1], wholeBox)]
      <> [("webp " <> b, webp, box) | (b, box) <- [("whole", wholeBox), ("scaled", (64, 64))]]
      <> [("webp orientation " <> show o, webpWithExif o webp, wholeBox) | o <- [1 .. 8]]
      <> [("webp first frame in a wide canvas " <> b, webpWithCanvas (4320, 4320) animated, box) | (b, box) <- [("fit", (100, 100)), ("larger", (300, 300))]]
      <> [("webp lossless " <> b, lossless, box) | (b, box) <- [("whole", wholeBox), ("scaled", (512, 512)), ("row", (512, 4320))]]
      <> [("webp lossless orientation " <> show o, webpWithExif o lossless, (100, 400)) | o <- [1, 6]]
      <> [("gif " <> b, gif, box) | (b, box) <- scaledBoxes]
      <> [("bmp " <> b, BL.toStrict $ encodeBitmap $ photo (37, 70), box) | (b, box) <- scaledBoxes]
      <> [("bmp alpha " <> b, BL.toStrict $ encodeBitmap $ gradient (37, 70), box) | (b, box) <- scaledBoxes]

frameDigest :: ByteString -> (Int, Int) -> PixelFormat -> IO String
frameDigest input box pixelFormat =
  open defaultLimits (InputBytes input) box >>= \case
    Left e -> pure $ "open:" <> show e
    Right (_, frames) -> do
      let size@(w, h) = framesSize frames
      frame <- readFrame frames pixelFormat size
      closeFrames frames
      pure $ show w <> "x" <> show h <> ":" <> either (const "failed") (BC.unpack . B.take 16 . B64.encode . C.sha256Hash . B.pack . V.toList . fst) frame

frameDigestsBefore :: [(String, String)]
frameDigestsBefore =
  [ ("jpeg whole", "136x72:BqPEUKhSvQaZUvjZ 136x72:Wq4Kfa9lat9rY+bC"),
    ("jpeg half", "68x36:BRuP8B0uOYyHvJkJ 68x36:LtQBtYQH9KGxkSr8"),
    ("jpeg fit", "100x53:Zlw+eVSTOO9Qf/rx 100x53:lVkDzeFiovkbj6lD"),
    ("jpeg small", "50x26:7na8O4n6lM1qwHDC 50x26:+vWRF+nrVc8J/tBg"),
    ("jpeg tiny", "8x4:H9h+lJ95h5A1dkrw 8x4:7u2VnzaqcSmVjO+y"),
    ("baseline whole", "136x72:Dr+V5I+3YXEXKPdN 136x72:a65jt4U2q4BUSxrP"),
    ("baseline half", "68x36:PXVUGze6UxadtZ2v 68x36:PBIfMr6RJWLiGChk"),
    ("baseline fit", "100x53:jH6ndJqdmAxbKpPb 100x53:6UQ/6uBx+nbAjVZI"),
    ("baseline small", "50x26:CuxH++B1TqWCocna 50x26:IO89sM/1dsQex1hI"),
    ("baseline tiny", "8x4:l9HYenT9+z+tPiMe 8x4:whmzaC2Ld52kyBVq"),
    ("jpeg orientation 1 whole", "136x72:BqPEUKhSvQaZUvjZ 136x72:Wq4Kfa9lat9rY+bC"),
    ("jpeg orientation 1 fit", "100x53:Zlw+eVSTOO9Qf/rx 100x53:lVkDzeFiovkbj6lD"),
    ("jpeg orientation 2 whole", "136x72:vdmQXW4WgzHnFXwn 136x72:wPxjxToMe0Ccxc4i"),
    ("jpeg orientation 2 fit", "100x53:s878tm20qJoyPY0R 100x53:Cvk6K8ntEQzdqmAo"),
    ("jpeg orientation 3 whole", "136x72:TKbuacV4ATDazwZv 136x72:/2vV+VbAq/zpqwKo"),
    ("jpeg orientation 3 fit", "100x53:5JoWa/YJZk3GJ89Z 100x53:w0+/WfeNL93tAbtI"),
    ("jpeg orientation 4 whole", "136x72:U46TlxEYSLOCbnHW 136x72:NcoEBT633abwKF0b"),
    ("jpeg orientation 4 fit", "100x53:CORoIYzkozzsdNat 100x53:SxlQYvnC1PAwiZyj"),
    ("jpeg orientation 5 whole", "72x136:xV3bG3wGbqYoYdKx 72x136:PxV9IYwYUlJX4M6R"),
    ("jpeg orientation 5 fit", "53x100:OhCMQ+Mnm+IlzkRP 53x100:uCCDDDpQRjUO8XHx"),
    ("jpeg orientation 6 whole", "72x136:XAeJB7mPqd+1dFgH 72x136:6UZ9tI/vB51rxD6y"),
    ("jpeg orientation 6 fit", "53x100:lAm1SXVMBouzzLx9 53x100:rdatvyYJTWtVIdF0"),
    ("jpeg orientation 7 whole", "72x136:iiXjDi3RPZ/vohEQ 72x136:9ZENhL3ObowRSXQd"),
    ("jpeg orientation 7 fit", "53x100:rI0lyd2IhyNF0oSc 53x100:Huu3ReVTCzuTuFTB"),
    ("jpeg orientation 8 whole", "72x136:tz6c/XEkbKMIQruT 72x136:F7TUkHO5LTX40j58"),
    ("jpeg orientation 8 fit", "53x100:2cSGfeLvgepCCEjp 53x100:jlxVhoZ+/Z9m2VJn"),
    ("jpeg rec709 whole", "136x72:tIFuTpHkjz+ObBna 136x72:OFVgsa74BGBewenK"),
    ("jpeg rec709 half", "68x36:+eW6xtg/AO9SYLpU 68x36:zwP/o2b8/oaxH7EL"),
    ("jpeg rec709 fit", "100x53:LleQYsxeaQFJzMLx 100x53:B5gLwqB73w2jRAio"),
    ("jpeg rec709 small", "50x26:cDxg6yRbxL0dsAOl 50x26:pwUBAV/iXmICBHdD"),
    ("jpeg rec709 tiny", "8x4:S2lMthSfJiG/Je0B 8x4:o6ehcSOk5CqT0xZ7"),
    ("cmyk whole", "40x30:mkY0ODiSzOwkkKcq 40x30:1dn/AcYjcaKfadEU"),
    ("cmyk fit", "30x23:PRSsG/Cd5QGQ+m7k 30x23:DMKn7WkDRnJpHnts"),
    ("png gradient whole", "37x70:1l/JgP+859g7isim 37x70:aFU1oEXGrNVHAdv/"),
    ("png gradient scaled", "8x16:Tca8v/olo9K7uEO3 8x16:ktiYceuxNImdzVH0"),
    ("png photo whole", "37x70:8f/NUOLfUF7CuoVL 37x70:2sZGo5NWN5gJYHkE"),
    ("png photo scaled", "8x16:CzZ8HeyBiN8Ba+jL 8x16:15lP4yhoL3siPAdO"),
    ("basn6a08.png whole", "32x32:bIi6lDIFHqY6DnXm 32x32:eFDl0pSZwpHXvfZN"),
    ("basn6a08.png scaled", "16x16:z2V3lkY5Fohj4p40 16x16:GUhkejTB4ZHrE9Ud"),
    ("basi2c08.png whole", "32x32:I6U8Z07FDVpeucP2 32x32:xBbup+D3Fu/emThD"),
    ("basi2c08.png scaled", "16x16:gRRp8BHQEWxkE5FY 16x16:+sEkUIIgJ8MvOa2B"),
    ("basi6a08.png whole", "32x32:bIi6lDIFHqY6DnXm 32x32:eFDl0pSZwpHXvfZN"),
    ("basi6a08.png scaled", "16x16:z2V3lkY5Fohj4p40 16x16:GUhkejTB4ZHrE9Ud"),
    ("basn2c16.png whole", "32x32:fEtz6CnwJ5NUm0SA 32x32:yle2SIccyMPc3XLN"),
    ("basn2c16.png scaled", "16x16:9sHA0yx8Wx5KLfGy 16x16:QhaPlTTvZWVgwZby"),
    ("tiff whole", "37x70:8f/NUOLfUF7CuoVL 37x70:2sZGo5NWN5gJYHkE"),
    ("tiff scaled", "8x16:CNwGgoB76V65/0GJ 8x16:QeY3FyUC1cog0rHQ"),
    ("tiff orientation 1 whole", "37x70:UlB8fOCqSCqj8Hov 37x70:UlB8fOCqSCqj8Hov"),
    ("tiff orientation 1 scaled", "8x16:IdUtRVROJtK6N+8L 8x16:IdUtRVROJtK6N+8L"),
    ("tiff orientation 2 whole", "37x70:/bZhAK73s10OVI/V 37x70:/bZhAK73s10OVI/V"),
    ("tiff orientation 2 scaled", "8x16:gCR1DEZog5a+mpwx 8x16:gCR1DEZog5a+mpwx"),
    ("tiff orientation 3 whole", "37x70:bq6T3aUs4npRpGK8 37x70:bq6T3aUs4npRpGK8"),
    ("tiff orientation 3 scaled", "8x16:zfnhd/z/4HR+Mo3d 8x16:zfnhd/z/4HR+Mo3d"),
    ("tiff orientation 4 whole", "37x70:GJhLe3HHvu8wUjbk 37x70:GJhLe3HHvu8wUjbk"),
    ("tiff orientation 4 scaled", "8x16:WVYuhqtKQWK1TrOL 8x16:WVYuhqtKQWK1TrOL"),
    ("tiff orientation 5 whole", "70x37:aZkf3Fc4A3zi8+9b 70x37:aZkf3Fc4A3zi8+9b"),
    ("tiff orientation 5 scaled", "16x8:9FUVO4d2uRHPrH+d 16x8:9FUVO4d2uRHPrH+d"),
    ("tiff orientation 6 whole", "70x37:cZ63KexdeEW35wu2 70x37:cZ63KexdeEW35wu2"),
    ("tiff orientation 6 scaled", "16x8:ZKFOQeGNk7godah6 16x8:ZKFOQeGNk7godah6"),
    ("tiff orientation 7 whole", "70x37:of2EhR9hwuOveo4a 70x37:of2EhR9hwuOveo4a"),
    ("tiff orientation 7 scaled", "16x8:ex5u8aCXCTuG543w 16x8:ex5u8aCXCTuG543w"),
    ("tiff orientation 8 whole", "70x37:I5g8x2MMfyLyx9OQ 70x37:I5g8x2MMfyLyx9OQ"),
    ("tiff orientation 8 scaled", "16x8:6FzHQ9MgxsgmUnr0 16x8:6FzHQ9MgxsgmUnr0"),
    ("tiff float", "2x1:a7M1WQYV2K4JNm+d 2x1:3eiXoOom4pI5r6BR"),
    ("webp whole", "128x128:K8FV0swPSRxp0dyg 128x128:E3mJ1MTTHSIeGyke"),
    ("webp scaled", "64x64:JR4OpAIv4J7GmqkJ 64x64:oknQhUztMZ3Br8jK"),
    ("webp orientation 1", "128x128:K8FV0swPSRxp0dyg 128x128:E3mJ1MTTHSIeGyke"),
    ("webp orientation 2", "128x128:vtJ9xuaLy0H9BE0l 128x128:BCFOtdZZDtZGNUME"),
    ("webp orientation 3", "128x128:Ag/Cgevc+b4y6+pJ 128x128:o1k82Uu2pWPs3aCd"),
    ("webp orientation 4", "128x128:8P9o+LWDejgvOcDI 128x128:G72R3cbpO5vAaM48"),
    ("webp orientation 5", "128x128:tmKGm3b9yCVTKGLC 128x128:Yjr4p+o9useV/Gtk"),
    ("webp orientation 6", "128x128:3PRCJizDBbfD0qum 128x128:xxyUCzQYyZxrNsLX"),
    ("webp orientation 7", "128x128:DZr1PjqOX6zZlbmz 128x128:rqat7ElqEeb5AG+v"),
    ("webp orientation 8", "128x128:lvDtY4siaPkF6qbS 128x128:J+b5cVrCpNdGgO8D"),
    ("webp first frame in a wide canvas fit", "100x100:ZAGfXBNG5/5O8M1t 100x100:3uMomppg2v2z6Siq"),
    ("webp first frame in a wide canvas larger", "300x300:CYvrCImRvbT3DDT6 300x300:D/mNdGrfOuQIhpbs"),
    ("webp lossless whole", "2048x396:uMlyWYLrEoZRrnqm 2048x396:+aJiRNXSPOrg3tDK"),
    ("webp lossless scaled", "512x99:nGo2aYmR0rW80WeN 512x99:zg+hjCZAaJmmWw1B"),
    ("webp lossless row", "512x99:nGo2aYmR0rW80WeN 512x99:zg+hjCZAaJmmWw1B"),
    ("webp lossless orientation 1", "100x19:jUWGxpqhwBtyv3hR 100x19:iur0NHxxQwnfchyf"),
    ("webp lossless orientation 6", "77x400:KUs5VydO7ILceCkb 77x400:L5cSfw0sSvGenhPv"),
    ("gif whole", "37x70:DD/zzkuT4hUv/7Kr 37x70:DD/zzkuT4hUv/7Kr"),
    ("gif scaled", "8x16:nmcHWOuQT39TN2HI 8x16:nmcHWOuQT39TN2HI"),
    ("bmp whole", "37x70:8f/NUOLfUF7CuoVL 37x70:2sZGo5NWN5gJYHkE"),
    ("bmp scaled", "8x16:CNwGgoB76V65/0GJ 8x16:QeY3FyUC1cog0rHQ"),
    ("bmp alpha whole", "37x70:1l/JgP+859g7isim 37x70:aFU1oEXGrNVHAdv/"),
    ("bmp alpha scaled", "8x16:DQrKOb1eEP0XdSCJ 8x16:OMenhHB4vrenCwxz")
  ]

testStillPeaks :: IO ()
testStillPeaks = do
  let size = (2048, 1536)
      baseline = BL.toStrict $ encodeDirectJpegAtQualityWithMetadata 90 mempty $ photo size
      png = BL.toStrict $ encodePng $ photo size
      striped = stripedTiff size 16
  progressive <- encodeRGB 90 Nothing $ photo size
  lossless <- losslessWebpOfSize size <$> B.readFile "tests/fixtures/webp/lossless-alpha-9000x9000.webp"
  initial <- sandboxInitialMemory
  forM_
    [ ("JPEG baseline" :: String, baseline, wholeBox, True),
      ("JPEG baseline in orientation 6", jpegWithExif 6 baseline, wholeBox, True),
      ("JPEG baseline resized", baseline, (1500, 1500), True),
      ("JPEG progressive", progressive, wholeBox, False),
      ("PNG", png, wholeBox, True),
      ("PNG scaled", png, (1000, 1000), True),
      ("TIFF in strips", striped, wholeBox, True),
      ("TIFF in strips scaled", striped, (1000, 1000), True),
      ("WebP lossless", lossless, wholeBox, True),
      ("GIF", BL.toStrict $ encodeGifImage (generateImage (\_ _ -> 0) 2048 1536 :: Image Pixel8), wholeBox, False),
      ("BMP", BL.toStrict $ encodeBitmap $ photo size, wholeBox, False)
    ]
    \(name, input, box, streamed) -> do
      ((w, h), peak) <- either (fail . show) pure =<< stillPeak input box
      let grown = peak - initial
          frameBytes = fromIntegral $ w * h * 4
      putStrLn $ name <> ": frame " <> show w <> "x" <> show h <> ", " <> show (frameBytes `div` 1024) <> " KiB; module memory grown by " <> show (grown `div` 1024) <> " KiB"
      when streamed $ (name, grown < frameBytes `div` 4) `shouldBe` (name, True)

stillPeak :: ByteString -> (Int, Int) -> IO (Either Failure ((Int, Int), Word64))
stillPeak input (boxWidth, boxHeight) = withSession CallDisplay defaultLimits (InputBytes input) \session _ _ stepMs _ _ -> do
  r <- liftIO $ withForeignPtr session \s -> allocaBytes #{size sandbox_frames} \frames -> do
    let timeout = round $ stepMs * 1000000
    started <- startStill (castPtr s) (fromIntegral boxWidth) (fromIntegral boxHeight) #{const PLAYBACK_STILL} timeout frames
    w <- fromIntegral <$> (#{peek sandbox_frames, width} frames :: IO Word32)
    h <- fromIntegral <$> (#{peek sandbox_frames, height} frames :: IO Word32)
    status <-
      if started /= 0
        then pure started
        else allocaBytes (w * h * 4) \pixels -> with 0 \duration -> nextStill (castPtr s) timeout #{const PIXELS_RGBA} pixels (fromIntegral $ w * 4) (fromIntegral h) duration
    peak <- memoryBytes (castPtr s)
    pure $ if status == 0 then Right ((w, h), peak) else Left $ FRefused $ "status " <> show status
  liftIO $ finalizeForeignPtr session
  ExceptT $ pure r

headerPeak :: ByteString -> IO (Either Failure (ImageHeader, Word64))
headerPeak input = withSession CallDisplay defaultLimits (InputBytes input) \session header _ _ _ _ -> liftIO do
  peak <- withForeignPtr session $ memoryBytes . castPtr
  (header, peak) <$ finalizeForeignPtr session

testInputLifetime :: IO ()
testInputLifetime = do
  jpeg <- encodeRGB 90 Nothing $ photo (136, 72)
  gif <- B.readFile "tests/fixtures/gif/animated.gif"
  forM_ [jpeg, BL.toStrict $ encodePng $ photo (37, 70), BL.toStrict $ encodeTiff $ photo (37, 70)] \input -> do
    (readCount, reader) <- countedReader input
    (_, frames) <- either (fail . show) pure =<< open defaultLimits reader wholeBox
    opened <- readIORef readCount
    fmap snd <$> readFrame frames PremultipliedRGBA (framesSize frames) `shouldReturn` Right 0
    closeFrames frames
    readIORef readCount >>= (`shouldSatisfy` (> opened))
  (readCount, reader) <- countedReader gif
  (_, frames) <- either (fail . show) pure =<< open defaultLimits reader wholeBox
  opened <- readIORef readCount
  replicateM_ 3 $ fmap snd <$> readFrame frames PremultipliedRGBA (framesSize frames) `shouldReturn` Right 500
  closeFrames frames
  readIORef readCount `shouldReturn` opened
  where
    countedReader input = do
      readCount <- newIORef (0 :: Int)
      pure (readCount, readerInput input \offset p n -> modifyIORef' readCount (+ 1) >> bytesReader input offset p n)

testInputFileClosed :: IO ()
testInputFileClosed = do
  descriptors <- doesDirectoryExist "/proc/self/fd"
  unless descriptors $ pendingWith "open descriptors are read from /proc/self/fd, on Linux"
  jpeg <- encodeRGB 90 Nothing $ photo (136, 72)
  gif <- B.readFile "tests/fixtures/gif/animated.gif"
  withSystemTempDirectory "input-file" \dir -> do
    B.writeFile (dir </> "still.jpg") jpeg
    B.writeFile (dir </> "animated.gif") gif
    still <- canonicalizePath $ dir </> "still.jpg"
    animation <- canonicalizePath $ dir </> "animated.gif"
    (_, frames) <- either (fail . show) pure =<< open defaultLimits (InputFile still) wholeBox
    isOpen still `shouldReturn` True
    closeFrames frames
    isOpen still `shouldReturn` False
    collected <- newStablePtr =<< either (fail . show) pure =<< open defaultLimits (InputFile still) wholeBox
    isOpen still `shouldReturn` True
    freeStablePtr collected
    closedAfterCollection still (50 :: Int)
    (_, played) <- either (fail . show) pure =<< open defaultLimits (InputFile animation) wholeBox
    isOpen animation `shouldReturn` False
    closeFrames played
    args <- encryptedArgs
    writeEncrypted (dir </> "still.enc") args jpeg
    sealed <- canonicalizePath $ dir </> "still.enc"
    (_, decrypted) <- either (fail . show) pure =<< open defaultLimits (InputEncrypted sealed args) wholeBox
    isOpen sealed `shouldReturn` True
    closeFrames decrypted
    isOpen sealed `shouldReturn` False
  where
    isOpen path = do
      fds <- listDirectory "/proc/self/fd"
      targets <- mapM (\fd -> either (const "") id <$> tryIOError (getSymbolicLinkTarget $ "/proc/self/fd" </> fd)) fds
      pure $ path `elem` targets
    closedAfterCollection path attempts = do
      performMajorGC
      threadDelay 100000
      stillOpen <- isOpen path
      when stillOpen $
        if attempts > 1 then closedAfterCollection path (attempts - 1) else expectationFailure $ path <> " is open after its frames were collected"

testPrepareFitted :: IO ()
testPrepareFitted = do
  jpeg <- encodeRGB 95 Nothing $ photo (200, 100)
  forM_ [(jpeg, False, (64, 32)), (jpeg, True, (32, 32)), (jpegWithExif 6 jpeg, False, (32, 64)), (jpegWithExif 6 jpeg, True, (32, 32))] \(input, square, size) -> do
    prepared <- prepare defaultLimits (InputBytes input) (FittedWithin 64) square (const [PrepareFile PreparePNG 1048576])
    case prepared of
      Right (_, [Right png]) -> dynamicMap (\i -> (imageWidth i, imageHeight i)) <$> decodePng png `shouldBe` Right size
      _ -> expectationFailure $ show $ fmap (map (fmap B.length) . snd) prepared

testReaderSameAsBytes :: IO ()
testReaderSameAsBytes = do
  progressive <- encodeRGB 90 Nothing $ photo (801, 599)
  let gif = BL.toStrict $ encodeGifImage (generateImage (\x y -> fromIntegral (x * y)) 37 23 :: Image Pixel8)
      inputs = [progressive, BL.toStrict $ encodePng $ gradient (500, 300), gif, BL.toStrict $ encodeBitmap $ photo (37, 23), BL.toStrict $ encodeTiff $ photo (37, 23)]
      outputs = const [PrepareFile PrepareAuto 261120, PrepareDataUri 14000]
  forM_ inputs \input -> do
    readCalls <- newIORef (0 :: Int)
    let reader = readerInput input \offset p n -> modifyIORef' readCalls (+ 1) >> bytesReader input offset p n
    fromBytesHeader <- headerOf defaultLimits (InputBytes input)
    headerOf defaultLimits reader `shouldReturn` fromBytesHeader
    fromBytes <- framesOf defaultLimits wholeBox (InputBytes input)
    framesOf defaultLimits wholeBox reader `shouldReturn` fromBytes
    preparedFromBytes <- prepare defaultLimits (InputBytes input) displayBox False outputs
    prepare defaultLimits reader displayBox False outputs `shouldReturn` preparedFromBytes
    readIORef readCalls >>= (`shouldSatisfy` (> 0))

testReaderFailures :: IO ()
testReaderFailures = do
  progressive <- encodeRGB 90 Nothing $ photo (801, 599)
  let inputs = [progressive, BL.toStrict $ encodePng $ gradient (500, 300), BL.toStrict $ encodeTiff $ photo (37, 23)]
  forM_ inputs \input -> forM_ [0, B.length input `div` 3, B.length input - 1] \cut -> do
    let failing = readerInput input \offset p n -> if toInteger offset + toInteger n > toInteger cut then pure False else bytesReader input offset p n
        throwing = readerInput input \offset p n -> if toInteger offset + toInteger n > toInteger cut then fail "read failed" else bytesReader input offset p n
    void <$> framesOf defaultLimits wholeBox failing `shouldReturn` Left (FTransient "input read error")
    void <$> framesOf defaultLimits wholeBox throwing `shouldReturn` Left (FTransient "input read error")

testPipeInputs :: IO ()
testPipeInputs = withCopiesChecked do
  jpeg <- encodeRGB 90 Nothing $ photo (136, 72)
  fromBytes <- framesOf pickedTest wholeBox (InputBytes jpeg)
  piped jpeg \r -> framesOf pickedTest wholeBox (InputHandle r) `shouldReturn` fromBytes
  piped (B.replicate 4097 0) \r -> void <$> framesOf pickedTest {maxFileBytes = 4096} wholeBox (InputHandle r) `shouldReturn` Left FTooLarge
  where
    piped bytes run = do
      (r, w) <- createPipe
      _ <- forkIO $ B.hPut w bytes >> hClose w
      run r <* hClose r

testSlowPipe :: IO ()
testSlowPipe = withCopiesChecked do
  jpeg <- encodeRGB 90 Nothing $ photo (136, 72)
  fromBytes <- framesOf pickedTest wholeBox (InputBytes jpeg)
  (r, w) <- createPipe
  slow <- newEmptyMVar
  _ <- forkIO $ putMVar slow =<< timed (framesOf pickedTest {displayTime = fixed 2000} wholeBox (InputHandle r))
  threadDelay 200000
  T.timeout 1000000 (framesOf pickedTest wholeBox (InputBytes jpeg)) `shouldReturn` Just fromBytes
  threadDelay 2800000
  isEmptyMVar slow `shouldReturn` True
  B.hPut w jpeg
  hClose w
  (result, waited) <- takeMVar slow
  result `shouldBe` fromBytes
  waited `shouldSatisfy` (> 2.5)
  hClose r

testEncryptedInputs :: IO ()
testEncryptedInputs = withSystemTempDirectory "encrypted-input" \dir -> do
  args <- encryptedArgs
  jpeg <- encodeRGB 90 Nothing $ photo (801, 599)
  gif <- B.readFile "tests/fixtures/gif/animated.gif"
  let withTail = jpeg <> B.replicate 200000 7
      outputs = const [PrepareFile PrepareAuto 261120, PrepareDataUri 14000]
      authTag = Left $ FRefused "FTCEInvalidAuthTag"
      encrypted name bytes = InputEncrypted (dir </> name) args <$ writeEncrypted (dir </> name) args bytes
      flipped name i = B.readFile (dir </> name) >>= B.writeFile (dir </> name) . flipByte i
  forM_ (zip [0 :: Int ..] [withTail, BL.toStrict $ encodePng $ gradient (500, 300), BL.toStrict $ encodeTiff $ photo (37, 23), gif]) \(i, bytes) -> do
    input <- encrypted (show i) bytes
    header <- headerOf defaultLimits (InputBytes bytes)
    headerOf defaultLimits input `shouldReturn` header
    frames <- framesOf defaultLimits wholeBox (InputBytes bytes)
    framesOf defaultLimits wholeBox input `shouldReturn` frames
    prepared <- prepare defaultLimits (InputBytes bytes) displayBox False outputs
    prepare defaultLimits input displayBox False outputs `shouldReturn` prepared
  tampered <- encrypted "tampered" withTail
  flipped "tampered" $ B.length withTail - 100
  header <- headerOf defaultLimits (InputBytes withTail)
  headerOf defaultLimits tampered `shouldReturn` header
  void <$> framesOf defaultLimits wholeBox tampered `shouldReturn` authTag
  void <$> prepare defaultLimits tampered displayBox False outputs `shouldReturn` authTag
  animation <- encrypted "animation" gif
  flipped "animation" $ B.length gif
  void <$> open defaultLimits animation wholeBox `shouldReturn` authTag
  B.writeFile (dir </> "short") "short"
  void <$> framesOf defaultLimits wholeBox (InputEncrypted (dir </> "short") args) `shouldReturn` Left (FRefused "FTCEInvalidFileSize")
  large <- encrypted "large" jpeg
  void <$> framesOf defaultLimits {maxFileBytes = 1000} wholeBox large `shouldReturn` Left FTooLarge

testEncryptedBackwardReads :: IO ()
testEncryptedBackwardReads = withSystemTempDirectory "encrypted-backward" \dir -> do
  args <- encryptedArgs
  let tiff = reversedRowsTiff (768, 4096)
      limits = defaultLimits {displayTime = fixed 2000}
  writeEncrypted (dir </> "reversed") args tiff
  plain <- framesOf limits wholeBox (InputBytes tiff)
  plain `shouldSatisfy` isRight
  framesOf limits wholeBox (InputEncrypted (dir </> "reversed") args) `shouldReturn` plain

testEncryptedCheckAfterEnd :: IO ()
testEncryptedCheckAfterEnd = withSystemTempDirectory "encrypted-check" \dir -> do
  args <- encryptedArgs
  writeEncrypted (dir </> "file") args $ B.replicate 4194304 7
  let file = CryptoFile (dir </> "file") $ Just args
  bracket (either (fail . show) pure =<< runExceptT (CF.openFile file ReadMode)) CF.closeFile \h -> do
    Right (size, readAt, check) <- decrypting file h
    allocaBytes 100 \p -> forM_ [size - 100, 0] \offset -> readAt offset p 100 `shouldReturn` True
    counted <- getAllocationCounter
    check `shouldReturn` Right ()
    remaining <- getAllocationCounter
    counted - remaining `shouldSatisfy` (< 1048576)

testEncryptedReadAfterException :: IO ()
testEncryptedReadAfterException = withSystemTempDirectory "encrypted-exception" \dir -> do
  args <- encryptedArgs
  let bytes = B.pack $ map fromIntegral [0 .. 1048575 :: Int]
      file = CryptoFile (dir </> "file") $ Just args
  writeEncrypted (dir </> "file") args bytes
  bracket (either (fail . show) pure =<< runExceptT (CF.openFile file ReadMode)) CF.closeFile \h -> do
    Right (_, readAt, check) <- decrypting file h
    allocaBytes 1048000 \p -> do
      readAt 0 p 100 `shouldReturn` True
      setAllocationCounter 300000
      enableAllocationLimit
      interrupted <- try $ readAt 100 p 1048000
      disableAllocationLimit
      (interrupted :: Either AllocationLimitExceeded Bool) `shouldSatisfy` isLeft
      readAt 100 p 100 `shouldReturn` True
      B.packCStringLen (castPtr p, 100) `shouldReturn` B.take 100 (B.drop 100 bytes)
    check `shouldReturn` Right ()

encryptedArgs :: IO CryptoFileArgs
encryptedArgs = either fail pure $ CFArgs <$> C.sbKey (B.replicate 32 1) <*> C.cbNonce (B.replicate 24 2)

writeEncrypted :: FilePath -> CryptoFileArgs -> ByteString -> IO ()
writeEncrypted path args bytes = either (fail . show) pure =<< runExceptT (CF.writeFile (CryptoFile path $ Just args) $ BL.fromStrict bytes)

withCopiesChecked :: IO () -> IO ()
withCopiesChecked run = withSystemTempDirectory "picture-copies" \dir -> do
  setEnv "TMPDIR" dir
  setEnv "TMP" dir
  run
  listDirectory dir `shouldReturn` []

pickedTest :: Limits
pickedTest = defaultLimits {memoryMB = 256}

testDib :: IO ()
testDib = do
  forM_ bitmaps \(name, bmp) -> do
    fromFile <- framesOf defaultLimits wholeBox (InputBytes bmp)
    (name, isRight fromFile) `shouldBe` (name, True)
    (name,) <$> framesOf defaultLimits wholeBox (InputDIB $ InputBytes $ B.drop 14 bmp) `shouldReturn` (name, fromFile)
  forM_ dibs \(name, dib, offset) -> do
    fromFile <- framesOf defaultLimits wholeBox (InputBytes $ "BM" <> le 4 (14 + B.length dib) <> le 4 0 <> le 4 offset <> dib)
    (name,) <$> framesOf defaultLimits wholeBox (InputDIB $ InputBytes dib) `shouldReturn` (name, fromFile)
  where
    bitmaps =
      [ ("RGB" :: String, BL.toStrict $ encodeBitmap $ photo (64, 32)),
        ("RGBA", BL.toStrict $ encodeBitmap $ gradient (37, 23)),
        ("grey", BL.toStrict $ encodeBitmap (generateImage (\x y -> fromIntegral $ x * 5 + y * 3) 37 23 :: Image Pixel8))
      ]
    dibs =
      [ ("core, 24 bits" :: String, core 24 <> pixels, 14 + 12),
        ("core, 8 bits", core 8 <> palette 256 3 <> pixels, 14 + 12 + 256 * 3),
        ("info, 24 bits", info 40 24 0 0 <> pixels, 14 + 40),
        ("info, 8 bits", info 40 8 0 0 <> palette 256 4 <> pixels, 14 + 40 + 1024),
        ("info, 8 bits, 16 colours", info 40 8 0 16 <> palette 16 4 <> pixels, 14 + 40 + 64),
        ("info, 32 bits, bit fields", info 40 32 3 0 <> masks 3 <> pixels, 14 + 40 + 12),
        ("info, 32 bits, alpha bit fields", info 40 32 6 0 <> masks 4 <> pixels, 14 + 40 + 16),
        ("V5, 32 bits, bit fields", info 124 32 3 0 <> pixels, 14 + 124),
        ("V5, 8 bits", info 124 8 0 0 <> palette 256 4 <> pixels, 14 + 124 + 1024),
        ("V5, 4 bits, 3 colours", info 124 4 0 3 <> palette 3 4 <> pixels, 14 + 124 + 12)
      ]
    pixels = B.pack [1 .. 16]
    palette n size = B.pack [fromIntegral (i * 7 + c * 50) | i <- [0 .. n - 1], c <- [0 .. size - 1 :: Int]]
    masks n = foldMap (le 4) $ take n [0xFF0000, 0xFF00, 0xFF, 0xFF000000]
    core bits = le 4 12 <> le 2 2 <> le 2 2 <> le 2 1 <> le 2 bits
    info size bits compression colours =
      B.take size $ le 4 size <> le 4 2 <> le 4 2 <> le 2 1 <> le 2 bits <> le 4 compression <> le 4 0 <> le 4 0 <> le 4 0 <> le 4 colours <> le 4 0 <> masks 4 <> B.replicate 68 0

maxImagePixels :: Int
maxImagePixels = 2 ^ (28 :: Int)

defaultLimits :: Limits
defaultLimits = Limits {maxPixels = maxImagePixels, maxFileBytes = 1024 * 1048576, memoryMB = 128, displayTime = fixed 10000, prepareTime = fixed 10000}

fixed :: Double -> TimeLimit
fixed ms = TimeLimit ms 0 ms

deadlineFactor :: Double
deadlineFactor = if sizeOf (nullPtr :: Ptr ()) == 4 then 1.5 else 1

testFiles :: FilePath -> String -> IO [FilePath]
testFiles dir ext = map (dir </>) . sort . filter (ext `isSuffixOf`) <$> listDirectory dir

wholeBox :: (Int, Int)
wholeBox = (65535, 65535)

framesOf :: Limits -> (Int, Int) -> Input -> IO (Either Failure (ImageHeader, (Int, Int), V.Vector Word8))
framesOf l box input =
  open l input box >>= \case
    Left e -> pure $ Left e
    Right (_, frames) -> do
      let size = framesSize frames
      frame <- readFrame frames PremultipliedRGBA size
      closeFrames frames
      pure $ (\(pixels, _) -> (framesHeader frames, size, pixels)) <$> frame

pixelsOf :: ByteString -> IO (Either Failure (V.Vector Word8))
pixelsOf input = fmap (\(_, _, pixels) -> pixels) <$> framesOf defaultLimits wholeBox (InputBytes input)

openFrames :: ByteString -> IO Frames
openFrames input = either (fail . show) (pure . snd) =<< open defaultLimits (InputBytes input) wholeBox

headerOf :: Limits -> Input -> IO (Either Failure ImageHeader)
headerOf l input = withSession CallHeader l input \session header _ _ _ _ -> header <$ liftIO (finalizeForeignPtr session)

sandboxFailure :: Failure -> Bool
sandboxFailure = \case
  FRefused e -> any (`isPrefixOf` e) ["sandbox trap", "invalid sandbox output", "deadline exceeded"]
  _ -> False

headerSize :: ImageHeader -> (Int, Int)
headerSize ImageHeader {width = w, height = h} = (w, h)

rgba8 :: DynamicImage -> V.Vector Word8
rgba8 = imageData . convertRGBA8

gradient :: (Int, Int) -> Image PixelRGBA8
gradient (w, h) = generateImage (\x y -> PixelRGBA8 (fromIntegral $ x * 7 + y * 3) (fromIntegral $ x * y) (fromIntegral $ x + y * 11) (fromIntegral $ x * 5 + y * 13)) w h

photo :: (Int, Int) -> Image PixelRGB8
photo (w, h) = generateImage (\x y -> PixelRGB8 (fromIntegral $ x * 3) (fromIntegral $ y * 5) (fromIntegral $ (x * y) `shiftR` 3)) w h

noise :: (Int, Int) -> Image PixelRGB8
noise (w, h) = generateImage (\x y -> PixelRGB8 (byte x y 1) (byte x y 2) (byte x y 3)) w h
  where
    byte x y c = fromIntegral $ ((x * 7919 + y * 104729 + c * 1299709) * 2654435761) `shiftR` 24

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

subsampledJpeg :: Pixel a => TJ2.TJPF -> TJ2.TJSAMP -> Int -> Image a -> IO ByteString
subsampledJpeg pixelFormat subsampling quality Image {imageWidth, imageHeight, imageData} =
  bracket TJ2.tjInitCompress TJ2.tjDestroy \compressor -> V.unsafeWith imageData \pixels -> with nullPtr \buffer -> with 0 \size -> do
    0 <- TJ2.tjCompress2 compressor (castPtr pixels) (fromIntegral imageWidth) 0 (fromIntegral imageHeight) pixelFormat buffer size subsampling (fromIntegral quality) mempty
    jpeg <- peek buffer
    bytes <- peek size
    B.packCStringLen (castPtr jpeg, fromIntegral bytes) <* TJ2.tjFree jpeg

jpegOfSize :: (Int, Int) -> ByteString -> ByteString
jpegOfSize (w, h) jpeg = go 2
  where
    go i
      | B.index jpeg (i + 1) `elem` [0xC0, 0xC1, 0xC2] = B.take (i + 5) jpeg <> be16 h <> be16 w <> B.drop (i + 9) jpeg
      | otherwise = go (i + 2 + 256 * fromIntegral (B.index jpeg (i + 2)) + fromIntegral (B.index jpeg (i + 3)))
    be16 v = B.pack [fromIntegral (v `shiftR` 8), fromIntegral v]

readerInput :: ByteString -> (Word64 -> Ptr Word8 -> Int -> IO Bool) -> Input
readerInput bytes = InputReader (fromIntegral $ B.length bytes)

bytesReader :: ByteString -> Word64 -> Ptr Word8 -> Int -> IO Bool
bytesReader bytes offset destination size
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
jpegWithIcc icc jpeg = B.take 2 jpeg <> foldMap chunk (zip [1 ..] parts) <> B.drop 2 jpeg
  where
    parts = takeWhile (not . B.null) [B.take 65519 $ B.drop at icc | at <- [0, 65519 ..]]
    chunk (n, part) = "\xFF\xE2" <> be 2 (16 + B.length part) <> "ICC_PROFILE\0" <> B.pack [n, fromIntegral $ length parts] <> part

webpWithExif :: Int -> ByteString -> ByteString
webpWithExif orientation webp = "RIFF" <> le 4 (4 + B.length chunks) <> "WEBP" <> chunks
  where
    chunks = "VP8X" <> le 4 10 <> B.pack [8, 0, 0, 0] <> le 3 (width - 1) <> le 3 (height - 1) <> B.drop 12 webp <> "EXIF" <> le 4 (B.length tiff) <> tiff
    tiff = exifTiff orientation
    frame = B.drop 20 webp
    (width, height)
      | B.take 4 (B.drop 12 webp) == "VP8L" = (lossless `mod` 16384 + 1, lossless `div` 16384 `mod` 16384 + 1)
      | otherwise = (lossy 6, lossy 8)
    lossy offset = littleEndian (B.take 2 $ B.drop offset frame) `mod` 16384
    lossless = littleEndian (B.take 4 $ B.drop 1 frame)
    littleEndian = B.foldr (\b n -> n * 256 + fromIntegral b) 0

webpWithCanvas :: (Int, Int) -> ByteString -> ByteString
webpWithCanvas (w, h) webp = B.take 24 webp <> le 3 (w - 1) <> le 3 (h - 1) <> B.drop 30 webp

losslessWebpOfSize :: (Int, Int) -> ByteString -> ByteString
losslessWebpOfSize (w, h) webp = B.take 21 webp <> le 4 (w - 1 + (h - 1) * 16384 + header `div` 268435456 * 268435456) <> B.drop 25 webp
  where
    header = B.foldr (\b n -> n * 256 + fromIntegral b) 0 (B.take 4 $ B.drop 21 webp)

tiffWith :: [(Int, Int, Int)] -> ByteString
tiffWith entries = "II*\0" <> le 4 8 <> le 2 (length entries) <> foldMap (\(tag, kind, value) -> le 2 tag <> le 2 kind <> le 4 1 <> le 4 value) entries <> le 4 0

rgbFloatTiff :: Bool -> Maybe ByteString -> [Float] -> ByteString
rgbFloatTiff alpha icc values = "II*\0" <> le 4 8 <> le 2 (length entries) <> foldMap entry entries <> le 4 0 <> profile <> pixels
  where
    samples = if alpha then 4 else 3
    profile = fromMaybe "" icc
    pixels = foldMap (le 4 . fromIntegral . castFloatToWord32) values
    start = 8 + 2 + 12 * length entries + 4
    entries =
      [(256, 3, 1, length values `div` samples), (257, 3, 1, 1), (258, 3, 1, 32), (259, 3, 1, 1), (262, 3, 1, 2), (273, 4, 1, start + B.length profile), (277, 3, 1, samples), (278, 3, 1, 1), (279, 4, 1, B.length pixels)]
        <> [(338, 3, 1, 1) | alpha]
        <> [(339, 3, 1, 3)]
        <> maybe [] (\p -> [(34675, 7, B.length p, start)]) icc
    entry (tag, kind, count, value) = le 2 tag <> le 2 kind <> le 4 count <> le 4 value

rgbTiff :: ByteString -> Int -> [Word8] -> ByteString
rgbTiff icc w values = "II*\0" <> le 4 8 <> le 2 (length entries) <> foldMap entry entries <> le 4 0 <> icc <> B.pack values
  where
    h = length values `div` (3 * w)
    start = 8 + 2 + 12 * length entries + 4
    entries =
      [(256, 3, 1, w), (257, 3, 1, h), (258, 3, 1, 8), (259, 3, 1, 1), (262, 3, 1, 2), (273, 4, 1, start + B.length icc), (277, 3, 1, 3), (278, 3, 1, h), (279, 4, 1, length values), (34675, 7, B.length icc, start)]
    entry (tag, kind, count, value) = le 2 tag <> le 2 kind <> le 4 count <> le 4 value

cmykTiff :: Bool -> ByteString -> [Word8] -> ByteString
cmykTiff planar icc inks = "II*\0" <> le 4 8 <> le 2 (length entries) <> foldMap entry entries <> le 4 0 <> foldMap (le 4) [pixelsAt + 16 * i | i <- [0 .. 3]] <> foldMap (le 4) (replicate 4 16) <> icc <> B.pack pixels
  where
    pixels = if planar then concatMap (replicate 16) inks else concat (replicate 16 inks)
    offsetsAt = 8 + 2 + 12 * length entries + 4
    pixelsAt = offsetsAt + 32 + B.length icc
    entries =
      [(256, 3, 1, 4), (257, 3, 1, 4), (258, 3, 1, 8), (259, 3, 1, 1), (262, 3, 1, 5), (273, 4, 4, offsetsAt), (277, 3, 1, 4), (278, 3, 1, if planar then 4 else 1), (279, 4, 4, offsetsAt + 16), (284, 3, 1, if planar then 2 else 1), (34675, 7, B.length icc, offsetsAt + 32)]
    entry (tag, kind, count, value) = le 2 tag <> le 2 kind <> le 4 count <> le 4 value

tiledCmykTiff :: Bool -> ByteString -> (Int, Int) -> (Int -> Int -> Int -> Int) -> ByteString
tiledCmykTiff planar icc (w, h) ink = "II*\0" <> le 4 8 <> le 2 (length entries) <> foldMap entry entries <> le 4 0 <> foldMap (le 4) [tilesAt + tileBytes * i | i <- [0 .. tiles - 1]] <> foldMap (le 4) (replicate tiles tileBytes) <> icc <> B.pack samples
  where
    planes = if planar then [[0], [1], [2], [3]] else [[0 .. 3]]
    corners = [(x0, y0) | y0 <- [0, 16 .. h - 1], x0 <- [0, 16 .. w - 1]]
    tiles = length planes * length corners
    tileBytes = if planar then 256 else 1024
    samples = [sample (x0 + x) (y0 + y) c | channels <- planes, (x0, y0) <- corners, y <- [0 .. 15], x <- [0 .. 15], c <- channels]
    sample x y c = fromIntegral $ if x < w && y < h then ink x y c else 255
    offsetsAt = 8 + 2 + 12 * length entries + 4
    tilesAt = offsetsAt + 8 * tiles + B.length icc
    entries =
      [(256, 3, 1, w), (257, 3, 1, h), (258, 3, 1, 8), (259, 3, 1, 1), (262, 3, 1, 5), (277, 3, 1, 4), (284, 3, 1, if planar then 2 else 1), (322, 3, 1, 16), (323, 3, 1, 16), (324, 4, tiles, offsetsAt), (325, 4, tiles, offsetsAt + 4 * tiles), (34675, 7, B.length icc, offsetsAt + 8 * tiles)]
    entry (tag, kind, count, value) = le 2 tag <> le 2 kind <> le 4 count <> le 4 value

linearTrc :: ByteString -> ByteString
linearTrc icc = foldl' (\p at -> B.take (at + 12) p <> foldMap (be 4) [0x10000, 0x10000, 0, 0x10000, 0] <> B.drop (at + 32) p) icc curves
  where
    curves = [number (B.drop (136 + 12 * i) icc) | i <- [0 .. number (B.drop 128 icc) - 1], B.take 4 (B.drop (132 + 12 * i) icc) `elem` ["rTRC", "gTRC", "bTRC"]]
    number = B.foldl' (\n b -> n * 256 + fromIntegral b) 0 . B.take 4

greyTiff :: Int -> (Int, Int) -> ByteString
greyTiff orientation (w, h) = tiffWith entries <> B.pack [fromIntegral (x * 40 + y) | y <- [0 .. h - 1], x <- [0 .. w - 1]]
  where
    entries = [(256, 3, w), (257, 3, h), (258, 3, 8), (259, 3, 1), (262, 3, 1), (273, 4, 8 + 2 + 12 * 10 + 4), (274, 3, orientation), (277, 3, 1), (278, 3, h), (279, 4, w * h)]

stripedTiff :: (Int, Int) -> Int -> ByteString
stripedTiff (w, h) rows = "II*\0" <> le 4 8 <> le 2 (length entries) <> foldMap entry entries <> le 4 0 <> foldMap (le 4) offsets <> foldMap (le 4) counts <> pixels
  where
    strips = (h + rows - 1) `div` rows
    offsetsAt = 8 + 2 + 12 * length entries + 4
    pixelsAt = offsetsAt + 8 * strips
    offsets = [pixelsAt + i * rows * w | i <- [0 .. strips - 1]]
    counts = [min rows (h - i * rows) * w | i <- [0 .. strips - 1]]
    entries = [(256, 3, 1, w), (257, 3, 1, h), (258, 3, 1, 8), (259, 3, 1, 1), (262, 3, 1, 1), (273, 4, strips, offsetsAt), (277, 3, 1, 1), (278, 3, 1, rows), (279, 4, strips, offsetsAt + 4 * strips)]
    entry (tag, kind, count, value) = le 2 tag <> le 2 kind <> le 4 count <> le 4 value
    pixels = B.pack [fromIntegral (x * 3 + y * 5) | y <- [0 .. h - 1], x <- [0 .. w - 1]]

reversedRowsTiff :: (Int, Int) -> ByteString
reversedRowsTiff (w, h) = "II*\0" <> le 4 8 <> le 2 (length entries) <> foldMap entry entries <> le 4 0 <> foldMap (le 4) offsets <> foldMap (le 4) counts <> foldMap row [h - 1, h - 2 .. 0]
  where
    offsetsAt = 8 + 2 + 12 * length entries + 4
    pixelsAt = offsetsAt + 8 * h
    offsets = [pixelsAt + (h - 1 - y) * w | y <- [0 .. h - 1]]
    counts = replicate h w
    entries = [(256, 3, 1, w), (257, 3, 1, h), (258, 3, 1, 8), (259, 3, 1, 1), (262, 3, 1, 1), (273, 4, h, offsetsAt), (277, 3, 1, 1), (278, 3, 1, 1), (279, 4, h, offsetsAt + 4 * h)]
    entry (tag, kind, count, value) = le 2 tag <> le 2 kind <> le 4 count <> le 4 value
    row y = B.pack [fromIntegral (x * 3 + y * 5) | x <- [0 .. w - 1]]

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

readFrame :: Frames -> PixelFormat -> (Int, Int) -> IO (Either Failure (V.Vector Word8, Int))
readFrame frames pixelFormat (w, h) = do
  buffer <- VM.new (w * h * 4)
  duration <- VM.unsafeWith buffer \p -> nextFrame frames pixelFormat p (w * 4) h
  pixels <- V.freeze buffer
  pure $ (pixels,) <$> duration

readPaddedFrame :: Frames -> (Int, Int) -> Int -> IO (Either Failure (V.Vector Word8, V.Vector Word8))
readPaddedFrame frames (w, h) padding = do
  buffer <- VM.replicate (h * stride) 0xA5
  duration <- VM.unsafeWith buffer \p -> nextFrame frames PremultipliedRGBA p stride h
  bytes <- V.freeze buffer
  let rows = V.concat [V.slice (y * stride) (w * 4) bytes | y <- [0 .. h - 1]]
      pads = V.concat [V.slice (y * stride + w * 4) padding bytes | y <- [0 .. h - 1]]
  pure $ (rows, pads) <$ duration
  where
    stride = w * 4 + padding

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

testCall :: Limits -> (Ptr () -> CString -> IO CInt) -> IO (Either Failure ())
testCall = testCallAs CallDisplay

testCallAs :: CallKind -> Limits -> (Ptr () -> CString -> IO CInt) -> IO (Either Failure ())
testCallAs kind limits call = withCallLimits kind limits \l -> allocaBytes #{const SANDBOX_MESSAGE_SIZE} \message -> do
  status <- call l message
  if status == 0 then pure (Right ()) else Left . statusFailure status <$> peekCAString message

loadSandboxByte :: Limits -> Word32 -> IO (Either Failure Word32)
loadSandboxByte limits address = with 0 \value -> do
  r <- testCall limits \l message -> sandboxLoad l address value message
  traverse (const $ peek value) r

loadSandboxReplaced :: Limits -> Word32 -> IO (Either Failure ())
loadSandboxReplaced limits replaced = testCall limits \l message -> sandboxLoadReplaced l replaced message

spinSandbox :: Limits -> IO (Either Failure ())
spinSandbox limits = testCall limits \l -> sandboxSpin l 0

treeSandbox :: Limits -> Word32 -> IO (Either Failure Word32)
treeSandbox limits depth = with 0 \value -> do
  r <- testCall limits \l message -> sandboxTree l depth value message
  traverse (const $ peek value) r

growSandbox :: Limits -> Word32 -> IO (Either Failure Word32)
growSandbox limits iterations = with 0 \pages -> do
  r <- testCall limits \l message -> sandboxGrow l iterations pages message
  traverse (const $ peek pages) r

colourTableError :: Limits -> ByteString -> IO (Either Failure Word32)
colourTableError limits icc = BU.unsafeUseAsCStringLen icc \(buf, len) -> with 0 \difference -> do
  r <- testCall limits \l message -> sandboxColourError l (castPtr buf) (fromIntegral len) difference message
  traverse (const $ peek difference) r

trapAfterFailures :: Limits -> ByteString -> IO (Either Failure ())
trapAfterFailures limits bytes = BU.unsafeUseAsCStringLen bytes \(buf, len) ->
  testCall limits \l message -> sandboxTrapAfterFailures l (castPtr buf) (fromIntegral len) message

readSandboxHeader :: Limits -> Word32 -> ByteString -> [Word32] -> IO (Either Failure ImageHeader)
readSandboxHeader limits address bytes formats = BU.unsafeUseAsCStringLen bytes \(buf, len) -> withArrayLen formats \count formatsPtr -> allocaBytes #{size sandbox_header} \header -> do
  r <- testCall limits \l message -> sandboxReadHeader l address (castPtr buf) (fromIntegral len) formatsPtr (fromIntegral count) header message
  either (pure . Left) (const $ peekHeader header) r

readSandboxStart :: Limits -> Word32 -> (Word32, Word32) -> Word32 -> (Word32, Word32) -> Word32 -> Word32 -> ByteString -> IO (Either Failure ())
readSandboxStart limits format (w, h) orientation (boxWidth, boxHeight) playback address bytes = BU.unsafeUseAsCStringLen bytes \(buf, len) ->
  testCall limits \l message -> sandboxReadStart l format w h orientation boxWidth boxHeight playback address (castPtr buf) (fromIntegral len) message

readSandboxFrame :: Limits -> (Word32, Word32) -> Word32 -> ByteString -> IO (Either Failure ())
readSandboxFrame limits (w, h) address bytes = BU.unsafeUseAsCStringLen bytes \(buf, len) ->
  testCall limits \l message -> sandboxReadFrame l w h address (castPtr buf) (fromIntegral len) message

readSandboxPrepared :: Limits -> Word32 -> Word32 -> Word32 -> ByteString -> IO (Either Failure (Word32, String))
readSandboxPrepared limits count maxSize address bytes = BU.unsafeUseAsCStringLen bytes \(buf, len) -> with 0 \size ->
  allocaBytes #{const SANDBOX_MESSAGE_SIZE} \outputMessage -> do
    r <- testCall limits \l message -> sandboxReadPrepared l count maxSize address (castPtr buf) (fromIntegral len) size outputMessage message
    traverse (const $ (,) <$> peek size <*> peekCAString outputMessage) r

foreign import ccall safe "sandbox_load" sandboxLoad :: Ptr () -> Word32 -> Ptr Word32 -> CString -> IO CInt

foreign import ccall safe "sandbox_load_replaced" sandboxLoadReplaced :: Ptr () -> Word32 -> CString -> IO CInt

foreign import ccall unsafe "host_fail_next_worker_set" failNextWorkerSet :: IO ()

foreign import ccall safe "sandbox_signal_workers" sandboxSignalWorkers :: Word32 -> IO Word32

foreign import ccall unsafe "sandbox_crowd_one_cpu" sandboxCrowdOneCpu :: Word32 -> IO CInt

foreign import ccall unsafe "sandbox_end_crowd" sandboxEndCrowd :: IO ()

foreign import ccall safe "sandbox_call_priority" sandboxCallPriority :: Ptr () -> CInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> CString -> IO CInt

foreign import ccall safe "sandbox_spin" sandboxSpin :: Ptr () -> CSize -> CString -> IO CInt

foreign import ccall safe "sandbox_tree" sandboxTree :: Ptr () -> Word32 -> Ptr Word32 -> CString -> IO CInt

foreign import ccall safe "sandbox_grow" sandboxGrow :: Ptr () -> Word32 -> Ptr Word32 -> CString -> IO CInt

foreign import ccall safe "sandbox_colour_error" sandboxColourError :: Ptr () -> Ptr Word8 -> CSize -> Ptr Word32 -> CString -> IO CInt

foreign import ccall safe "sandbox_trap_after_failures" sandboxTrapAfterFailures :: Ptr () -> Ptr Word8 -> CSize -> CString -> IO CInt

foreign import ccall safe "sandbox_read_header" sandboxReadHeader :: Ptr () -> Word32 -> Ptr Word8 -> Word32 -> Ptr Word32 -> Word32 -> Ptr () -> CString -> IO CInt

foreign import ccall safe "sandbox_read_start" sandboxReadStart :: Ptr () -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Ptr Word8 -> Word32 -> CString -> IO CInt

foreign import ccall safe "sandbox_read_frame" sandboxReadFrame :: Ptr () -> Word32 -> Word32 -> Word32 -> Ptr Word8 -> Word32 -> CString -> IO CInt

foreign import ccall safe "sandbox_read_prepared" sandboxReadPrepared :: Ptr () -> Word32 -> Word32 -> Word32 -> Ptr Word8 -> Word32 -> Ptr Word32 -> CString -> CString -> IO CInt

foreign import ccall safe "sandbox_write_rows" sandboxWriteRows :: Ptr () -> Word32 -> Word32 -> Word32 -> Word32 -> CInt -> Word32 -> Ptr Word8 -> Word32 -> Ptr Word32 -> Word32 -> Ptr Word8 -> CSize -> CString -> IO CInt

foreign import ccall safe "sandbox_start" startStill :: Ptr () -> Word32 -> Word32 -> Word32 -> Word64 -> Ptr () -> IO CInt

foreign import ccall safe "sandbox_next" nextStill :: Ptr () -> Word64 -> Word32 -> Ptr Word8 -> CSize -> Word32 -> Ptr Word32 -> IO CInt

foreign import ccall unsafe "sandbox_memory_bytes" memoryBytes :: Ptr () -> IO Word64

foreign import ccall unsafe "sandbox_initial_memory" sandboxInitialMemory :: IO Word64

foreign import ccall unsafe "sandbox_now_ns" sandboxNowNs :: IO Word64

foreign import ccall unsafe "sandbox_trunc_sat_lanes" truncSatLanes :: Ptr Float -> Ptr Word32 -> CSize -> IO ()
