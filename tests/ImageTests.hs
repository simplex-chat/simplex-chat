{-# LANGUAGE OverloadedStrings #-}

module ImageTests where

import Codec.Picture (DynamicImage (..), Image (..), Pixel8, PixelCMYK8, PixelRGB16 (..), PixelRGB8 (..), PixelRGBA16 (..), PixelRGBA8 (..), convertRGB8, convertRGBA8, decodeImage, dynamicMap, encodeBitmap, encodeGifImage, generateImage, pixelAt)
import Codec.Picture.JPEGTurbo (encodeRGB)
import Codec.Picture.Jpg (encodeDirectJpegAtQualityWithMetadata, encodeJpegAtQuality)
import Codec.Picture.Png (encodePng)
import Codec.Picture.Types (convertImage, extractLumaPlane)
import Control.Exception (bracket)
import Control.Monad (forM, forM_, when)
import Control.Monad.Except (runExceptT)
import Data.Bits (complement, shiftR, testBit, xor)
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64.Lazy as LB64
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.Either (isLeft, isRight)
import qualified Data.Text as T
import Data.Word (Word32)
import Simplex.Chat.Image
import Simplex.Chat.Library.Commands (fixedImagePreview, imagePreview)
import Simplex.Chat.Types (ImageData (..))
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.File (CryptoFile (..))
import qualified Simplex.Messaging.Crypto.File as CF
import System.FilePath ((</>))
import System.IO (IOMode (..), hClose, openFile)
import System.Info (arch)
import System.Process (callProcess)
import System.Timeout (timeout)
import Test.Hspec
import UnliftIO.STM (atomically)
import UnliftIO.Temporary (withTempDirectory)

imageTests :: Spec
imageTests = do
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
    it "should keep the bytes of each output" testOutputDigests
  describe "image preview" $ do
    it "should generate preview of an image file" $ testFilePreview $ CryptoFile "tests/fixtures/test.jpg" Nothing
    it "should generate preview of an encrypted image file" testEncryptedFilePreview
    it "should keep the fixed preview when the file is not an image" $
      imagePreview (CryptoFile "tests/fixtures/test.pdf" Nothing) `shouldReturn` fixedImagePreview
    it "should stop an image preview at its time limit" testImagePreviewTimeLimit
  describe "JPEG decoding" $ do
    it "should decode JPEG at the display size" testJpegDisplaySize
    it "should decode JPEG colour spaces" testJpegColourSpaces
    it "should refuse unsupported and malformed JPEG" testJpegRefused
    it "should apply EXIF orientation of JPEG" testJpegOrientation
  describe "PNG decoding" $ do
    it "should decode PNG as JuicyPixels does" testPngDecoding
    it "should refuse malformed PNG and other formats" testPngRefused
  describe "scaling" $ do
    it "should crop to the centre square" testCropToSquare
  describe "colour profiles" $ do
    it "should write the Display P3 profile for Display P3 JPEG" testJpegProfile
    it "should write the Display P3 profile for Display P3 PNG" testPngProfile
    it "should drop colour profiles other than Display P3" testProfileDropped
    it "should drop the Display P3 profile above a tenth of the limit" testProfileAboveLimit
    it "should ignore inconsistent JPEG colour profiles" testJpegProfileInconsistent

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

testOutputDigests :: IO ()
testOutputDigests = do
  fixtures <- forM ["test.jpg", "logo-large-rgba.png", "preview-issue1.png"] $ \name -> do
    Right (img, profile) <- decodeResizable =<< B.readFile ("tests/fixtures/" <> name)
    outputDigests name img profile
  Right (p3, CPDisplayP3) <- decodeResizable . withIccProfile [iccChunk 1 1 p3Profile] =<< B.readFile "tests/fixtures/test.jpg"
  p3Digests <- outputDigests "test.jpg with Display P3" p3 CPDisplayP3
  generated <- mapM (\(name, img) -> outputDigests name img CPNone) [("generated RGB 640x480", rgb 640 480), ("generated RGBA 500x300", rgba 500 300), ("generated RGB 4400x300", rgb 4400 300), ("generated RGBA 4400x300", rgba 4400 300)]
  orientationJpeg <- encodeRGB 90 Nothing $ generateImage (\x y -> PixelRGB8 (fromIntegral $ x * 3) (fromIntegral $ y * 5) (fromIntegral $ x * y)) 320 240
  oriented <- forM [2 .. 8] $ \orientation -> do
    Right (img, profile) <- decodeResizable $ withExif False 8 orientation orientationJpeg
    digestsOf previewAndFile ("JPEG 320x240 with EXIF orientation " <> show orientation) img profile
  Right (opaque, CPNone) <- decodeResizable . LB.toStrict . encodePng $ generateImage (\x y -> PixelRGBA8 (fromIntegral $ x * 3) (fromIntegral $ y * 5) (fromIntegral $ x * y) 255) 640 480
  opaqueDigests <- digestsOf previewAndFile "opaque RGBA PNG 640x480" opaque CPNone
  halved <- resizeImage IFJpeg 350 noise CPNone
  concat (fixtures <> [p3Digests] <> generated <> oriented <> [opaqueDigests]) <> [("noise 300x200, file JPEG 350", either ("refused: " <>) digest halved)] `shouldBe` expectedDigests
  where
    rgb w h = ImageRGB8 $ generateImage (\x y -> PixelRGB8 (fromIntegral $ x * 3) (fromIntegral $ y * 5) (fromIntegral $ x * y)) w h
    rgba w h = ImageRGBA8 $ generateImage (\x y -> PixelRGBA8 (fromIntegral $ x * 3) (fromIntegral $ y * 5) (fromIntegral $ x + y) (fromIntegral $ (x * y) `div` 7)) w h
    noise = ImageRGB8 $ generateImage (\x y -> PixelRGB8 (noiseAt x y 0) (noiseAt x y 1) (noiseAt x y 2)) 300 200
    noiseAt x y c = fromIntegral ((((x * 73856093) `xor` (y * 19349663) `xor` (c * 83492791)) :: Int) `shiftR` 7)
    outputDigests = digestsOf outputs
    digestsOf outs name img profile =
      forM outs $ \(output, resize) -> (\r -> (name <> ", " <> output, either ("refused: " <>) digest r)) <$> resize img profile
    previewAndFile = filter ((`elem` ["data URI 12500", "file auto 261120"]) . fst) outputs
    outputs =
      [ ("data URI 12500", resizeImageDataUri 12500),
        ("data URI 14000", resizeImageDataUri 14000),
        ("file auto 261120", \img -> resizeImage (imageFormat img) 261120 img),
        ("file JPEG 10000", resizeImage IFJpeg 10000),
        ("file JPEG 20000", resizeImage IFJpeg 20000),
        ("file PNG 10000", resizeImage IFPng 10000),
        ("square data URI 12500", resizeImageDataUri 12500 . cropToSquare)
      ]
    digest s = show (LB.length s) <> ":" <> LB.unpack (LB.take 16 $ LB64.encode $ LB.fromStrict $ C.sha256Hash $ LB.toStrict s)
    expectedDigests =
      [ ("test.jpg, data URI 12500", "12134:H0aBgvnKUOWG1khl"),
        ("test.jpg, data URI 14000", "13910:cBML3rVK1xt9KoHF"),
        ("test.jpg, file auto 261120", "158657:hZCoPmvl1rbqzT30"),
        ("test.jpg, file JPEG 10000", "9917:Utrp8vCoW8PKOHqY"),
        ("test.jpg, file JPEG 20000", "19718:+IjAwue0orKx70HD"),
        ("test.jpg, file PNG 10000", "9990:+1gnzU5LKJ5TrjXS"),
        ("test.jpg, square data URI 12500", "12294:cJmv22FxJC6iAIgB"),
        ("logo-large-rgba.png, data URI 12500", "12426:i92xoCCXYf7iauM0"),
        ("logo-large-rgba.png, data URI 14000", "12430:nEyJ6NX0chEykwod"),
        ("logo-large-rgba.png, file auto 261120", "23613:eHeO6T9bkiR9mbyT"),
        ("logo-large-rgba.png, file JPEG 10000", "9814:TcojScI2CSDDnqWR"),
        ("logo-large-rgba.png, file JPEG 20000", "19894:/nnrG5DVVOQe+qWC"),
        ("logo-large-rgba.png, file PNG 10000", "9238:kfeQBMcqFXtimQrE"),
        ("logo-large-rgba.png, square data URI 12500", "5050:4Rokit3EPV9QY6DR"),
        ("preview-issue1.png, data URI 12500", "12314:ynq7gS4xi//9GzqG"),
        ("preview-issue1.png, data URI 14000", "13642:N5TAN92qIydLnB9l"),
        ("preview-issue1.png, file auto 261120", "64294:4pfdzF6M6rDtNeQA"),
        ("preview-issue1.png, file JPEG 10000", if arch == "aarch64" then "9838:ZXg6i/rhA+D2IWDS" else "9837:DJPPq+LRAmrEmoBN"),
        ("preview-issue1.png, file JPEG 20000", "19476:zLNXZdV8jIA3JyhO"),
        ("preview-issue1.png, file PNG 10000", "9903:vseD/jNH9NnsdWPt"),
        ("preview-issue1.png, square data URI 12500", "12214:2XYyiyTBwkpKwfjC"),
        ("test.jpg with Display P3, data URI 12500", "12154:Hp/3s4nCvfMWhowE"),
        ("test.jpg with Display P3, data URI 14000", "13682:Ptw4UZYl0LU36w5k"),
        ("test.jpg with Display P3, file auto 261120", "159155:m2gKDblw8T3kfc5T"),
        ("test.jpg with Display P3, file JPEG 10000", "9933:dYHJwGR7P3vBh/s6"),
        ("test.jpg with Display P3, file JPEG 20000", "19942:ImGbBbTZg2Y6X62J"),
        ("test.jpg with Display P3, file PNG 10000", "9856:QowqvmKVh4J8I0hQ"),
        ("test.jpg with Display P3, square data URI 12500", "12318:InYwh2kMQOsT8R6r"),
        ("generated RGB 640x480, data URI 12500", "12474:a3UuivYXqHJou5kY"),
        ("generated RGB 640x480, data URI 14000", "13734:xrPl2QtoLnAUocqY"),
        ("generated RGB 640x480, file auto 261120", "156838:4HFtHA0PzJgJ5rS9"),
        ("generated RGB 640x480, file JPEG 10000", "9721:ldReaqSKyvFhd6G7"),
        ("generated RGB 640x480, file JPEG 20000", "19923:DwrniqJw6Vwl5xev"),
        ("generated RGB 640x480, file PNG 10000", "9945:ovuvs/MqeC41U4VT"),
        ("generated RGB 640x480, square data URI 12500", "12218:36Xc5KhlYHozbOG+"),
        ("generated RGBA 500x300, data URI 12500", "12406:G6vVxoDWxokjsPU6"),
        ("generated RGBA 500x300, data URI 14000", "13626:ENuNWN+9jrgEVtvr"),
        ("generated RGBA 500x300, file auto 261120", "36941:JJP4MX/9D+PIDCJ1"),
        ("generated RGBA 500x300, file JPEG 10000", "9960:q/lpJOBxVQ+cMIEH"),
        ("generated RGBA 500x300, file JPEG 20000", "19415:D0dVFxWq3FejxFu0"),
        ("generated RGBA 500x300, file PNG 10000", "9671:gwsMPdGzZrLEVY2S"),
        ("generated RGBA 500x300, square data URI 12500", "12254:hXtYwXmUJCdjca4Q"),
        ("generated RGB 4400x300, data URI 12500", "12318:bF81+gYdUlzEXBxi"),
        ("generated RGB 4400x300, data URI 14000", "11986:+mxU078IVkKh2FJl"),
        ("generated RGB 4400x300, file auto 261120", "134797:2kgNQKtpe6M8+JQq"),
        ("generated RGB 4400x300, file JPEG 10000", "9777:wy7d4Afp9X8CYRRC"),
        ("generated RGB 4400x300, file JPEG 20000", "19853:EfgGpJV02pZA4WG6"),
        ("generated RGB 4400x300, file PNG 10000", "5349:j5U83QgmnudS/7IV"),
        ("generated RGB 4400x300, square data URI 12500", "12414:rzD/bPqOl4u25cPG"),
        ("generated RGBA 4400x300, data URI 12500", "12410:s4dBA/xmYYYkmg4a"),
        ("generated RGBA 4400x300, data URI 14000", "13790:SntGcGDoG7/pBCzr"),
        ("generated RGBA 4400x300, file auto 261120", "255019:r1B4P6TfH79bZIWh"),
        ("generated RGBA 4400x300, file JPEG 10000", "9901:XWbTQXPIDJfea1nQ"),
        ("generated RGBA 4400x300, file JPEG 20000", "18702:D3yMOxyQIpdocBNx"),
        ("generated RGBA 4400x300, file PNG 10000", "9764:a/MBNHNogm4BSvqK"),
        ("generated RGBA 4400x300, square data URI 12500", "12066:Mavd8hl8FbejC0Wt"),
        ("JPEG 320x240 with EXIF orientation 2, data URI 12500", "12414:g22l5McePtHa5YgI"),
        ("JPEG 320x240 with EXIF orientation 2, file auto 261120", "31447:QLr2edJZmPTFy38v"),
        ("JPEG 320x240 with EXIF orientation 3, data URI 12500", "12402:8nOUA/LvgA2XiNUL"),
        ("JPEG 320x240 with EXIF orientation 3, file auto 261120", "31408:7HCEjZQSTevhYdBm"),
        ("JPEG 320x240 with EXIF orientation 4, data URI 12500", "12410:3arLs8ObNtvFhuhR"),
        ("JPEG 320x240 with EXIF orientation 4, file auto 261120", "31451:LhKO7sNGe9eq4equ"),
        ("JPEG 320x240 with EXIF orientation 5, data URI 12500", "12246:g0BhTLQscp2A+Lqf"),
        ("JPEG 320x240 with EXIF orientation 5, file auto 261120", "31583:UTjhxsGBZPzvyblt"),
        ("JPEG 320x240 with EXIF orientation 6, data URI 12500", "12370:bqbEaokPFnd5qACl"),
        ("JPEG 320x240 with EXIF orientation 6, file auto 261120", "31564:qb7apxVEujDGCpd7"),
        ("JPEG 320x240 with EXIF orientation 7, data URI 12500", "12294:FM0IdPWgzM8wxIno"),
        ("JPEG 320x240 with EXIF orientation 7, file auto 261120", "31586:dYs9ZXndASaoDAtm"),
        ("JPEG 320x240 with EXIF orientation 8, data URI 12500", "12326:N6uurD0hW5bQ11dt"),
        ("JPEG 320x240 with EXIF orientation 8, file auto 261120", "31536:Rokx2I8xpdlJOh2p"),
        ("opaque RGBA PNG 640x480, data URI 12500", "12474:a3UuivYXqHJou5kY"),
        ("opaque RGBA PNG 640x480, file auto 261120", "156838:4HFtHA0PzJgJ5rS9"),
        ("noise 300x200, file JPEG 350", "349:09rS4DQNWYzSssr0")
      ]

testFilePreview :: CryptoFile -> IO ()
testFilePreview f = do
  ImageData preview <- imagePreview f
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
    timeout 100000 (imagePreview $ CryptoFile path Nothing) `shouldReturn` Nothing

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

pngShortImageData :: B.ByteString
pngShortImageData = pngWithSides 2048 2048 $ blankPng 2048 1

pngSideAbove16384 :: B.ByteString
pngSideAbove16384 = pngWithSides 65537 65537 $ blankPng 1 1

blankPng :: Int -> Int -> B.ByteString
blankPng w h = LB.toStrict $ encodePng (generateImage (\_ _ -> 0) w h :: Image Pixel8)

pngWithSides :: Int -> Int -> B.ByteString -> B.ByteString
pngWithSides w h png = B.take 8 png <> pngChunk "IHDR" (bigEndian 4 w <> bigEndian 4 h <> B.take 5 (B.drop 24 png)) <> B.drop 33 png

pngWithIccProfile :: B.ByteString -> B.ByteString -> B.ByteString
pngWithIccProfile profile png = B.take 33 png <> pngChunk "iCCP" ("test\0\0" <> zlibStored profile) <> B.drop 33 png

pngChunk :: B.ByteString -> B.ByteString -> B.ByteString
pngChunk name body = bigEndian 4 (B.length body) <> name <> body <> bigEndian 4 (fromIntegral $ crc32 $ name <> body)

crc32 :: B.ByteString -> Word32
crc32 = complement . B.foldl' (\c b -> iterate step (c `xor` fromIntegral b) !! 8) 0xffffffff
  where
    step c = if testBit c 0 then 0xedb88320 `xor` shiftR c 1 else shiftR c 1

zlibStored :: B.ByteString -> B.ByteString
zlibStored s = "\x78\x01\x01" <> B.reverse (bigEndian 2 n) <> B.reverse (bigEndian 2 $ 65535 - n) <> s <> bigEndian 4 (b * 65536 + a)
  where
    n = B.length s
    (a, b) = B.foldl' (\(x, y) w -> let x' = (x + fromIntegral w) `mod` 65521 in (x', (y + x') `mod` 65521)) (1, 0) s

withIccProfile :: [B.ByteString] -> B.ByteString -> B.ByteString
withIccProfile chunks jpeg = B.take 2 jpeg <> B.concat ["\xFF\xE2" <> bigEndian 2 (14 + B.length c) <> "ICC_PROFILE\0" <> c | c <- chunks] <> B.drop 2 jpeg

iccChunk :: Int -> Int -> B.ByteString -> B.ByteString
iccChunk n count profile = B.pack [fromIntegral n, fromIntegral count] <> profile

bigEndian :: Int -> Int -> B.ByteString
bigEndian n v = B.pack [fromIntegral (v `shiftR` (8 * i)) | i <- [n - 1, n - 2 .. 0]]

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
displayP3File = "src/Simplex/Chat/Image/DisplayP3-v4.icc"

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
