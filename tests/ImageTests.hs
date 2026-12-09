{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

module ImageTests where

import ChatTests.Utils (writeFixture)
import Codec.Picture (DynamicImage (..), GifDelay, GifLooping (..), Image (..), Palette, Pixel8, PixelCMYK8 (..), PixelRGB16 (..), PixelRGB8 (..), PixelRGBA16 (..), PixelRGBA8 (..), PixelYA8 (..), convertRGB8, convertRGBA8, decodeImage, dynamicMap, encodeBitmap, encodeTiff, generateImage, pixelAt, pixelMap)
import Codec.Picture.Gif (GifDisposalMethod (..), GifEncode (..), GifFrame (..), encodeComplexGifImage)
import Codec.Picture.JPEGTurbo (encodeRGB)
import Codec.Picture.Jpg (encodeDirectJpegAtQualityWithMetadata, encodeJpegAtQuality)
import Codec.Picture.Png (encodeDynamicPng, encodePng)
import Codec.Picture.Types (convertImage, extractLumaPlane, pixelFold, pixelFoldMap)
import Control.Exception (bracket)
import Control.Monad (forM, forM_, when, (<=<))
import Control.Monad.Except (runExceptT)
import Crypto.Hash (Digest, MD5, hash, hashlazy)
import qualified Data.Aeson as J
import Data.Bits (complement, shiftR, testBit, xor)
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Base64.Lazy as LB64
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.Either (isLeft, isRight)
import Data.Int (Int64)
import Data.List (isSuffixOf, sortOn)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Word (Word32, Word8)
import Foreign.C (peekCAString, withCString)
import Simplex.Chat.Image
import Simplex.Chat.Library.Commands (fixedImagePreview, imagePreview, loadImageData)
import Simplex.Chat.Mobile.File (PreparedImageResult (PIResult), cChatImagePrepare, cChatResizeImageFile, cChatResizeImageFileUri)
import Simplex.Chat.Types (ImageData (..))
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.File (CryptoFile (..))
import qualified Simplex.Messaging.Crypto.File as CF
import System.FilePath ((</>))
import System.IO (IOMode (..), hClose, openFile)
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
    it "should record the pictures prepared for sending and for profiles" testPreparedPictures
    it "should set the deadline of a call from the picture's pixels" testDeadlineFromPixels
  describe "image preview" $ do
    it "should generate preview of an image file" $ testFilePreview $ CryptoFile "tests/fixtures/test.jpg" Nothing
    it "should generate preview of an encrypted image file" testEncryptedFilePreview
    it "should keep the fixed preview when the file is not an image" $
      imagePreview pickedImageLimits (CryptoFile "tests/fixtures/test.pdf" Nothing) `shouldReturn` fixedImagePreview
    it "should stop an image preview at its time limit" testImagePreviewTimeLimit
  describe "JPEG decoding" $ do
    it "should decode JPEG at the display size" testJpegDisplaySize
    it "should decode JPEG colour spaces" testJpegColourSpaces
    it "should refuse unsupported and malformed JPEG" testJpegRefused
    it "should decode JPEG past the warnings of libjpeg-turbo" testJpegWarnings
    it "should decode Adobe CMYK JPEG in its colours" testJpegAdobeCmyk
    it "should apply EXIF orientation of JPEG" testJpegOrientation
  describe "PNG decoding" $ do
    it "should decode PNG as JuicyPixels does" testPngDecoding
    it "should refuse malformed PNG and other formats" testPngRefused
    it "should decode the pixels of PNG cut off after them" testPngCutOff
    it "should decode PNG at the display size" testPngDisplaySize
    it "should decode interlaced PNG as the same image without interlacing" testPngInterlaced
    it "should refuse interlaced PNG above the memory limit" testPngInterlacedMemory
  describe "WebP decoding" $ do
    it "should decode WebP as libwebp does" testWebpDecoding
    it "should decode WebP at the display size" testWebpDisplaySize
    it "should decode the first frame of animated WebP" testWebpAnimation
    it "should write the Display P3 profile for Display P3 WebP" testWebpProfile
    it "should apply EXIF orientation of WebP" testWebpOrientation
    it "should ignore ICCP and EXIF chunks without their VP8X flags" testWebpChunksWithoutFlags
    it "should refuse malformed and oversized WebP" testWebpRefused
  describe "GIF decoding" $ do
    it "should decode the first frame of GIF" testGifFirstFrame
    it "should decode GIF at the display size" $ testDisplaySizeOf $ \(w, h) -> gifAnimation (w, h) LoopingNever [gifFrame (w, h) 0 $ \_ _ -> 2]
  describe "BMP decoding" $ do
    it "should decode BMP as JuicyPixels does" testBmpDecoding
    it "should decode BMP at the display size" $ testDisplaySizeOf $ LB.toStrict . encodeBitmap . blueImage
  describe "TIFF decoding" $ do
    it "should decode TIFF as JuicyPixels does" testTiffDecoding
    it "should decode TIFF at the display size" $ testDisplaySizeOf $ LB.toStrict . encodeTiff . blueImage
    it "should apply the orientation of TIFF" testTiffOrientation
    it "should decode Deflate, JPEG, floating-point and CCITT TIFF" testTiffLayouts
    it "should refuse camera RAW files" testCameraRawRefused
  describe "scaling" $ do
    it "should keep premultiplied colours within alpha when resizing" testResizePremultiplied
    it "should crop to the centre square" testCropToSquare
    it "should fit a shared picture within 2000 pixels" testSharedPicture
  describe "colour profiles" $ do
    it "should write the Display P3 profile for Display P3 JPEG" testJpegProfile
    it "should write the Display P3 profile for Display P3 PNG" testPngProfile
    it "should drop colour profiles other than Display P3" testProfileDropped
    it "should convert the colours of other profiles to sRGB or Display P3" testProfileConverted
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
      Right image <- prepareOne pickedImageLimits False (PreparedBytes Nothing 261120) (pngWithProfile img CPNone)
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

testPreparedPictures :: IO ()
testPreparedPictures = withTempDirectory "tests/tmp" "prepared" $ \dir -> do
  mozjpeg <- encodeRGB 90 Nothing $ generateImage shades 1600 1200
  let generated =
        [ ("shades-4321x3001.jpg", baselineJpeg $ generateImage shades 4321 3001),
          ("rotated-640x480.jpg", let jpeg = baselineJpeg (generateImage shades 640 480) in B.take 2 jpeg <> orientation6 <> B.drop 2 jpeg),
          ("mozjpeg-1600x1200.jpg", mozjpeg),
          ("grey-301x203.jpg", LB.toStrict $ encodeDirectJpegAtQualityWithMetadata 90 mempty (generateImage (\x y -> fromIntegral $ x * 3 + y * 5) 301 203 :: Image Pixel8)),
          ("alpha-4400x1200.png", LB.toStrict $ encodePng $ generateImage (\x y -> PixelRGBA8 (fromIntegral x) (fromIntegral y) 200 (fromIntegral $ x + y)) 4400 1200),
          ("opaque-900x700.png", LB.toStrict $ encodePng $ generateImage (\x y -> let PixelRGB8 r g b = shades x y in PixelRGBA8 r g b 255) 900 700),
          ("rgb16-300x200.png", LB.toStrict $ encodePng $ generateImage (\x y -> PixelRGB16 (fromIntegral $ x * 211) (fromIntegral $ y * 307) 40000) 300 200),
          ("grey-alpha-300x200.png", LB.toStrict $ encodePng $ generateImage (\x y -> PixelYA8 (fromIntegral x) (fromIntegral $ x + y)) 300 200),
          ("dct4-9001x603.jpg", baselineJpeg $ generateImage shades 9001 603),
          ("dct8-17300x200.jpg", baselineJpeg $ generateImage shades 17300 200),
          ("halved4-40000x100.jpg", baselineJpeg $ generateImage shades 40000 100),
          ("p3-640x480.jpg", withIccProfile [iccChunk 1 1 p3Profile] $ baselineJpeg $ generateImage shades 640 480),
          ("rotated-le-640x480.jpg", let jpeg = baselineJpeg (generateImage shades 640 480) in B.take 2 jpeg <> orientation6LE <> B.drop 2 jpeg),
          ("palette-trns-257x129.png", palettePng 257 129)
        ]
  written <- forM generated $ \(name, picture) -> (name, dir </> name) <$ B.writeFile (dir </> name) picture
  let files = [(name, "tests/fixtures" </> name) | name <- ["test.jpg", "logo.jpg", "logo-large-rgba.png", "preview-issue1.png"]] <> written
  recorded <- forM files $ \(name, path) -> do
    input <- B.readFile path
    outputs <- forM (prepared path) $ \(call, prepare) -> (,) call <$> prepare
    file <- withCString path $ \p -> peekCAString =<< cChatResizeImageFile p 261120 (-1)
    preview <- withCString path $ \p -> peekCAString =<< cChatResizeImageFileUri p 14000
    atOnce <- withCString path $ \p -> peekCAString =<< cChatImagePrepare p 0 261120 14000 0
    atOnce `shouldBe` LB.unpack (J.encode $ PIResult file preview)
    pure (name, M.fromList $ ("input", describedPicture input) : outputs)
  writeFixture "prepared-pictures" $ J.toJSON $ M.fromList recorded
  where
    shades x y = PixelRGB8 (fromIntegral $ x * 7 + y * 13) (fromIntegral $ x * y `mod` 251) (fromIntegral $ x + 3 * y `div` 2)
    orientation6 = B.concat ["\xFF\xE1", bigEndian 2 34, "Exif\0\0MM", bigEndian 2 42, bigEndian 4 8, bigEndian 2 1, bigEndian 2 0x0112, bigEndian 2 3, bigEndian 4 1, bigEndian 2 6, bigEndian 2 0, bigEndian 4 0]
    orientation6LE = B.concat ["\xFF\xE1", bigEndian 2 34, "Exif\0\0II", le 2 42, le 4 8, le 2 1, le 2 0x0112, le 2 3, le 4 1, le 2 6, le 2 0, le 4 0]
    le n = B.reverse . bigEndian n
    palettePng w h =
      B.concat
        [ "\x89PNG\r\n\x1a\n",
          pngChunk "IHDR" $ bigEndian 4 w <> bigEndian 4 h <> B.pack [8, 3, 0, 0, 0],
          pngChunk "PLTE" $ B.pack $ concat [[fromIntegral i, fromIntegral $ 255 - i, fromIntegral $ i * 7] | i <- [0 .. 255 :: Int]],
          pngChunk "tRNS" $ B.pack [fromIntegral $ i * 3 | i <- [0 .. 85 :: Int]],
          pngChunk "IDAT" $ zlibStored $ B.concat [B.pack $ 0 : [fromIntegral $ x + y | x <- [0 .. w - 1]] | y <- [0 .. h - 1]],
          pngChunk "IEND" ""
        ]
    prepared :: FilePath -> [(String, IO String)]
    prepared path =
      [ ("file", describedOutput <$> resized (\p -> cChatResizeImageFile p 261120 (-1))),
        ("preview", describedOutput <$> resized (`cChatResizeImageFileUri` 14000)),
        ("profile", either (const "Left") (\(ImageData t) -> describedOutput $ T.unpack t) <$> loadImageData path)
      ]
        <> concat [[("png", describedOutput <$> resized (\p -> cChatResizeImageFile p 261120 1)), ("jpeg", describedOutput <$> resized (\p -> cChatResizeImageFile p 261120 0))] | ".png" `isSuffixOf` path]
        <> [("wallpaper", describedOutput <$> resized (\p -> cChatResizeImageFile p 5000000 (-1))) | any (`isSuffixOf` path) ["shades-4321x3001.jpg", "mozjpeg-1600x1200.jpg"]]
      where
        resized prepare = withCString path $ peekCAString <=< prepare
    describedOutput s = case break (== ',') s of
      ("", "") -> ""
      (prefix, _ : b64) -> prefix <> " " <> fromBase64 b64
      _ -> fromBase64 s
    fromBase64 = either ("invalid base64: " <>) describedPicture . B64.decode . BS.pack
    describedPicture s = unwords [either (const "undecodable") (\img -> let (w, h) = imageSize img in show w <> "x" <> show h) (decodeImage s), show (B.length s), show (hash s :: Digest MD5)]

testFilePreview :: CryptoFile -> IO ()
testFilePreview f = do
  ImageData preview <- imagePreview pickedImageLimits f
  T.length preview `shouldSatisfy` (<= 14000)
  preview `shouldSatisfy` ("data:image/jpg;base64," `T.isPrefixOf`)

testEncryptedFilePreview :: IO ()
testEncryptedFilePreview = withTempDirectory "tests/tmp" "image-preview" $ \dir -> do
  args <- atomically . CF.randomArgs =<< C.newRandom
  let f = CryptoFile (dir </> "test.jpg") (Just args)
  Right () <- runExceptT . CF.writeFile f . LB.fromStrict =<< B.readFile "tests/fixtures/test.jpg"
  testFilePreview f

testDeadlineFromPixels :: IO ()
testDeadlineFromPixels = do
  pixelTimeoutMs prepareNsPerPixel pickedImageLimits (1, 1) `shouldBe` 10000
  pixelTimeoutMs prepareNsPerPixel pickedImageLimits (4267, 3039) `shouldBe` 658370
  pixelTimeoutMs prepareNsPerPixel pickedImageLimits (65535, 65535) `shouldBe` 13431772
  pixelTimeoutMs prepareNsPerPixel receivedImageLimits (4320, 4320) `shouldBe` 943120
  pixelTimeoutMs decodeNsPerPixel receivedImageLimits (4320, 4320) `shouldBe` 47324
  pixelTimeoutMs decodeNsPerPixel receivedImageLimits (65535, 65535) `shouldBe` 47324

testImagePreviewTimeLimit :: IO ()
testImagePreviewTimeLimit = withTempDirectory "tests/tmp" "image-preview" $ \dir -> do
  let path = dir </> "test.jpg"
  callProcess "mkfifo" [path]
  bracket (openFile path ReadWriteMode) hClose $ \_ ->
    timeout 100000 (imagePreview pickedImageLimits $ CryptoFile path Nothing) `shouldReturn` Nothing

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
  forM_ [progressive, baselineJpeg rgb, LB.toStrict $ encodeDirectJpegAtQualityWithMetadata 90 mempty $ extractLumaPlane rgb, LB.toStrict $ encodeDirectJpegAtQualityWithMetadata 90 mempty (convertImage rgb :: Image PixelCMYK8)] $ \jpeg ->
    fmap (imageSize . fst) <$> decodeResizable jpeg `shouldReturn` Right (64, 48)

testJpegRefused :: IO ()
testJpegRefused =
  forM_ inputs $ \input -> isLeft <$> decodeResizable input `shouldReturn` True
  where
    jpeg = baselineJpeg $ generateImage (\_ _ -> PixelRGB8 128 128 128) 64 48
    sof = B.length $ fst $ B.breakSubstring "\xFF\xC0" jpeg
    sos = B.length $ fst $ B.breakSubstring "\xFF\xDA" jpeg
    patchAt i bytes = B.take i jpeg <> B.pack bytes <> B.drop (i + length bytes) jpeg
    sides w h = patchAt (sof + 5) $ concatMap (\v -> [fromIntegral (v `shiftR` 8), fromIntegral v]) [h, w :: Int]
    inputs =
      [ patchAt (sof + 4) [12],
        patchAt (sof + 1) [0xC3],
        sides 65501 16,
        sides 16385 16384,
        B.take sos jpeg
      ]

testJpegWarnings :: IO ()
testJpegWarnings = do
  let jpeg = baselineJpeg $ generateImage quadrant 64 32
      sof = B.length $ fst $ B.breakSubstring "\xFF\xC0" jpeg
      sos = B.length $ fst $ B.breakSubstring "\xFF\xDA" jpeg
  Right (img, _) <- decodeResizable jpeg
  forM_ [B.init jpeg, B.take sof jpeg <> "\0" <> B.drop sof jpeg] $ \input -> do
    Right (img', _) <- decodeResizable input
    imageData (convertRGB8 img') `shouldBe` imageData (convertRGB8 img)
  Right (cut, _) <- decodeResizable $ B.take (sos + (B.length jpeg - sos) `div` 2) jpeg
  imageSize cut `shouldBe` (64, 32)
  take 1 (quadrants cut) `shouldBe` [red]
  pixelAt (convertRGB8 cut) 63 31 `shouldBe` PixelRGB8 128 128 128

testJpegAdobeCmyk :: IO ()
testJpegAdobeCmyk = do
  Right (img, _) <- decodeResizable $ adobeCmykJpeg $ generateImage quadrant 64 32
  quadrants img `shouldBe` [red, green, blue, white]

adobeCmykJpeg :: Image PixelRGB8 -> B.ByteString
adobeCmykJpeg rgb = B.take 2 jpeg <> "\xFF\xEE" <> bigEndian 2 14 <> "Adobe" <> B.pack [0, 100, 0, 0, 0, 0, 0] <> B.drop 2 jpeg
  where
    jpeg = LB.toStrict $ encodeDirectJpegAtQualityWithMetadata 100 mempty $ pixelMap adobeInks (convertImage rgb :: Image PixelCMYK8)
    adobeInks (PixelCMYK8 c m y k) = PixelCMYK8 (255 - c) (255 - m) (255 - y) (255 - k)

testJpegOrientation :: IO ()
testJpegOrientation = do
  jpeg <- encodeRGB 100 Nothing $ generateImage quadrant 64 32
  forM_ orientations $ \(orientation, size, colours) -> do
    Right (img, _) <- decodeResizable $ jpegWithExif (odd orientation) 8 orientation jpeg
    imageSize img `shouldBe` size
    quadrants img `shouldBe` colours
    Right resized <- resizeImage IFJpeg 261120 img CPNone
    "Exif" `B.isInfixOf` LB.toStrict resized `shouldBe` False
  Right (img, _) <- decodeResizable $ jpegWithExif True 1000 6 jpeg
  quadrants img `shouldBe` [red, green, blue, white]
  where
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

quadrant :: Int -> Int -> PixelRGB8
quadrant x y = case (x < 32, y < 16) of
  (True, True) -> red
  (False, True) -> green
  (True, False) -> blue
  (False, False) -> white

red :: PixelRGB8
red = PixelRGB8 255 0 0

green :: PixelRGB8
green = PixelRGB8 0 255 0

blue :: PixelRGB8
blue = PixelRGB8 0 0 255

white :: PixelRGB8
white = PixelRGB8 255 255 255

black :: PixelRGB8
black = PixelRGB8 0 0 0

quadrants :: DynamicImage -> [PixelRGB8]
quadrants img =
  let rgb = convertRGB8 img
      (w, h) = (imageWidth rgb, imageHeight rgb)
      snap (PixelRGB8 r g b) = PixelRGB8 (level r) (level g) (level b)
      level c = if c > 127 then 255 else 0
   in [snap $ pixelAt rgb x y | y <- [h `div` 4, 3 * h `div` 4], x <- [w `div` 4, 3 * w `div` 4]]

jpegWithExif :: Bool -> Int -> Int -> B.ByteString -> B.ByteString
jpegWithExif littleEndian ifdOffset orientation jpeg = B.take 2 jpeg <> "\xFF\xE1" <> bigEndian 2 (8 + B.length tiff) <> "Exif\0\0" <> tiff <> B.drop 2 jpeg
  where
    tiff = orientationTiff littleEndian ifdOffset orientation

orientationTiff :: Bool -> Int -> Int -> B.ByteString
orientationTiff littleEndian ifdOffset orientation = B.concat [if littleEndian then "II" else "MM", word 2 42, word 4 ifdOffset, word 2 1, word 2 0x0112, word 2 3, word 4 1, word 2 orientation, word 2 0, word 4 0]
  where
    word n = (if littleEndian then B.reverse else id) . bigEndian n

testPngDecoding :: IO ()
testPngDecoding = do
  transparent <- B.readFile "tests/fixtures/logo-large-rgba.png"
  Right (ImageRGBA8 rgba, CPNone) <- decodeResizable transparent
  Right reference <- pure $ decodeImage transparent
  imageData rgba `shouldBe` imageData (convertRGBA8 reference)
  opaque <- B.readFile "tests/fixtures/preview-issue1.png"
  Right (rgb, CPNone) <- decodeResizable opaque
  Right reference' <- pure $ decodeImage opaque
  imageData (convertRGB8 rgb) `shouldBe` imageData (convertRGB8 reference')

testPngRefused :: IO ()
testPngRefused = do
  forM_ inputs $ \(input, err) ->
    decodeError input `shouldReturn` Just err
  (decodeError =<< B.readFile avifFixture) `shouldReturn` Just "unsupported image format"
  where
    inputs =
      [ (pngShortImageData, "IDAT stream too short"),
        (pngSideAbove16384, "image width exceeds user limit")
      ]

testPngCutOff :: IO ()
testPngCutOff = do
  let png = LB.toStrict $ encodePng transparentGradient
  forM_ [12, 6] $ \cut -> do
    Right (ImageRGBA8 img, _) <- decodeResizable $ B.take (B.length png - cut) png
    imageData img `shouldBe` imageData transparentGradient

testPngDisplaySize :: IO ()
testPngDisplaySize =
  forM_ sizes $ \(w, (w', h')) ->
    forM_ [((w, 16), (w', h')), ((16, w), (h', w'))] $ \((iw, ih), (sw, sh)) -> do
      let rgb = PixelRGB8 200 100 50
          rgba = PixelRGBA8 200 100 50 128
      Right (opaque, CPNone) <- decodeResizable $ LB.toStrict $ encodePng $ generateImage (\_ _ -> rgb) iw ih
      imageData (convertRGB8 opaque) `shouldBe` imageData (generateImage (\_ _ -> rgb) sw sh)
      Right (ImageRGBA8 transparent, CPNone) <- decodeResizable $ LB.toStrict $ encodePng $ generateImage (\_ _ -> rgba) iw ih
      imageData transparent `shouldBe` imageData (generateImage (\_ _ -> if (sw, sh) == (iw, ih) then rgba else premultipliedRoundTrip rgba) sw sh)
  where
    premultipliedRoundTrip (PixelRGBA8 r g b a) = PixelRGBA8 (roundTrip r) (roundTrip g) (roundTrip b) a
      where
        roundTrip c = fromIntegral $ ((fromIntegral c * fromIntegral a + 127) `div` 255 * 255 + fromIntegral a `div` 2) `div` (fromIntegral a :: Int)
    sizes = [(4320, (4320, 16)), (4321, (2160, 8)), (8640, (4320, 8)), (8641, (4320, 8)), (16384, (4096, 4))]

testPngInterlaced :: IO ()
testPngInterlaced =
  forM_ [(4322, 2), (2, 4322), (37, 23)] $ \(w, h) -> do
    let img = generateImage (\x y -> PixelRGBA8 (fromIntegral $ x * 7) (fromIntegral $ y * 5) (fromIntegral $ x * y) (fromIntegral $ x + y)) w h
    Right (ImageRGBA8 progressive, _) <- decodeResizable $ LB.toStrict $ encodePng img
    Right (ImageRGBA8 interlaced, _) <- decodeResizable $ adam7Png img
    (imageWidth interlaced, imageHeight interlaced, imageData interlaced) `shouldBe` (imageWidth progressive, imageHeight progressive, imageData progressive)

testPngInterlacedMemory :: IO ()
testPngInterlacedMemory = do
  let header interlace = "\x89PNG\r\n\x1a\n" <> pngChunk "IHDR" (bigEndian 4 16384 <> bigEndian 4 16384 <> B.pack [8, 6, 0, 0, interlace]) <> pngChunk "IDAT" (zlibStored "\0") <> pngChunk "IEND" ""
  decodeError (header 1) `shouldReturn` Just "image is too large"
  decodeError (header 0) `shouldReturn` Just "IDAT stream too short"

adam7Png :: Image PixelRGBA8 -> B.ByteString
adam7Png img@Image {imageWidth = w, imageHeight = h} =
  "\x89PNG\r\n\x1a\n" <> pngChunk "IHDR" (bigEndian 4 w <> bigEndian 4 h <> B.pack [8, 6, 0, 0, 1]) <> pngChunk "IDAT" (zlibStored scanlines) <> pngChunk "IEND" ""
  where
    scanlines = B.concat [B.pack $ 0 : concat [rgba $ pixelAt img x y | x <- [x0, x0 + dx .. w - 1]] | (x0, y0, dx, dy) <- passes, x0 < w, y <- [y0, y0 + dy .. h - 1]]
    rgba (PixelRGBA8 r g b a) = [r, g, b, a]
    passes = [(0, 0, 8, 8), (4, 0, 8, 8), (0, 4, 4, 8), (2, 0, 4, 4), (0, 2, 2, 4), (1, 0, 2, 2), (0, 1, 1, 2)]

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
zlibStored s = "\x78\x01" <> storedBlocks s <> bigEndian 4 (b * 65536 + a)
  where
    storedBlocks block
      | B.length block > 65535 = stored 0 (B.take 65535 block) <> storedBlocks (B.drop 65535 block)
      | otherwise = stored 1 block
    stored final block = B.singleton final <> littleEndianInt 2 (B.length block) <> littleEndianInt 2 (65535 - B.length block) <> block
    (a, b) = B.foldl' (\(!x, !y) w -> let x' = (x + fromIntegral w) `mod` 65521 in (x', (y + x') `mod` 65521)) (1, 0) s

withIccProfile :: [B.ByteString] -> B.ByteString -> B.ByteString
withIccProfile chunks jpeg = B.take 2 jpeg <> B.concat ["\xFF\xE2" <> bigEndian 2 (14 + B.length c) <> "ICC_PROFILE\0" <> c | c <- chunks] <> B.drop 2 jpeg

iccChunk :: Int -> Int -> B.ByteString -> B.ByteString
iccChunk n count profile = B.pack [fromIntegral n, fromIntegral count] <> profile

bigEndian :: Int -> Int -> B.ByteString
bigEndian n v = B.pack [fromIntegral (v `shiftR` (8 * i)) | i <- [n - 1, n - 2 .. 0]]

testWebpDecoding :: IO ()
testWebpDecoding =
  forM_ images $ \(file, size, md5, prefix) -> do
    Right (img, CPNone) <- decodeResizable =<< B.readFile (webpFixture file)
    imageSize img `shouldBe` size
    netpbmMd5 img `shouldBe` Just md5
    Right uri <- resizeImageDataUri 14000 img CPNone
    uri `shouldSatisfy` (prefix `LB.isPrefixOf`)
  where
    images =
      [ ("lossy.webp", (128, 128), "338174980391426283f635d6dc502bed", "data:image/jpg;base64,"),
        ("lossless-alpha.webp", (1000, 307), "16ddf5905ba09736fb76b8387d46f2f5", "data:image/png;base64,"),
        ("lossy-alpha.webp", (1000, 307), "ea2f149f390aa765e11cb01d29ca3836", "data:image/png;base64,")
      ]

testWebpDisplaySize :: IO ()
testWebpDisplaySize = do
  forM_ images $ \(file, size, colour) -> do
    Right (img, CPNone) <- decodeResizable =<< B.readFile (webpFixture file)
    imageSize img `shouldBe` size
    pixelFold (\near _ _ p -> near && closeTo colour p) True (convertRGBA8 img) `shouldBe` True
  lossy <- B.readFile $ webpFixture "lossy.webp"
  Right (canvas, CPNone) <- decodeResizable $ webpAnimation (16384, 16384) [((0, 0), (128, 128), lossy)]
  imageSize canvas `shouldBe` (4096, 4096)
  where
    images =
      [ ("lossy-8641x16.webp", (4320, 8), PixelRGBA8 200 100 50 255),
        ("lossless-alpha-16383x16.webp", (4096, 4), PixelRGBA8 200 100 50 128),
        ("lossy-alpha-4321x16.webp", (2160, 8), PixelRGBA8 200 100 50 128),
        ("lossless-alpha-9000x9000.webp", (2250, 2250), PixelRGBA8 200 100 50 128)
      ]
    closeTo (PixelRGBA8 r g b a) (PixelRGBA8 r' g' b' a') = and $ zipWith (\x y -> abs (fromIntegral x - fromIntegral y :: Int) <= 2) [r, g, b, a] [r', g', b', a']

testWebpAnimation :: IO ()
testWebpAnimation = do
  lossy <- B.readFile $ webpFixture "lossy.webp"
  lossless <- B.readFile $ webpFixture "lossless-alpha.webp"
  animated <- B.readFile $ webpFixture "animated.webp"
  animated `shouldBe` webpAnimation (160, 128) [((0, 0), (128, 128), lossy), ((32, 0), (128, 128), lossy)]
  B.readFile (webpFixture "animated-4097x128.webp") `shouldReturn` webpAnimation (4097, 128) [((0, 0), (128, 128), lossy), ((32, 0), (128, 128), lossy)]
  Right (lossyFrame, _) <- decodeResizable lossy
  Right (losslessFrame, _) <- decodeResizable lossless
  forM_
    [ (animated, placed (160, 128) (0, 0) lossyFrame),
      (webpAnimation (1034, 323) [((34, 16), (1000, 307), lossless), ((0, 0), (128, 128), lossy)], placed (1034, 323) (34, 16) losslessFrame)
    ]
    $ \(webp, expected) -> do
      Right (ImageRGBA8 canvas, CPNone) <- decodeResizable webp
      (imageWidth canvas, imageHeight canvas, imageData canvas) `shouldBe` (imageWidth expected, imageHeight expected, imageData expected)
  where
    placed (w, h) (x0, y0) frame = generateImage (\x y -> if x >= x0 && y >= y0 && x < x0 + imageWidth rgba && y < y0 + imageHeight rgba then pixelAt rgba (x - x0) (y - y0) else PixelRGBA8 0 0 0 0) w h
      where
        rgba = convertRGBA8 frame

testWebpProfile :: IO ()
testWebpProfile = do
  lossy <- B.readFile $ webpFixture "lossy.webp"
  let withProfile profile = webpContainer [webpVp8x 0x20 (128, 128), webpChunk "ICCP" profile, B.drop 12 lossy]
  Right (img, profile) <- decodeResizable $ withProfile p3Profile
  profile `shouldBe` CPDisplayP3
  forM_ [IFJpeg, IFPng] $ \format -> do
    Right resized <- resizeImage format 261120 img profile
    resizedProfile resized `shouldReturn` profile
  Right (_, profile') <- decodeResizable $ withProfile $ iccProfile "RGB " $ 33759 + 3 : drop 1 p3Primaries
  profile' `shouldBe` CPNone

testWebpOrientation :: IO ()
testWebpOrientation = do
  lossless <- B.readFile $ webpFixture "lossless-alpha.webp"
  Right (ImageRGBA8 upright, CPNone) <- decodeResizable lossless
  let (w, h) = (imageWidth upright, imageHeight upright)
      rotated = generateImage (\x y -> pixelAt upright y (h - 1 - x)) h w
      withExif = webpContainer [webpVp8x 0x18 (w, h), B.drop 12 lossless, webpChunk "EXIF" $ orientationTiff True 8 6]
  Right (ImageRGBA8 img, CPNone) <- decodeResizable withExif
  (imageWidth img, imageHeight img, imageData img) `shouldBe` (h, w, imageData rotated)

testWebpChunksWithoutFlags :: IO ()
testWebpChunksWithoutFlags = do
  lossless <- B.readFile $ webpFixture "lossless-alpha.webp"
  Right (ImageRGBA8 upright, CPNone) <- decodeResizable lossless
  let (w, h) = (imageWidth upright, imageHeight upright)
      withChunks = webpContainer [webpVp8x 0x10 (w, h), webpChunk "ICCP" p3Profile, B.drop 12 lossless, webpChunk "EXIF" $ orientationTiff True 8 6]
  Right (ImageRGBA8 img, CPNone) <- decodeResizable withChunks
  (imageWidth img, imageHeight img, imageData img) `shouldBe` (w, h, imageData upright)

testWebpRefused :: IO ()
testWebpRefused = do
  lossy <- B.readFile $ webpFixture "lossy.webp"
  forM_
    [ (webpAnimation (16385, 128) [((0, 0), (128, 128), lossy)], "image side exceeds 16384"),
      (B.take (B.length lossy `div` 2) lossy, "invalid WebP container"),
      (B.init lossy, "invalid WebP container"),
      (B.take 4 lossy <> littleEndianInt 4 (B.length lossy - 7) <> B.drop 8 lossy, "invalid WebP container"),
      ("RIFF" <> littleEndianInt 4 24 <> "WAVEfmt " <> B.replicate 16 0, "unsupported image format")
    ]
    $ \(input, err) -> decodeError input `shouldReturn` Just err

webpFixture :: FilePath -> FilePath
webpFixture file = "tests/fixtures/webp" </> file

avifFixture :: FilePath
avifFixture = "tests/fixtures/avif/white_1x1.avif"

netpbmMd5 :: DynamicImage -> Maybe String
netpbmMd5 img = show . (hashlazy :: LB.ByteString -> Digest MD5) . BB.toLazyByteString <$> netpbm
  where
    netpbm = case img of
      ImageRGB8 rgb -> Just $ ppm rgb
      ImageRGBA8 rgba@(Image w h _)
        | pixelFold (\opaque _ _ (PixelRGBA8 _ _ _ a) -> opaque && a == 255) True rgba -> Just $ ppm $ convertRGB8 img
        | otherwise -> Just $ BB.string7 ("P7\nWIDTH " <> show w <> "\nHEIGHT " <> show h <> "\nDEPTH 4\nMAXVAL 255\nTUPLTYPE RGB_ALPHA\nENDHDR\n") <> pixelFoldMap (\(PixelRGBA8 r g b a) -> foldMap BB.word8 [r, g, b, a]) rgba
      _ -> Nothing
    ppm rgb@(Image w h _) = BB.string7 ("P6\n" <> show w <> " " <> show h <> "\n255\n") <> pixelFoldMap (\(PixelRGB8 r g b) -> foldMap BB.word8 [r, g, b]) rgb

webpAnimation :: (Int, Int) -> [((Int, Int), (Int, Int), B.ByteString)] -> B.ByteString
webpAnimation size frames = webpContainer $ [webpVp8x 0x12 size, webpChunk "ANIM" $ B.replicate 6 0] <> map frame frames
  where
    frame ((x, y), (fw, fh), still) = webpChunk "ANMF" $ B.concat (map (littleEndianInt 3) [x `div` 2, y `div` 2, fw - 1, fh - 1, 100]) <> "\0" <> B.drop 12 still

webpVp8x :: Word8 -> (Int, Int) -> B.ByteString
webpVp8x flags (w, h) = webpChunk "VP8X" $ B.pack [flags, 0, 0, 0] <> littleEndianInt 3 (w - 1) <> littleEndianInt 3 (h - 1)

webpContainer :: [B.ByteString] -> B.ByteString
webpContainer chunks = "RIFF" <> littleEndianInt 4 (4 + B.length body) <> "WEBP" <> body
  where
    body = B.concat chunks

webpChunk :: B.ByteString -> B.ByteString -> B.ByteString
webpChunk fourcc payload = fourcc <> littleEndianInt 4 (B.length payload) <> payload <> B.replicate (B.length payload `mod` 2) 0

littleEndianInt :: Int -> Int -> B.ByteString
littleEndianInt n = B.reverse . bigEndian n

testGifFirstFrame :: IO ()
testGifFirstFrame = do
  Right (opaque@(ImageRGBA8 first), CPNone) <- decodeResizable $ gifAnimation (4, 2) LoopingForever [gifFrame (4, 2) 10 $ \_ _ -> 0, gifFrame (4, 2) 10 $ \_ _ -> 1]
  imageData first `shouldBe` imageData (generateImage (\_ _ -> PixelRGBA8 255 0 0 255) 4 2)
  Right jpegUri <- resizeImageDataUri 14000 opaque CPNone
  jpegUri `shouldSatisfy` ("data:image/jpg;base64," `LB.isPrefixOf`)
  let halfTransparent = (gifFrame (4, 2) 10 $ \x _ -> if x < 2 then 0 else 1) {gfTransparent = Just 1}
  Right (transparent@(ImageRGBA8 rgba), CPNone) <- decodeResizable $ gifAnimation (4, 2) LoopingForever [halfTransparent, gifFrame (4, 2) 10 $ \_ _ -> 2]
  imageData rgba `shouldBe` imageData (generateImage (\x _ -> if x < 2 then PixelRGBA8 255 0 0 255 else PixelRGBA8 0 0 0 0) 4 2)
  Right pngUri <- resizeImageDataUri 14000 transparent CPNone
  pngUri `shouldSatisfy` ("data:image/png;base64," `LB.isPrefixOf`)

testDisplaySizeOf :: ((Int, Int) -> B.ByteString) -> IO ()
testDisplaySizeOf encode =
  forM_ [((8640, 8), (4320, 4)), ((8, 8640), (4, 4320)), ((4321, 16), (2160, 8))] $ \((w, h), (w', h')) -> do
    Right (ImageRGBA8 img, CPNone) <- decodeResizable $ encode (w, h)
    (imageWidth img, imageHeight img) `shouldBe` (w', h')
    pixelFold (\allBlue _ _ (PixelRGBA8 r g b a) -> allBlue && r <= 2 && g <= 2 && b >= 253 && a == 255) True img `shouldBe` True

blueImage :: (Int, Int) -> Image PixelRGB8
blueImage (w, h) = generateImage (\_ _ -> blue) w h

gifAnimation :: (Int, Int) -> GifLooping -> [GifFrame] -> B.ByteString
gifAnimation (w, h) looping frames =
  either error LB.toStrict $ encodeComplexGifImage GifEncode {geWidth = w, geHeight = h, gePalette = Just gifPalette, geBackground = Nothing, geLooping = looping, geFrames = frames}

gifFrame :: (Int, Int) -> GifDelay -> (Int -> Int -> Pixel8) -> GifFrame
gifFrame (w, h) delay colour = GifFrame {gfXOffset = 0, gfYOffset = 0, gfPalette = Nothing, gfTransparent = Nothing, gfDelay = delay, gfDisposal = DisposalAny, gfPixels = generateImage colour w h}

gifPalette :: Palette
gifPalette = generateImage (\i _ -> gifColours !! i) (length gifColours) 1

gifColours :: [PixelRGB8]
gifColours = [PixelRGB8 255 0 0, PixelRGB8 0 255 0, PixelRGB8 0 0 255]

testBmpDecoding :: IO ()
testBmpDecoding =
  forM_ [(encodeBitmap gradient, "data:image/jpg;base64,"), (encodeBitmap transparentGradient, "data:image/png;base64,")] $ \(encoded, prefix) -> do
    let bmp = LB.toStrict encoded
    Right (img@(ImageRGBA8 rgba), CPNone) <- decodeResizable bmp
    Right reference <- pure $ decodeImage bmp
    imageData rgba `shouldBe` imageData (convertRGBA8 reference)
    Right uri <- resizeImageDataUri 14000 img CPNone
    uri `shouldSatisfy` (prefix `LB.isPrefixOf`)

testTiffDecoding :: IO ()
testTiffDecoding =
  forM_ [(encodeTiff gradient, "data:image/jpg;base64,"), (encodeTiff transparentGradient, "data:image/png;base64,")] $ \(encoded, prefix) -> do
    let tiff = LB.toStrict encoded
    Right (img@(ImageRGBA8 rgba), CPNone) <- decodeResizable tiff
    Right reference <- pure $ decodeImage tiff
    imageData (premultiplied rgba) `shouldBe` imageData (premultiplied $ convertRGBA8 reference)
    Right uri <- resizeImageDataUri 14000 img CPNone
    uri `shouldSatisfy` (prefix `LB.isPrefixOf`)
  where
    premultiplied = pixelMap $ \(PixelRGBA8 r g b a) ->
      let multiply c = fromIntegral ((fromIntegral c * fromIntegral a + 127) `div` 255 :: Int)
       in PixelRGBA8 (multiply r) (multiply g) (multiply b) a

testTiffOrientation :: IO ()
testTiffOrientation =
  forM_ orientations $ \(littleEndian, orientation, size, colours) -> do
    Right (img, CPNone) <- decodeResizable $ orientedTiff littleEndian orientation $ generateImage quadrant 64 32
    imageSize img `shouldBe` size
    quadrants img `shouldBe` colours
  where
    orientations :: [(Bool, Int, (Int, Int), [PixelRGB8])]
    orientations =
      [ (True, 6, (32, 64), [blue, red, white, green]),
        (False, 8, (32, 64), [green, white, red, blue])
      ]

orientedTiff :: Bool -> Int -> Image PixelRGB8 -> B.ByteString
orientedTiff littleEndian orientation img@Image {imageWidth = w, imageHeight = h} =
  B.concat [if littleEndian then "II" else "MM", word 2 42, word 4 8, word 2 (length entries), B.concat entries, word 4 0, B.concat (replicate 3 $ word 2 8), pixels]
  where
    entries =
      [ entry 256 4 1 $ word 4 w,
        entry 257 4 1 $ word 4 h,
        entry 258 3 3 $ word 4 bitsOffset,
        entry 262 3 1 $ short 2,
        entry 273 4 1 $ word 4 (bitsOffset + 6),
        entry 274 3 1 $ short orientation,
        entry 277 3 1 $ short 3,
        entry 279 4 1 $ word 4 (B.length pixels)
      ]
    bitsOffset = 14 + 12 * length entries
    pixels = B.pack [c | y <- [0 .. h - 1], x <- [0 .. w - 1], let PixelRGB8 r g b = pixelAt img x y, c <- [r, g, b]]
    entry tag kind count value = word 2 tag <> word 2 kind <> word 4 count <> value
    short v = word 2 v <> word 2 0
    word n = (if littleEndian then B.reverse else id) . bigEndian n

testTiffLayouts :: IO ()
testTiffLayouts =
  forM_ [("deflate.tiff", colours), ("jpeg.tiff", colours), ("float.tiff", colours), ("ccitt.tiff", [black, white, white, black])] $ \(file, expected) -> do
    Right (img, CPNone) <- decodeResizable =<< B.readFile ("tests/fixtures/tiff" </> file)
    imageSize img `shouldBe` (16, 16)
    quadrants img `shouldBe` expected
  where
    colours = [red, green, blue, white]

testCameraRawRefused :: IO ()
testCameraRawRefused = do
  raws <- mapM B.readFile cameraRawFiles
  forM_ (raws <> cameraRawTiffs) $ \raw -> decodeError raw `shouldReturn` Just "unsupported image format"
  decodeError (greyTiff "" 1 []) `shouldReturn` Nothing

cameraRawFiles :: [FilePath]
cameraRawFiles = ["tests/fixtures/raw/blackmagic.dng", "tests/fixtures/raw/nikon-d2h.nef"]

cameraRawTiffs :: [B.ByteString]
cameraRawTiffs =
  [ greyTiff "CR\2\0" 1 [],
    greyTiff "" 1 [(254, 4, 1, 1)],
    greyTiff "" 1 [(330, 4, 1, 0)],
    greyTiff "" 1 [(50706, 1, 4, 0x401)],
    greyTiff "" 32803 [],
    greyTiff "" 34892 []
  ]

greyTiff :: B.ByteString -> Int -> [(Int, Int, Int, Int)] -> B.ByteString
greyTiff = squareGreyTiff 1

squareGreyTiff :: Int -> B.ByteString -> Int -> [(Int, Int, Int, Int)] -> B.ByteString
squareGreyTiff side afterHeader photometric extra = "II*\0" <> word 4 (pixels + B.length samples) <> afterHeader <> samples <> word 2 (length entries) <> B.concat (map entry entries) <> word 4 0
  where
    pixels = 8 + B.length afterHeader
    samples = B.replicate (side * side) 255 <> B.replicate (side * side `mod` 2) 0
    entries = sortOn (\(tag, _, _, _) -> tag) $ [(256, 4, 1, side), (257, 4, 1, side), (258, 3, 1, 8), (262, 3, 1, photometric), (273, 4, 1, pixels), (277, 3, 1, 1), (279, 4, 1, side * side)] <> extra
    entry (tag, kind, count, value) = word 2 tag <> word 2 kind <> word 4 count <> word 4 value
    word = littleEndianInt

testCropToSquare :: IO ()
testCropToSquare = do
  let pixel :: Int -> Int -> PixelRGB8
      pixel x y = PixelRGB8 (fromIntegral x) (fromIntegral y) 128
      rgbaPixel :: Int -> Int -> PixelRGBA8
      rgbaPixel x y = PixelRGBA8 (fromIntegral x) (fromIntegral y) 128 200
      squared img = (>>= decodeImage . LB.toStrict) <$> prepareOne pickedImageLimits True (PreparedBytes (Just IFPng) 261120) (pngWithProfile img CPNone)
  Right wide <- squared $ ImageRGB8 $ generateImage pixel 7 4
  imageData (convertRGBA8 wide) `shouldBe` imageData (convertRGBA8 $ ImageRGB8 $ generateImage (\x y -> pixel (x + 1) y) 4 4)
  Right tall <- squared $ ImageRGB8 $ generateImage pixel 4 7
  imageData (convertRGBA8 tall) `shouldBe` imageData (convertRGBA8 $ ImageRGB8 $ generateImage (\x y -> pixel x (y + 1)) 4 4)
  Right rgba <- squared $ ImageRGBA8 $ generateImage rgbaPixel 6 3
  imageData (convertRGBA8 rgba) `shouldBe` imageData (generateImage (\x y -> rgbaPixel (x + 1) y) 3 3)
  Right square <- squared $ ImageRGB8 $ generateImage pixel 4 4
  imageData (convertRGBA8 square) `shouldBe` imageData (convertRGBA8 $ ImageRGB8 $ generateImage pixel 4 4)

testSharedPicture :: IO ()
testSharedPicture = do
  jpeg <- encodeRGB 90 Nothing $ generateImage (\_ _ -> PixelRGB8 128 128 128) 4032 3024
  let preparedSize box = fmap (map $ fmap imageSize . (>>= decodeImage . LB.toStrict)) <$> prepareImage pickedImageLimits box False [PreparedBytes Nothing 261120] jpeg
  preparedSize DisplayBox `shouldReturn` Right [Right (4032, 3024)]
  preparedSize ShareBox `shouldReturn` Right [Right (2000, 1500)]

testResizePremultiplied :: IO ()
testResizePremultiplied = do
  let opaque c = PixelRGBA8 c c c 255
      row = map opaque [0, 0, 0, 255, 255] <> replicate 2 (PixelRGBA8 0 0 0 0) <> map opaque [0, 0, 0]
      resized = resizePremultiplied (5, 1) $ generateImage (\x _ -> row !! x) 10 1
  pixelFold (\within _ _ (PixelRGBA8 r g b a) -> within && maximum [r, g, b] <= a) True resized `shouldBe` True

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
    patch i bytes profile = B.take i profile <> bytes <> B.drop (i + B.length bytes) profile

testProfileConverted :: IO ()
testProfileConverted = do
  displayP3 <- B.readFile displayP3File
  let grey = generateImage (\_ _ -> PixelRGB8 128 128 128) 16 16
  jpeg <- encodeRGB 90 Nothing grey
  forM_ [(srgbPrimaries, CPNone), (p3Primaries, CPDisplayP3)] $ \(primaries, expected) -> do
    let profile = linearProfile primaries
    forM_ [withIccProfile [iccChunk 1 1 profile] jpeg, pngWithIccProfile profile $ LB.toStrict $ encodePng grey] $ \picture -> do
      Right (img, converted) <- decodeResizable picture
      converted `shouldBe` expected
      let PixelRGB8 r g b = pixelAt (convertRGB8 img) 8 8
      all linear128AsSrgb [r, g, b] `shouldBe` True
      Right sent <- resizeImage IFJpeg 261120 img converted
      (displayP3 `B.isInfixOf` LB.toStrict sent) `shouldBe` (expected == CPDisplayP3)

linearProfile :: [Int] -> B.ByteString
linearProfile primaries = header <> bigEndian 4 6 <> B.concat entries <> B.concat tags <> "curv" <> B.replicate 8 0
  where
    header = bigEndian 4 276 <> B.replicate 4 0 <> bigEndian 4 0x2100000 <> "mntrRGB XYZ " <> B.replicate 12 0 <> "acsp" <> B.replicate 28 0 <> B.concat (map (bigEndian 4) [63190, 65536, 54061]) <> B.replicate 48 0
    entries = [sig <> bigEndian 4 offset <> bigEndian 4 size | (sig, offset, size) <- zip3 ["rXYZ", "gXYZ", "bXYZ", "rTRC", "gTRC", "bTRC"] [204, 224, 244, 264, 264, 264] [20, 20, 20, 12, 12, 12]]
    tags = ["XYZ \0\0\0\0" <> B.concat (map (bigEndian 4) $ take 3 $ drop (3 * k) primaries) | k <- [0 .. 2]]

linear128AsSrgb :: Word8 -> Bool
linear128AsSrgb c = abs (fromIntegral c - 188 :: Int) <= 2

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

srgbPrimaries :: [Int]
srgbPrimaries = [28576, 14581, 912, 25239, 46983, 6361, 9375, 3972, 46787]

iccProfile :: B.ByteString -> [Int] -> B.ByteString
iccProfile colourSpace primaries = header <> bigEndian 4 3 <> B.concat entries <> B.concat tags
  where
    header = bigEndian 4 228 <> B.replicate 12 0 <> colourSpace <> "XYZ " <> B.replicate 104 0
    entries = [sig <> bigEndian 4 (168 + 20 * k) <> bigEndian 4 20 | (k, sig) <- zip [0 ..] ["rXYZ", "gXYZ", "bXYZ"]]
    tags = ["XYZ \0\0\0\0" <> B.concat (map (bigEndian 4) $ take 3 $ drop (3 * k) primaries) | k <- [0 .. 2]]

decodeResizable :: B.ByteString -> IO (Either String (DynamicImage, ColourProfile))
decodeResizable = decodeResizableWithin pickedImageLimits

decodeResizableWithin :: ImageLimits -> B.ByteString -> IO (Either String (DynamicImage, ColourProfile))
decodeResizableWithin limits s = (>>= decoded) <$> prepareOne limits False (PreparedBytes (Just IFPng) 4294967295) s
  where
    decoded png = (,outputProfile png) <$> decodeImage (LB.toStrict png)

outputProfile :: LB.ByteString -> ColourProfile
outputProfile image
  | "iCCP" `B.isInfixOf` s || "ICC_PROFILE" `B.isInfixOf` s = CPDisplayP3
  | otherwise = CPNone
  where
    s = LB.toStrict image

resizeImage :: ImageFormat -> Int64 -> DynamicImage -> ColourProfile -> IO (Either String LB.ByteString)
resizeImage format maxSize img = prepareOne pickedImageLimits False (PreparedBytes (Just format) maxSize) . pngWithProfile img

resizeImageDataUri :: Int64 -> DynamicImage -> ColourProfile -> IO (Either String LB.ByteString)
resizeImageDataUri maxSize img = prepareOne pickedImageLimits False (PreparedDataUri maxSize) . pngWithProfile img

pngWithProfile :: DynamicImage -> ColourProfile -> B.ByteString
pngWithProfile img = \case
  CPNone -> png
  CPDisplayP3 -> pngWithIccProfile p3Profile png
  where
    png = LB.toStrict $ either (const $ encodePng $ convertRGB8 img) id $ encodeDynamicPng img

resizedProfile :: LB.ByteString -> IO ColourProfile
resizedProfile = pure . outputProfile

decodeError :: B.ByteString -> IO (Maybe String)
decodeError = fmap (either Just (const Nothing)) . decodeResizable

uriProfile :: LB.ByteString -> IO ColourProfile
uriProfile = either (const $ pure CPNone) resizedProfile . LB64.decode . LB.drop 1 . LB.dropWhile (/= ',')

baselineJpeg :: Image PixelRGB8 -> B.ByteString
baselineJpeg = LB.toStrict . encodeJpegAtQuality 90 . convertImage

imageSize :: DynamicImage -> (Int, Int)
imageSize = dynamicMap (\img -> (imageWidth img, imageHeight img))

shouldKeepAspect :: (Int, Int) -> (Int, Int) -> Expectation
shouldKeepAspect (w, h) (w', h') = abs (w * h' - h * w') `shouldSatisfy` (<= w' + h')
