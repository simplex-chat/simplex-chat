{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

module ImageTests where

import Codec.Picture (DynamicImage (..), Image (..), Pixel8, PixelCMYK8, PixelRGB16 (..), PixelRGB8 (..), PixelRGBA16 (..), PixelRGBA8 (..), convertRGB8, convertRGBA8, decodeImage, dynamicMap, encodeBitmap, encodeGifImage, generateImage, pixelAt)
import Codec.Picture.JPEGTurbo (encodeRGB)
import Codec.Picture.Jpg (encodeDirectJpegAtQualityWithMetadata, encodeJpegAtQuality)
import Codec.Picture.Png (encodePng)
import Codec.Picture.Types (convertImage, extractLumaPlane, pixelFold)
import qualified Codec.Compression.Zlib as Z
import Control.Exception (bracket)
import Control.Monad (forM, forM_, when)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Data.Bits (complement, setBit, shiftR, testBit, xor)
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Base64.Lazy as LB64
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.Either (isLeft, isRight)
import Data.Foldable (toList)
import Data.List (nub)
import qualified Data.Sequence as Seq
import qualified Data.Text as T
import qualified Data.Vector.Storable as V
import Data.Word (Word32, Word8)
import MediaSandboxTests (jpegOfSize, jpegWithExif, pixelsOf, pngDir, premultipliedImage, premultipliedSamples)
import Simplex.Chat.Image
import Simplex.Chat.Library.Commands (fixedImagePreview, imagePreview)
import Simplex.Chat.Picture (Input (..), PrepareFormat (..), PrepareOutput (..), displayBox, maxDisplaySide, othersLimits, pickedLimits, prepare, prepareOne)
import Simplex.Chat.Types (ImageData (..))
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.File (CryptoFile (..))
import qualified Simplex.Messaging.Crypto.File as CF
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
  describe "JPEG decoding" $ do
    it "should decode JPEG at the display size" testJpegDisplaySize
    it "should decode JPEG colour spaces" testJpegColourSpaces
    it "should refuse unsupported and malformed JPEG" testJpegRefused
    it "should apply EXIF orientation of JPEG" testJpegOrientation
  describe "PNG decoding" $ do
    it "should decode PNG as JuicyPixels does" testPngDecoding
    it "should refuse malformed PNG and other formats" testPngRefused
    it "should inflate PNG pixels in the sandbox as zlib does: literals, runs, and matches at distances 1 to 40 of lengths 3 to 258" testSandboxInflate
    it "should defilter PNG rows of each filter type in the sandbox, at bit depths 8 and 16 with 1 to 4 channels" testSandboxDefilter
    it "should decode libspng's filter and 8-bit test images in the sandbox as JuicyPixels does" testLibraryFilterImages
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
crc32 = complement . B.foldl' (\c b -> iterate step (c `xor` fromIntegral b) !! 8) 0xffffffff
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
outputDigest bytes = maybe "not decoded" description (picture bytes) <> " " <> show (B.length bytes) <> ":" <> BC.unpack (B.take 16 $ B64.encode $ C.sha256Hash bytes)
  where
    description (format, img) = let (w, h) = imageSize img in format <> " " <> show w <> "x" <> show h

expectedDigests :: [(String, String)] -> [(String, String)]
expectedDigests digests = [(key, digest) | (key, _) <- digests, Just digest <- [lookup key preparedDigestTable]]

preparedDigestTable :: [(String, String)]
preparedDigestTable =
  [ ("test.jpg, PrepareFile PrepareAuto 261120", "JPEG 1280x720 158657:hZCoPmvl1rbqzT30"),
    ("test.jpg, PrepareDataUri 14000", "JPEG 518x291 13910:cBML3rVK1xt9KoHF"),
    ("test.jpg, PrepareFile PrepareJPEG 10000", "JPEG 298x168 9917:Qe0qeOlqYAmlaHl0"),
    ("test.jpg, PrepareFile PreparePNG 10000", "PNG 97x55 9990:+1gnzU5LKJ5TrjXS"),
    ("test.jpg, PrepareFile PrepareJPEG 20000", "JPEG 486x273 19716:E6teBdfAZTeXrEpD"),
    ("test.jpg, square, PrepareDataUri 12500", "JPEG 379x379 12294:cJmv22FxJC6iAIgB"),
    ("logo.jpg, PrepareFile PrepareAuto 261120", "JPEG 200x200 9595:YKVs2rcrCOzTBoeL"),
    ("logo.jpg, PrepareDataUri 14000", "JPEG 200x200 12818:6su4OpvwiHVebcdb"),
    ("logo.jpg, PrepareFile PrepareJPEG 10000", "JPEG 200x200 9595:YKVs2rcrCOzTBoeL"),
    ("logo.jpg, PrepareFile PreparePNG 10000", "PNG 142x142 9719:LD204TfkDatY1cyg"),
    ("logo.jpg, PrepareFile PrepareJPEG 20000", "JPEG 200x200 9595:YKVs2rcrCOzTBoeL"),
    ("logo.jpg, square, PrepareDataUri 12500", "JPEG 200x200 12066:jnhvufW6zhXJI079"),
    ("logo-large-rgba.png, PrepareFile PrepareAuto 261120", "PNG 1630x466 23613:eHeO6T9bkiR9mbyT"),
    ("logo-large-rgba.png, PrepareDataUri 14000", "PNG 539x154 12438:R5YusAMkNK9M3Xyb"),
    ("logo-large-rgba.png, PrepareFile PrepareJPEG 10000", "JPEG 888x254 9819:K3yKZJkO15Yle6xn"),
    ("logo-large-rgba.png, PrepareFile PreparePNG 10000", "PNG 529x151 9728:Zho1a63hJX2atJ86"),
    ("logo-large-rgba.png, PrepareFile PrepareJPEG 20000", "JPEG 1630x466 19894:/nnrG5DVVOQe+qWC"),
    ("logo-large-rgba.png, square, PrepareDataUri 12500", "PNG 466x466 5050:4Rokit3EPV9QY6DR"),
    ("preview-issue1.png, PrepareFile PrepareAuto 261120", "JPEG 1200x600 64294:4pfdzF6M6rDtNeQA"),
    ("preview-issue1.png, PrepareDataUri 14000", "JPEG 922x461 13642:H/Vx0FJLmeoBIpin"),
    ("preview-issue1.png, PrepareFile PrepareJPEG 10000", "JPEG 531x266 9837:DJPPq+LRAmrEmoBN"),
    ("preview-issue1.png, PrepareFile PreparePNG 10000", "PNG 192x96 9905:/1dVcMVUgYRLftIo"),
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
    ("transparent PNG, PrepareFile PrepareAuto 261120", "PNG 64x48 143:TB8QGg9M4rgT+Shr"),
    ("transparent PNG, PrepareDataUri 14000", "PNG 64x48 214:MEeLMbsEWAhcC4wS"),
    ("16-bit PNG, PrepareFile PrepareAuto 261120", "JPEG 96x80 907:uwmIeEzvh5OaPUEL"),
    ("16-bit PNG, PrepareDataUri 14000", "JPEG 96x80 1234:GT+rq7ngoubgPvft"),
    ("16-bit transparent PNG, PrepareFile PrepareAuto 261120", "PNG 96x80 270:w5N0o3010TzCC26m"),
    ("16-bit transparent PNG, PrepareDataUri 14000", "PNG 96x80 382:PG5s96Cpv276/IVt"),
    ("opaque PNG (8640,8), PrepareFile PrepareAuto 261120", "JPEG 4320x4 536:jQDyQ/8EQp8UqYWG"),
    ("opaque PNG (8640,8), PrepareDataUri 12500", "JPEG 4320x4 738:olfOUAn9MZ/EmmHN"),
    ("opaque PNG (8640,8), PrepareDataUri 14000", "JPEG 4320x4 738:olfOUAn9MZ/EmmHN"),
    ("transparent PNG (8640,8), PrepareFile PrepareAuto 261120", "PNG 4320x4 146:ryz2DKpyDaEVFVtK"),
    ("transparent PNG (8640,8), PrepareDataUri 12500", "PNG 4320x4 218:xfhOLsHZcfDGBlSl"),
    ("transparent PNG (8640,8), PrepareDataUri 14000", "PNG 4320x4 218:xfhOLsHZcfDGBlSl"),
    ("opaque PNG (8,8640), PrepareFile PrepareAuto 261120", "JPEG 4x4320 536:vIQZbBCL7eHAya4I"),
    ("opaque PNG (8,8640), PrepareDataUri 12500", "JPEG 4x4320 738:g1iPC+ghWdrPYRJr"),
    ("opaque PNG (8,8640), PrepareDataUri 14000", "JPEG 4x4320 738:g1iPC+ghWdrPYRJr"),
    ("transparent PNG (8,8640), PrepareFile PrepareAuto 261120", "PNG 4x4320 151:2MH2Stzh72jp6X7T"),
    ("transparent PNG (8,8640), PrepareDataUri 12500", "PNG 4x4320 226:8i6kT0l0rldcx8V6"),
    ("transparent PNG (8,8640), PrepareDataUri 14000", "PNG 4x4320 226:8i6kT0l0rldcx8V6"),
    ("opaque PNG (4320,4), PrepareFile PrepareAuto 261120", "JPEG 4320x4 536:jQDyQ/8EQp8UqYWG"),
    ("opaque PNG (4320,4), PrepareDataUri 12500", "JPEG 4320x4 738:olfOUAn9MZ/EmmHN"),
    ("opaque PNG (4320,4), PrepareDataUri 14000", "JPEG 4320x4 738:olfOUAn9MZ/EmmHN"),
    ("transparent PNG (4320,4), PrepareFile PrepareAuto 261120", "PNG 4320x4 146:ryz2DKpyDaEVFVtK"),
    ("transparent PNG (4320,4), PrepareDataUri 12500", "PNG 4320x4 218:xfhOLsHZcfDGBlSl"),
    ("transparent PNG (4320,4), PrepareDataUri 14000", "PNG 4320x4 218:xfhOLsHZcfDGBlSl"),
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
    ("Display P3 JPEG, PrepareFile PreparePNG 261120", "PNG 64x48 3727:dOBGdDZP0PrFQLBq"),
    ("Display P3 JPEG, PrepareDataUri 14000", "JPEG 64x48 1506:ulDjDS8/cQkaZqPk"),
    ("Display P3 JPEG, PrepareFile PrepareJPEG 4799", "JPEG 64x48 613:pBHFKb0fWU1P3/Rf"),
    ("Display P3 JPEG, PrepareFile PrepareJPEG 4800", "JPEG 64x48 1111:4ihLoCNWztNtb6UD"),
    ("Display P3 JPEG, PrepareDataUri 6399", "JPEG 64x48 842:y7WHS53ylQGiyKTu"),
    ("Display P3 JPEG, PrepareDataUri 6400", "JPEG 64x48 1506:ulDjDS8/cQkaZqPk"),
    ("Display P3 PNG, PrepareFile PrepareAuto 261120", "PNG 64x48 488:hWTi75BiBHv7Lxvh"),
    ("Display P3 PNG, PrepareDataUri 14000", "PNG 64x48 674:I2TiM1pvAACrBFea")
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
