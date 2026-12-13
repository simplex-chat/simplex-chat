{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module ImageTests where

import Codec.Picture (DynamicImage (..), Image (..), Pixel8, PixelRGB16 (..), PixelRGB8 (..), PixelRGBA16 (..), PixelRGBA8 (..), convertRGB8, decodeImage, generateImage, pixelAt)
import Codec.Picture.JPEGTurbo (encodeRGB)
import Codec.Picture.Jpg (encodeDirectJpegAtQualityWithMetadata, encodeJpegAtQuality)
import Codec.Picture.Png (encodePng)
import Codec.Picture.Types (convertImage, extractLumaPlane, pixelFold)
import Control.Exception (bracket)
import Control.Monad (forM_)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Data.Bits (complement, shiftR, testBit, xor)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.Either (isLeft)
import qualified Data.Text as T
import Data.Word (Word32)
import MediaSandboxTests (jpegOfSize, jpegWithExif)
import qualified Simplex.Chat.Image as M
import Simplex.Chat.Library.Commands (fixedImagePreview, imagePreview)
import Simplex.Chat.Picture (Input (..), PrepareFormat (..), PrepareOutput (..), othersLimits, pickedLimits, prepareOne)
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
  describe "prepared as master" $ do
    it "should prepare test pictures with master's bytes" testFixturesAsMaster
    it "should prepare generated pictures with master's bytes" testGeneratedAsMaster
    it "should halve pictures to at most 4320 pixels per side with master's bytes" testDisplaySideAsMaster
    it "should apply EXIF orientation with master's bytes" testOrientationAsMaster
    it "should keep the Display P3 profile with master's bytes" testDisplayP3AsMaster
    it "should refuse pictures that master refuses" testRefusedAsMaster
    it "should compare with master's scaling, which sharpens as the research code" testScaleResearch
  describe "image preview" $ do
    it "should generate preview of an image file" $ testFilePreview $ CryptoFile "tests/fixtures/test.jpg" Nothing
    it "should generate preview of an encrypted image file" testEncryptedFilePreview
    it "should keep the fixed preview when the file is not an image" $
      imagePreview pickedLimits (CryptoFile "tests/fixtures/test.pdf" Nothing) `shouldReturn` fixedImagePreview
    it "should keep the fixed preview beyond the limits of pictures from others" testPreviewBeyondOthers
    it "should stop an image preview at its time limit" testImagePreviewTimeLimit

testFixturesAsMaster :: IO ()
testFixturesAsMaster =
  forM_ ["test.jpg", "logo.jpg", "logo-large-rgba.png", "preview-issue1.png"] $ \name -> do
    input <- B.readFile $ "tests/fixtures" </> name
    asMaster name input False [PrepareFile PrepareAuto 261120, PrepareDataUri 14000, PrepareFile PrepareJPEG 10000, PrepareFile PreparePNG 10000, PrepareFile PrepareJPEG 20000]
    asMaster name input True [PrepareDataUri 12500]

testGeneratedAsMaster :: IO ()
testGeneratedAsMaster = do
  progressive <- encodeRGB 90 Nothing gradient
  forM_
    [ ("progressive JPEG", progressive),
      ("baseline JPEG", baselineJpeg gradient),
      ("grey JPEG", LB.toStrict $ encodeDirectJpegAtQualityWithMetadata 90 mempty $ extractLumaPlane gradient),
      ("opaque PNG", LB.toStrict $ encodePng gradient),
      ("transparent PNG", LB.toStrict $ encodePng transparentGradient),
      ("16-bit PNG", LB.toStrict $ encodePng $ generateImage (\x y -> PixelRGB16 (fromIntegral x * 512) (fromIntegral y * 512) 0) 128 128),
      ("16-bit transparent PNG", LB.toStrict $ encodePng $ generateImage (\x y -> PixelRGBA16 (fromIntegral x * 512) (fromIntegral y * 512) 0 32768) 128 128)
    ]
    $ \(name, input) -> asMaster name input False [PrepareFile PrepareAuto 261120, PrepareDataUri 14000]

testDisplaySideAsMaster :: IO ()
testDisplaySideAsMaster = do
  forM_ [(8640, 8), (8, 8640), (4320, 4)] $ \size@(w, h) -> do
    asMaster ("opaque PNG " <> show size) (LB.toStrict $ encodePng $ generateImage (\_ _ -> PixelRGB8 0 0 0) w h) False outputs
    asMaster ("transparent PNG " <> show size) (LB.toStrict $ encodePng $ generateImage (\_ _ -> PixelRGBA8 0 0 0 0) w h) False outputs
  forM_ [4320, 4321, 8640, 8641, 17280, 17281, 17282, 34561, 65500] $ \side -> forM_ [(side, 16), (16, side)] $ \size@(w, h) -> do
    jpeg <- encodeRGB 90 Nothing $ generateImage (\_ _ -> PixelRGB8 128 128 128) w h
    asMaster ("JPEG " <> show size) jpeg False [PrepareFile PrepareJPEG 261120]
  where
    outputs = [PrepareFile PrepareAuto 261120, PrepareDataUri 12500, PrepareDataUri 14000]

testOrientationAsMaster :: IO ()
testOrientationAsMaster = do
  jpeg <- encodeRGB 100 Nothing $ generateImage quadrant 64 32
  forM_ [1 .. 8] $ \orientation ->
    asMaster ("orientation " <> show orientation) (jpegWithExif orientation jpeg) False [PrepareFile PrepareJPEG 261120, PrepareDataUri 14000]
  where
    quadrant x y = case (x < 32, y < 16) of
      (True, True) -> PixelRGB8 255 0 0
      (False, True) -> PixelRGB8 0 255 0
      (True, False) -> PixelRGB8 0 0 255
      (False, False) -> PixelRGB8 255 255 255

testDisplayP3AsMaster :: IO ()
testDisplayP3AsMaster = do
  displayP3 <- B.readFile displayP3File
  jpeg <- encodeRGB 90 Nothing gradient
  asMaster "Display P3 JPEG" (withIccProfile [iccChunk 1 1 displayP3] jpeg) False $
    [PrepareFile PrepareJPEG 261120, PrepareFile PreparePNG 261120, PrepareDataUri 14000]
      <> [PrepareFile PrepareJPEG limit | limit <- [4799, 4800]]
      <> [PrepareDataUri limit | limit <- [6399, 6400]]
  asMaster "Display P3 PNG" (pngWithIccProfile displayP3 $ LB.toStrict $ encodePng transparentGradient) False [PrepareFile PrepareAuto 261120, PrepareDataUri 14000]

testRefusedAsMaster :: IO ()
testRefusedAsMaster =
  forM_ inputs $ \(name, input) -> do
    prepared <- prepareOne pickedLimits (InputBytes input) False output
    master <- masterPrepared input False output
    (name, isLeft prepared, isLeft master) `shouldBe` (name, True, True)
  where
    output = PrepareFile PrepareAuto 261120
    jpeg = baselineJpeg $ generateImage (\_ _ -> PixelRGB8 128 128 128) 64 48
    sof = B.length $ fst $ B.breakSubstring "\xFF\xC0" jpeg
    patchAt i bytes = B.take i jpeg <> B.pack bytes <> B.drop (i + length bytes) jpeg
    sides w h = patchAt (sof + 5) $ concatMap (\v -> [fromIntegral (v `shiftR` 8), fromIntegral v]) [h, w :: Int]
    inputs :: [(String, B.ByteString)]
    inputs =
      [ ("12-bit JPEG", patchAt (sof + 4) [12]),
        ("lossless JPEG", patchAt (sof + 1) [0xC3]),
        ("JPEG with a side above 65500", sides 65501 16),
        ("JPEG above 2^28 pixels", sides 16385 16384),
        ("PNG with short image data", pngShortImageData),
        ("PNG with a side above 16384", pngSideAbove16384),
        ("text", "not a picture")
      ]

testScaleResearch :: IO ()
testScaleResearch = do
  Right src <- decodeImage <$> B.readFile "tests/fixtures/preview-issue1.png"
  Right (ImageRGB8 expected) <- decodeImage <$> B.readFile "tests/fixtures/preview-issue1-400x200-sharpened.png"
  let scaled = M.scaleRGB8 (convertRGB8 src) (400, 200)
  (imageWidth scaled, imageHeight scaled) `shouldBe` (400, 200)
  pixelFold (\n x y p -> if p == pixelAt expected x y then n else n + 1) (0 :: Int) scaled `shouldBe` 0

asMaster :: String -> B.ByteString -> Bool -> [PrepareOutput] -> IO ()
asMaster name input square outputs
  | arch /= "x86_64" = pendingWith "master's Neon code paths encode other bytes on Arm"
  | otherwise = forM_ outputs $ \output -> do
      prepared <- bytes <$> prepareOne pickedLimits (InputBytes input) square output
      master <- bytes <$> masterPrepared input square output
      (name, output, B.length <$> prepared, prepared == master) `shouldBe` (name, output, B.length <$> master, True)
  where
    bytes = either (const Nothing) Just

masterPrepared :: B.ByteString -> Bool -> PrepareOutput -> IO (Either String B.ByteString)
masterPrepared input square output = runExceptT $ do
  (decoded, decodedProfile) <- ExceptT $ M.decodeResizable input
  let img = if square then M.cropToSquare decoded else decoded
  fmap LB.toStrict $ ExceptT $ case output of
    PrepareDataUri maxSize -> M.resizeImageDataUri (fromIntegral maxSize) img decodedProfile
    PrepareFile format maxSize -> M.resizeImage (masterFormat format img) (fromIntegral maxSize) img decodedProfile
  where
    masterFormat = \case
      PrepareAuto -> M.imageFormat
      PrepareJPEG -> const M.IFJpeg
      PreparePNG -> const M.IFPng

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

testPreviewBeyondOthers :: IO ()
testPreviewBeyondOthers = withTempDirectory "tests/tmp" "image-preview" $ \dir -> do
  let path = dir </> "large.jpg"
      f = CryptoFile path Nothing
  B.writeFile path . jpegOfSize (4321, 4320) =<< encodeRGB 90 Nothing gradient
  imagePreview othersLimits f `shouldReturn` fixedImagePreview
  ImageData preview <- imagePreview pickedLimits f
  preview `shouldSatisfy` ("data:image/jpg;base64," `T.isPrefixOf`)

testImagePreviewTimeLimit :: IO ()
testImagePreviewTimeLimit = withTempDirectory "tests/tmp" "image-preview" $ \dir -> do
  let path = dir </> "test.jpg"
  callProcess "mkfifo" [path]
  bracket (openFile path ReadWriteMode) hClose $ \_ ->
    timeout 100000 (imagePreview pickedLimits $ CryptoFile path Nothing) `shouldReturn` Nothing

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

gradient :: Image PixelRGB8
gradient = generateImage (\x y -> PixelRGB8 (fromIntegral $ x * 4) (fromIntegral $ y * 5) 128) 64 48

transparentGradient :: Image PixelRGBA8
transparentGradient = generateImage (\x y -> PixelRGBA8 (fromIntegral $ x * 4) (fromIntegral $ y * 5) 128 (fromIntegral $ 255 - x)) 64 48

displayP3File :: FilePath
displayP3File = "src/Simplex/Chat/Image/DisplayP3-v4.icc"

baselineJpeg :: Image PixelRGB8 -> B.ByteString
baselineJpeg = LB.toStrict . encodeJpegAtQuality 90 . convertImage
