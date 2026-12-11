{-# LANGUAGE CPP #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}

{-# OPTIONS_GHC -fno-warn-orphans #-}

module MobileTests (mobileTests) where

import ChatClient
import ChatTests.DBUtils
import ChatTests.Utils
import Codec.Picture (DynamicImage (ImageRGBA8), GifLooping (..), Image (..), Pixel8, PixelRGB8 (..), PixelRGBA8 (..), encodeBitmap, encodePng, encodeTiff, generateImage)
import qualified Codec.Picture as JP
import Codec.Picture.Gif (GifFrame (..))
import Codec.Picture.JPEGTurbo (encodeRGB)
import Control.Concurrent (forkIO)
import Control.Concurrent.Async (concurrently, forConcurrently)
import Control.Concurrent.STM
import Control.Monad (forM, forM_, replicateM)
import Control.Monad.Except
import Data.Aeson (FromJSON)
import qualified Data.Aeson as J
import qualified Data.Aeson.Key as JK
import qualified Data.Aeson.TH as JQ
import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Char8 as BS
import Data.ByteString.Internal (create)
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.Int (Int32)
import Data.Time.Clock (getCurrentTime)
import qualified Data.Vector.Storable as VS
import Data.Word (Word8, Word32)
import Foreign.C
import Foreign.Marshal.Alloc (alloca, allocaBytes, mallocBytes)
import Foreign.Marshal.Array (peekArray)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr
import Foreign.StablePtr
import Foreign.Storable (peek)
import GHC.IO.Encoding (setLocaleEncoding, setFileSystemEncoding, setForeignEncoding)
import qualified GHC.IO.FD as FD
import GHC.IO.Handle.FD (fdToHandle)
import ImageTests (adobeCmykJpeg, avifFixture, baselineJpeg, blue, blueImage, cameraRawFiles, cameraRawTiffs, gifAnimation, gifColours, gifFrame, green, greyTiff, iccChunk, iccProfile, jpegWithExif, linear128AsSrgb, linearProfile, littleEndianInt, orientedTiff, p3Primaries, p3Profile, pngShortImageData, pngSideAbove16384, pngWithIccProfile, quadrant, quadrants, red, srgbPrimaries, webpAnimation, webpChunk, webpContainer, webpVp8x, white, withIccProfile)
import JSONFixtures
import Simplex.Chat
import Simplex.Chat.Badges (BadgeInfo (..), BadgeRequest (..), BadgeType (..), generateMasterKey, verifyCredential)
import Simplex.Chat.Controller (ChatConfig (..), ChatController (..), ChatDatabase (..))
import Simplex.Chat.Image (ColourProfile (..), ImageFormat (..), PreparedOutput (..), ShownFrames (..), maxDecodeMemoryMB, pickedImageLimits, prepareOne)
import Simplex.Chat.Mobile hiding (error)
import Simplex.Chat.Mobile.Badges hiding (error)
import Simplex.Chat.Mobile.File
import Simplex.Chat.Mobile.Shared
import Simplex.Chat.Mobile.WebRTC
import Simplex.Chat.Options.DB
import Simplex.Chat.Store
import Simplex.Chat.Store.Profiles
import Simplex.Chat.Types (AgentUserId (..), Profile (..))
import Simplex.Messaging.Agent.Client (AgentClient (..))
import Simplex.Messaging.Agent.Env.SQLite (AgentConfig (..), Env (..))
import Simplex.Messaging.Agent.Store.Shared (MigrationConfig (..), MigrationConfirmation (..))
import qualified Simplex.Messaging.Agent.Store.SQLite.DB as DB
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.File (CryptoFile(..), CryptoFileArgs (..))
import qualified Simplex.Messaging.Crypto.File as CF
import Simplex.Messaging.Encoding.String
import Simplex.Messaging.Parsers (dropPrefix, sumTypeJSON)
import System.Directory (copyFile)
import System.FilePath ((</>))
import System.IO (IOMode (..), hClose, hSetFileSize, utf8, withBinaryFile)
import System.IO.Error (tryIOError)
import System.Posix.Internals (c_close, c_open, fdStat, o_RDONLY, setNonBlockingFD, withFilePath)
import System.Process (createPipeFd)
import Test.Hspec hiding (it)

mobileTests :: HasCallStack => SpecWith TestParams
mobileTests = do
  describe "mobile API" $ do
    runIO $ do
      setLocaleEncoding utf8
      setFileSystemEncoding utf8
      setForeignEncoding utf8
    it "start new chat without user" testChatApiNoUser
    it "start new chat with existing user" testChatApi
    it "should set queue size via C API" testChatMigrateInitQueueCApi
    it "should encrypt/decrypt WebRTC frames" testMediaApi
    it "should encrypt/decrypt WebRTC frames via C API" testMediaCApi
    describe "should read/write encrypted files via C API" $ do
      it "latin1 name" $ testFileCApi "test"
      it "utf8 name 1" $ testFileCApi "тест"
      it "utf8 name 2" $ testFileCApi "👍"
      it "no exception on missing file" testMissingFileCApi
    describe "should encrypt/decrypt files via C API" $ do
      it "latin1 name" $ testFileEncryptionCApi "test"
      it "utf8 name 1" $ testFileEncryptionCApi "тест"
      it "utf8 name 2" $ testFileEncryptionCApi "👍"
      it "no exception on missing file" testMissingFileEncryptionCApi
    describe "validate name" $ do
      it "should convert invalid name to a valid name" testValidNameCApi
    describe "JSON length" $ do
      it "should compute length of JSON encoded string" testChatJsonLengthCApi
    describe "Parsers" $ do
      it "should parse server address" testChatParseServer
      it "should parse and sanitize URI" testChatParseUri
    describe "Badges" $ do
      it "should generate key and issue badge via C API, verify credential" testBadgeKeygenIssueCApi
    describe "Images" $ do
      it "should resize image to data URI via C API" testResizeImageUriCApi
      it "should resize image to data size via C API" testResizeImageCApi
      it "should choose image format by transparency via C API" testResizeImageAutoFormatCApi
      it "should resize JPEG with a side above 16384 via C API" testResizeLargeJpegCApi
      it "should resize image from a file path via C API" testResizeImageFileCApi
      it "should prepare a picture and its preview from a file in one call via C API" testImagePrepareCApi
      it "should resize image from a file descriptor via C API" testResizeImageFdCApi
      it "should refuse malformed PNG via C API" testResizeMalformedPngCApi
    describe "Image API" $ do
      it "should open pictures within a size via C API" testImageOpenCApi
      it "should write chat_image_info in its C layout via C API" testImageInfoLayoutCApi
      it "should write frames in premultiplied RGBA and BGRA via C API" testImageFrameCApi
      it "should apply EXIF orientation via C API" testImageOrientationCApi
      it "should decode JPEG at the scale that fits the box in its orientation via C API" testImageJpegScaleCApi
      it "should return the status of pictures that do not open via C API" testImageStatusCApi
      it "should open BMP pictures via C API" $ testImageFormatCApi "bmp" encodeBitmap
      it "should open TIFF pictures via C API" $ testImageFormatCApi "tiff" encodeTiff
      it "should decode TIFF in its orientation at the size that fits the box via C API" testImageTiffOrientationCApi
      it "should return the status of a format not decoded for camera RAW files via C API" testImageCameraRawCApi
      it "should return the BMP file header of a DIB via C API" testImageBmpHeaderCApi
      it "should open encrypted picture files via C API" testImageEncryptedFileCApi
      it "should open JPEG from others up to 4320 x 4320 pixels via C API" $ testImagePixelLimitCApi "jpg" False $ encodeRGB 90 Nothing . blueImage
      it "should open PNG from others up to 4320 x 4320 pixels via C API" $ testImagePixelLimitCApi "png" False $ pure . LB.toStrict . encodePng . blueImage
      it "should open WebP from others up to 4320 x 4320 pixels via C API" $ testImagePixelLimitCApi "webp" True $ \(w, h) -> webpWithSides w h <$> B.readFile "./tests/fixtures/webp/lossless-alpha-9000x9000.webp"
      it "should open GIF from others up to 4320 x 4320 pixels via C API" $ testImagePixelLimitCApi "gif" True $ \size -> pure $ gifAnimation size LoopingNever [gifFrame size 0 $ \_ _ -> 2]
      it "should open BMP from others up to 4320 x 4320 pixels via C API" $ testImagePixelLimitCApi "bmp" True $ pure . LB.toStrict . encodeBitmap . greyImage
      it "should open TIFF from others up to 4320 x 4320 pixels via C API" $ testImagePixelLimitCApi "tiff" True $ pure . LB.toStrict . encodeTiff . greyImage
      it "should apply the memory and file limits of pictures from others and of picked pictures via C API" testImageLimitsCApi
      it "should read pictures from a pipe up to the limit via C API" testImagePipeCApi
      it "should refuse invalid frame arguments via C API" testImageFrameArgumentsCApi
      it "should open pictures on several threads via C API" testImageThreadsCApi
      it "should play GIF frames in order with their durations and loop count via C API" testImageGifAnimationCApi
      it "should play a GIF frame that fails to decode as the frame before it via C API" testImageGifFrameErrorCApi
      it "should play WebP frames in order at the size within the box via C API" testImageWebpAnimationCApi
      it "should open animations outside their bounds as their first frame via C API" testImageAnimationBoundsCApi
      it "should open a received 4320x4320 JPEG and GIF at full size via C API" testImageFullSizeCApi
      it "should report the Display P3 profile of pictures and animations via C API" testImageColourProfileCApi
      it "should convert the colours of other profiles via C API" testImageColourConversionCApi
      it "should show Adobe CMYK JPEG in its colours via C API" testImageAdobeCmykCApi
      it "should record the info and frames of the fixture pictures via C API" testImageFixturesCApi

noActiveUser :: LB.ByteString
noActiveUser =
#if defined(darwin_HOST_OS) && defined(swiftJSON)
  noActiveUserSwift
#else
  noActiveUserTagged
#endif

activeUserExists :: LB.ByteString
activeUserExists =
#if defined(darwin_HOST_OS) && defined(swiftJSON)
  activeUserExistsSwift
#else
  activeUserExistsTagged
#endif

activeUser :: LB.ByteString
activeUser =
#if defined(darwin_HOST_OS) && defined(swiftJSON)
  activeUserSwift
#else
  activeUserTagged
#endif

chatStarted :: LB.ByteString
chatStarted =
#if defined(darwin_HOST_OS) && defined(swiftJSON)
  chatStartedSwift
#else
  chatStartedTagged
#endif

connectionsDiff :: LB.ByteString
connectionsDiff =
#if defined(darwin_HOST_OS) && defined(swiftJSON)
  connectionsDiffSwift
#else
  connectionsDiffTagged
#endif

parsedMarkdown :: LB.ByteString
parsedMarkdown =
#if defined(darwin_HOST_OS) && defined(swiftJSON)
  parsedMarkdownSwift
#else
  parsedMarkdownTagged
#endif

testChatApiNoUser :: TestParams -> IO ()
testChatApiNoUser ps = do
  let tmp = tmpPath ps
      dbPrefix = tmp </> "1"
  Right cc <- chatMigrateInit dbPrefix "" "yesUp"
  Left (DBMErrorNotADatabase _) <- chatMigrateInit dbPrefix "myKey" "yesUp"
  chatSendCmd cc "/u" `shouldReturn` noActiveUser
  chatSendCmd cc "/_start" `shouldReturn` noActiveUser
  chatSendCmd cc "/create user alice Alice" `shouldReturn` activeUser
  chatSendCmd cc "/_start" `shouldReturn` chatStarted

testChatApi :: TestParams -> IO ()
testChatApi ps = do
  let tmp = tmpPath ps
      dbPrefix = tmp </> "1"
  Right ChatDatabase {chatStore, agentStore} <- createChatDatabase (ChatDbOpts dbPrefix "myKey" DB.TQOff True) (MigrationConfig MCYesUp Nothing)
  insertUser agentStore
  ts <- getCurrentTime
  Right _ <- withTransaction chatStore $ \db -> runExceptT $ createUserRecordAt db (AgentUserId 1) False False aliceProfile {preferences = Nothing} True ts
  Right cc <- chatMigrateInit dbPrefix "myKey" "yesUp"
  Left (DBMErrorNotADatabase _) <- chatMigrateInit dbPrefix "" "yesUp"
  Left (DBMErrorNotADatabase _) <- chatMigrateInit dbPrefix "anotherKey" "yesUp"
  chatSendCmd cc "/u" `shouldReturn` activeUser
  chatSendCmd cc "/create user alice Alice" `shouldReturn` activeUserExists
  chatSendCmd cc "/_start" `shouldReturn` chatStarted
  chatRecvMsg cc `shouldReturn` connectionsDiff
  chatRecvMsgWait cc 10000 `shouldReturn` ""
  chatParseMarkdown "hello" `shouldBe` "{}"
  chatParseMarkdown "*hello*" `shouldBe` parsedMarkdown

testChatMigrateInitQueueCApi :: TestParams -> IO ()
testChatMigrateInitQueueCApi ps = do
  cPath <- newCString $ tmpPath ps </> "1"
  cKey <- newCString ""
  cConfirm <- newCString "yesUp"
  alloca $ \ctrlPtr -> do
    let migrateInit queueSize = peekCAString =<< cChatMigrateInitQueue cPath cKey cConfirm queueSize ctrlPtr
    migrateInit 0 `shouldReturn` jsonStr DBMInvalidQueueSize
    migrateInit (-1) `shouldReturn` jsonStr DBMInvalidQueueSize
    migrateInit 65536 `shouldReturn` jsonStr DBMOk
    ChatController {config = ChatConfig {tbqSize}, smpAgent = AgentClient {agentEnv = Env {config = AgentConfig {tbqSize = agentQSize}}}} <- deRefStablePtr =<< peek ctrlPtr
    tbqSize `shouldBe` 65536
    agentQSize `shouldBe` 65536
  where
    jsonStr = LB.unpack . J.encode

testMediaApi :: HasCallStack => TestParams -> IO ()
testMediaApi ps = do
  let tmp = tmpPath ps
  Right c@ChatController {random = g} <- chatMigrateInit (tmp </> "1") "" "yesUp"
  cc <- newStablePtr c
  key <- atomically $ C.randomBytes 32 g
  frame <- atomically $ C.randomBytes 100 g
  let keyStr = strEncode key
      reserved = B.replicate (C.authTagSize + C.gcmIVSize) 0
      frame' = frame <> reserved
  Right encrypted <- runExceptT $ chatEncryptMedia cc keyStr frame'
  encrypted `shouldNotBe` frame'
  B.length encrypted `shouldBe` B.length frame'
  runExceptT (chatDecryptMedia keyStr encrypted) `shouldReturn` Right frame'

testMediaCApi :: HasCallStack => TestParams -> IO ()
testMediaCApi ps = do
  let tmp = tmpPath ps
  Right c@ChatController {random = g} <- chatMigrateInit (tmp </> "1") "" "yesUp"
  cc <- newStablePtr c
  key <- atomically $ C.randomBytes 32 g
  frame <- atomically $ C.randomBytes 100 g
  let keyStr = strEncode key
      reserved = B.replicate (C.authTagSize + C.gcmIVSize) 0
      frame' = frame <> reserved
  encrypted <- test (cChatEncryptMedia cc) keyStr frame'
  encrypted `shouldNotBe` frame'
  test cChatDecryptMedia keyStr encrypted `shouldReturn` frame'
  where
    test :: HasCallStack => (CString -> Ptr Word8 -> CInt -> IO CString) -> ByteString -> ByteString -> IO ByteString
    test f keyStr frame = do
      let len = B.length frame
          cLen = fromIntegral len
      ptr <- mallocBytes len
      putByteString ptr frame
      cKeyStr <- newCAString $ BS.unpack keyStr
      (f cKeyStr ptr cLen >>= peekCAString) `shouldReturn` ""
      getByteString ptr cLen

instance FromJSON WriteFileResult where
  parseJSON = $(JQ.mkParseJSON (sumTypeJSON $ dropPrefix "WF") ''WriteFileResult)

instance FromJSON ReadFileResult where
  parseJSON = $(JQ.mkParseJSON (sumTypeJSON $ dropPrefix "RF") ''ReadFileResult)

instance FromJSON PreparedImageResult where
  parseJSON = $(JQ.mkParseJSON (sumTypeJSON $ dropPrefix "PI") ''PreparedImageResult)

testFileCApi :: FilePath -> TestParams -> IO ()
testFileCApi fileName ps = do
  let tmp = tmpPath ps
  cc <- mkCCPtr tmp
  src <- B.readFile "./tests/fixtures/test.pdf"
  let path = tmp </> (fileName <> ".pdf")
  cPath <- newCString path
  let len = B.length src
      cLen = fromIntegral len
  ptr <- mallocBytes $ B.length src
  putByteString ptr src
  r <- peekCAString =<< cChatWriteFile cc cPath ptr cLen
  Just (WFResult cfArgs@(CFArgs key nonce)) <- jDecode r
  let encryptedFile = CryptoFile path $ Just cfArgs
  CF.getFileContentsSize encryptedFile `shouldReturn` fromIntegral (B.length src)
  cKey <- encodedCString key
  cNonce <- encodedCString nonce
  -- the returned pointer contains 0, buffer length as Word32, then buffer
  ptr' <- cChatReadFile cPath cKey cNonce
  peek ptr' `shouldReturn` (0 :: Word8)
  sz :: Word32 <- peek (ptr' `plusPtr` 1)
  let sz' = fromIntegral sz
  contents <- create sz' $ \toPtr -> copyBytes toPtr (ptr' `plusPtr` 5) sz'
  contents `shouldBe` src
  sz' `shouldBe` len

testMissingFileCApi :: TestParams -> IO ()
testMissingFileCApi ps = do
  let tmp = tmpPath ps
  let path = tmp </> "missing_file"
  cPath <- newCString path
  CFArgs key nonce <- atomically . CF.randomArgs =<< C.newRandom
  cKey <- encodedCString key
  cNonce <- encodedCString nonce
  ptr <- cChatReadFile cPath cKey cNonce
  peek ptr `shouldReturn` 1
  err <- peekCAString (ptr `plusPtr` 1)
  err `shouldContain` "missing_file: openBinaryFile: does not exist"

testFileEncryptionCApi :: FilePath -> TestParams -> IO ()
testFileEncryptionCApi fileName ps = do
  let tmp = tmpPath ps
  cc <- mkCCPtr tmp
  let fromPath = tmp </> (fileName <> ".source.pdf")
  copyFile "./tests/fixtures/test.pdf" fromPath
  src <- B.readFile fromPath
  cFromPath <- newCString fromPath
  let toPath = tmp </> (fileName <> ".encrypted.pdf")
  cToPath <- newCString toPath
  r <- peekCAString =<< cChatEncryptFile cc cFromPath cToPath
  Just (WFResult cfArgs@(CFArgs key nonce)) <- jDecode r
  CF.getFileContentsSize (CryptoFile toPath $ Just cfArgs) `shouldReturn` fromIntegral (B.length src)
  cKey <- encodedCString key
  cNonce <- encodedCString nonce
  let toPath' = tmp </> (fileName <> ".decrypted.pdf")
  cToPath' <- newCString toPath'
  "" <- peekCAString =<< cChatDecryptFile cToPath cKey cNonce cToPath'
  B.readFile toPath' `shouldReturn` src

testMissingFileEncryptionCApi :: TestParams -> IO ()
testMissingFileEncryptionCApi ps = do
  let tmp = tmpPath ps
  cc <- mkCCPtr tmp
  let fromPath = tmp </> "missing_file.source.pdf"
      toPath = tmp </> "missing_file.encrypted.pdf"
  cFromPath <- newCString fromPath
  cToPath <- newCString toPath
  r <- peekCAString =<< cChatEncryptFile cc cFromPath cToPath
  Just (WFError err) <- jDecode r
  err `shouldContain` fromPath
  CFArgs key nonce <- atomically . CF.randomArgs =<< C.newRandom
  cKey <- encodedCString key
  cNonce <- encodedCString nonce
  let toPath' = tmp </> "missing_file.decrypted.pdf"
  cToPath' <- newCString toPath'
  err' <- peekCAString =<< cChatDecryptFile cToPath cKey cNonce cToPath'
  err' `shouldContain` toPath

mkCCPtr :: FilePath -> IO (StablePtr ChatController)
mkCCPtr tmp = either (error . show) newStablePtr =<< chatMigrateInit (tmp </> "1") "" "yesUp"

testValidNameCApi :: TestParams -> IO ()
testValidNameCApi _ = do
  let goodName = "Джон Доу 👍"
  cName1 <- cChatValidName =<< newCString goodName
  peekCString cName1 `shouldReturn` goodName
  cName2 <- cChatValidName =<< newCString " @'Джон'  Доу   👍 "
  peekCString cName2 `shouldReturn` goodName

testChatJsonLengthCApi :: TestParams -> IO ()
testChatJsonLengthCApi _ = do
  cInt1 <- cChatJsonLength =<< newCString "Hello!"
  cInt1 `shouldBe` 6
  cInt2 <- cChatJsonLength =<< newCString "こんにちは！"
  cInt2 `shouldBe` 18

testChatParseServer :: TestParams -> IO ()
testChatParseServer _ = do
  pure ()

testChatParseUri :: TestParams -> IO ()
testChatParseUri _ = do
  pure ()

-- Generate a server keypair and issue a badge credential via the C FFI,
-- constructing the request from the typed records, then verify the issued
-- credential's BBS signature on the Haskell side.
testBadgeKeygenIssueCApi :: TestParams -> IO ()
testBadgeKeygenIssueCApi _ = do
  g <- C.newRandom
  IssuerKeyPair {publicKey, secretKey} <- ffiResult =<< (peekCString =<< cChatBadgeKeygen)
  mk <- generateMasterKey g
  badgeExpiry <- getCurrentTime
  let req = BadgeIssueReq {badgeKeyIdx = 1, secretKey, request = BadgeRequest {masterKey = mk, badgeInfo = BadgeInfo {badgeType = BTSupporter, badgeExpiry, badgeExtra = ""}}}
  cred <- ffiResult =<< (peekCString =<< cChatBadgeIssue =<< newCString (LB.unpack (J.encode req)))
  verifyCredential publicKey cred `shouldReturn` True

testResizeImageUriCApi :: TestParams -> IO ()
testResizeImageUriCApi _ = do
  (ptr, len) <- cBuffer =<< B.readFile "./tests/fixtures/test.jpg"
  uri <- peekCAString =<< cChatResizeImageUri ptr len 14000
  uri `shouldStartWith` "data:image/jpg;base64,"
  length uri `shouldSatisfy` (<= 14000)
  (webpPtr, webpLen) <- cBuffer =<< B.readFile "./tests/fixtures/webp/lossy.webp"
  webpUri <- peekCAString =<< cChatResizeImageUri webpPtr webpLen 14000
  webpUri `shouldStartWith` "data:image/jpg;base64,"
  length webpUri `shouldSatisfy` (<= 14000)
  (ptr', len') <- cBuffer "not an image"
  (peekCAString =<< cChatResizeImageUri ptr' len' 14000) `shouldReturn` ""

testResizeImageCApi :: TestParams -> IO ()
testResizeImageCApi _ = do
  (ptr, len) <- cBuffer =<< B.readFile "./tests/fixtures/test.jpg"
  let resizeToDataSize png = do
        Right bytes <- B64.decode . BS.pack <$> (peekCAString =<< cChatResizeImage ptr len 100000 png)
        B.length bytes `shouldSatisfy` (<= 100000)
        pure bytes
  B.take 2 <$> resizeToDataSize 0 `shouldReturn` "\xFF\xD8"
  B.take 8 <$> resizeToDataSize 1 `shouldReturn` "\x89PNG\r\n\x1a\n"

testResizeImageAutoFormatCApi :: TestParams -> IO ()
testResizeImageAutoFormatCApi _ = do
  B.take 2 <$> resizeWithAutoFormat "./tests/fixtures/test.jpg" `shouldReturn` "\xFF\xD8"
  B.take 8 <$> resizeWithAutoFormat "./tests/fixtures/logo-large-rgba.png" `shouldReturn` "\x89PNG\r\n\x1a\n"
  where
    resizeWithAutoFormat path = do
      (ptr, len) <- cBuffer =<< B.readFile path
      Right bytes <- B64.decode . BS.pack <$> (peekCAString =<< cChatResizeImage ptr len 100000 (-1))
      pure bytes

testResizeLargeJpegCApi :: TestParams -> IO ()
testResizeLargeJpegCApi _ = do
  (ptr, len) <- cBuffer =<< encodeRGB 90 Nothing (generateImage (\_ _ -> PixelRGB8 128 128 128) 20000 16)
  Right bytes <- B64.decode . BS.pack <$> (peekCAString =<< cChatResizeImage ptr len 261120 (-1))
  B.take 2 bytes `shouldBe` "\xFF\xD8"

testResizeImageFileCApi :: TestParams -> IO ()
testResizeImageFileCApi ps = do
  uri <- peekCAString =<< withCString "./tests/fixtures/test.jpg" (`cChatResizeImageFileUri` 14000)
  uri `shouldStartWith` "data:image/jpg;base64,"
  length uri `shouldSatisfy` (<= 14000)
  Right bytes <- B64.decode . BS.pack <$> (peekCAString =<< withCString "./tests/fixtures/logo-large-rgba.png" (\path -> cChatResizeImageFile path 100000 (-1)))
  B.take 8 bytes `shouldBe` "\x89PNG\r\n\x1a\n"
  Right webpBytes <- B64.decode . BS.pack <$> (peekCAString =<< withCString "./tests/fixtures/webp/lossless-alpha.webp" (\path -> cChatResizeImageFile path 100000 (-1)))
  B.take 8 webpBytes `shouldBe` "\x89PNG\r\n\x1a\n"
  animatedUri <- peekCAString =<< withCString "./tests/fixtures/webp/animated.webp" (`cChatResizeImageFileUri` 14000)
  animatedUri `shouldStartWith` "data:image/png;base64,"
  length animatedUri `shouldSatisfy` (<= 14000)
  deflateUri <- peekCAString =<< withCString "./tests/fixtures/tiff/deflate.tiff" (`cChatResizeImageFileUri` 14000)
  writeFixture "api/images/resize-file-uri" $ J.object ["webp/animated.webp" J..= animatedUri, "tiff/deflate.tiff" J..= deflateUri]
  (peekCAString =<< withCString "./tests/fixtures/missing.jpg" (`cChatResizeImageFileUri` 14000)) `shouldReturn` ""
  oversized <- oversizedJpegFile ps
  (peekCAString =<< withCString oversized (`cChatResizeImageFileUri` 14000)) `shouldReturn` ""

testImagePrepareCApi :: TestParams -> IO ()
testImagePrepareCApi ps = do
  forM_ ["./tests/fixtures/test.jpg", "./tests/fixtures/logo-large-rgba.png"] $ \path -> do
    image <- peekCAString =<< withCString path (\p -> cChatResizeImageFile p 261120 (-1))
    preview <- peekCAString =<< withCString path (`cChatResizeImageFileUri` 14000)
    prepared <- peekCAString =<< withCString path (\p -> cChatImagePrepare p 0 261120 14000 0)
    jDecode prepared `shouldReturn` Just (PIResult image preview)
    fd <- openFd path
    (peekCAString =<< cChatImagePrepareFd fd 0 261120 14000 0) `shouldReturn` prepared
    piped <- pipeFd =<< B.readFile path
    (peekCAString =<< cChatImagePrepareFd piped 0 261120 14000 0) `shouldReturn` prepared
  let photo = tmpPath ps </> "photo.jpg"
  B.writeFile photo =<< encodeRGB 90 Nothing (generateImage (\_ _ -> PixelRGB8 128 128 128) 4032 3024)
  shared <- peekCAString =<< withCString photo (\p -> cChatImagePrepare p 1 261120 14000 60)
  Just (PIResult image _) <- jDecode shared
  Right bytes <- pure $ B64.decode $ BS.pack image
  fmap (\img -> (JP.dynamicMap JP.imageWidth img, JP.dynamicMap JP.imageHeight img)) (JP.decodeImage bytes) `shouldBe` Right (2000, 1500)
  refused <- peekCAString =<< withCString photo (\p -> cChatImagePrepare p 1 261120 14000 4)
  Just (PIError _) <- jDecode refused
  let tiffPath = "./tests/fixtures/tiff/deflate.tiff"
  tiff <- B.readFile tiffPath
  fromBytes <- B.useAsCStringLen tiff $ \(p, n) -> peekCAString =<< cChatResizeImage (castPtr p) (fromIntegral n) 261120 (-1)
  fromBytes `shouldNotBe` ""
  (peekCAString =<< withCString tiffPath (\p -> cChatResizeImageFile p 261120 (-1))) `shouldReturn` fromBytes
  let largeTiff = tmpPath ps </> "large.tiff"
  LB.writeFile largeTiff $ encodeTiff $ generateImage (\x y -> PixelRGB8 (fromIntegral x) (fromIntegral y) 0) 1024 1024
  tooLarge <- peekCAString =<< withCString largeTiff (\p -> cChatImagePrepare p 1 261120 14000 2)
  jDecode tooLarge `shouldReturn` Just (PIError "image file is too large")
  missing <- peekCAString =<< withCString "./tests/fixtures/missing.jpg" (\p -> cChatImagePrepare p 0 261120 14000 0)
  Just (PIError _) <- jDecode missing
  pure ()

testResizeImageFdCApi :: TestParams -> IO ()
testResizeImageFdCApi ps = do
  jpeg <- openFd "./tests/fixtures/test.jpg"
  jpegFile <- fdStat jpeg
  uri <- peekCAString =<< cChatResizeImageFdUri jpeg 14000
  uri `shouldStartWith` "data:image/jpg;base64,"
  length uri `shouldSatisfy` (<= 14000)
  isOpen jpeg jpegFile `shouldReturn` False
  piped <- pipeFd =<< B.readFile "./tests/fixtures/test.jpg"
  pipedFile <- fdStat piped
  pipedUri <- peekCAString =<< cChatResizeImageFdUri piped 14000
  pipedUri `shouldStartWith` "data:image/jpg;base64,"
  isOpen piped pipedFile `shouldReturn` False
  pdf <- openFd "./tests/fixtures/test.pdf"
  pdfFile <- fdStat pdf
  (peekCAString =<< cChatResizeImageFd pdf 100000 (-1)) `shouldReturn` ""
  isOpen pdf pdfFile `shouldReturn` False
  dir <- withFilePath "./tests/fixtures" $ \path -> c_open path o_RDONLY 0
  dirFile <- fdStat dir
  (peekCAString =<< cChatResizeImageFdUri dir 14000) `shouldReturn` ""
  isOpen dir dirFile `shouldReturn` False
  (peekCAString =<< cChatResizeImageFdUri 1000000 14000) `shouldReturn` ""
  (peekCAString =<< cChatResizeImageFdUri (-1) 14000) `shouldReturn` ""
  oversized <- openFd =<< oversizedJpegFile ps
  oversizedFile <- fdStat oversized
  (peekCAString =<< cChatResizeImageFdUri oversized 14000) `shouldReturn` ""
  isOpen oversized oversizedFile `shouldReturn` False
  where
    isOpen fd file = either (const False) (== file) <$> tryIOError (fdStat fd)

openFd :: FilePath -> IO CInt
openFd path = FD.fdFD . fst <$> FD.openFile path ReadMode False

pipeFd :: ByteString -> IO CInt
pipeFd s = do
  (r, w) <- createPipeFd
  h <- fdToHandle w
  _ <- forkIO $ B.hPut h s >> hClose h
  pure r

oversizedJpegFile :: TestParams -> IO FilePath
oversizedJpegFile ps = do
  let path = tmpPath ps </> "oversized.jpg"
  copyFile "./tests/fixtures/test.jpg" path
  withBinaryFile path ReadWriteMode (`hSetFileSize` (fromIntegral maxDecodeMemoryMB * 1048576 + 1))
  pure path

testResizeMalformedPngCApi :: TestParams -> IO ()
testResizeMalformedPngCApi _ = do
  refused pngShortImageData
  refused pngSideAbove16384
  where
    refused png = do
      (ptr, len) <- cBuffer png
      (peekCAString =<< cChatResizeImageUri ptr len 14000) `shouldReturn` ""
      (peekCAString =<< cChatResizeImage ptr len 261120 (-1)) `shouldReturn` ""

testImageOpenCApi :: TestParams -> IO ()
testImageOpenCApi _ =
  forM_ pictures $ \(file, (w, h), alpha) ->
    forM_ [openImageFile, openPickedFile] $ \open -> do
      (info, image) <- open ("./tests/fixtures/" <> file) 400 400
      info `shouldBe` OIOpened ImageInfo {frameWidth = w, frameHeight = h, frameCount = 1, loopCount = 1, hasAlpha = alpha, frameProfile = CPNone, shownFrames = AllFrames}
      frame@(0, rgba) <- readFrame image w h 0
      readFrame image w h 0 `shouldReturn` frame
      readFrame image w h 1 `shouldReturn` (0, swapRedBlue rgba)
      cChatImageClose image
  where
    pictures =
      [ ("test.jpg", (400, 225), False),
        ("logo-large-rgba.png", (400, 114), True),
        ("webp/lossy.webp", (128, 128), False),
        ("webp/lossless-alpha.webp", (400, 123), True),
        ("tiff/deflate.tiff", (16, 16), True),
        ("tiff/jpeg.tiff", (16, 16), True),
        ("tiff/float.tiff", (16, 16), True),
        ("tiff/ccitt.tiff", (16, 16), True)
      ]

testImageInfoLayoutCApi :: TestParams -> IO ()
testImageInfoLayoutCApi _ = allocaBytes 28 $ \info -> do
  image <- withCString "./tests/fixtures/logo-large-rgba.png" $ \path -> cChatImageOpenFile path nullPtr nullPtr 400 400 (castPtr info)
  peekArray 7 info `shouldReturn` ([400, 114, 1, 1, 1, 0, 0] :: [Int32])
  cChatImageClose image
  logo <- B.readFile "./tests/fixtures/logo-large-rgba.png"
  p3Image <- B.useAsCString ("data:image/png;base64," <> B64.encode (pngWithIccProfile p3Profile logo)) $ \uri -> cChatImageOpenDataUri uri 400 400 (castPtr info)
  peekArray 7 info `shouldReturn` [400, 114, 1, 1, 1, 0, 1]
  cChatImageClose p3Image
  _ <- withCString "./tests/fixtures/test.pdf" $ \path -> cChatImageOpenFile path nullPtr nullPtr 400 400 (castPtr info)
  peekArray 7 info `shouldReturn` [0, 0, 0, 0, 0, 1, 0]
  _ <- withCString "./tests/fixtures/missing.jpg" $ \path -> cChatImageOpenFile path nullPtr nullPtr 400 400 (castPtr info)
  peekArray 7 info `shouldReturn` [0, 0, 0, 0, 0, 2, 0]
  firstFrame <- withCString "./tests/fixtures/webp/animated-4097x128.webp" $ \path -> cChatImageOpenPickedFile path 400 400 (castPtr info)
  peekArray 7 info `shouldReturn` [400, 12, 1, 1, 1, 3, 0]
  castStablePtrToPtr firstFrame `shouldNotBe` nullPtr
  cChatImageClose firstFrame
  beyondReceived <- withCString "./tests/fixtures/gif/animated-4320x4321.gif" $ \path -> cChatImageOpenPickedFile path 400 400 (castPtr info)
  peekArray 7 info `shouldReturn` [400, 400, 1, 1, 1, 4, 0]
  castStablePtrToPtr beyondReceived `shouldNotBe` nullPtr
  cChatImageClose beyondReceived

testImageFrameCApi :: TestParams -> IO ()
testImageFrameCApi _ = do
  (info, image) <- openDataUri ("data:image/png;base64," <> B64.encode (LB.toStrict $ encodePng $ generateImage pixel 2 2)) 2 2
  info `shouldBe` OIOpened ImageInfo {frameWidth = 2, frameHeight = 2, frameCount = 1, loopCount = 1, hasAlpha = True, frameProfile = CPNone, shownFrames = AllFrames}
  readPaddedFrame image 2 2 4 0 `shouldReturn` (0, B.pack [100, 50, 25, 128, 10, 20, 30, 255, 238, 238, 238, 238, 0, 0, 0, 0, 255, 255, 255, 255, 238, 238, 238, 238])
  readPaddedFrame image 2 2 4 1 `shouldReturn` (0, B.pack [25, 50, 100, 128, 30, 20, 10, 255, 238, 238, 238, 238, 0, 0, 0, 0, 255, 255, 255, 255, 238, 238, 238, 238])
  cChatImageClose image
  where
    pixel :: Int -> Int -> PixelRGBA8
    pixel x y = case (x, y) of
      (0, 0) -> PixelRGBA8 200 100 50 128
      (1, 0) -> PixelRGBA8 10 20 30 255
      (0, _) -> PixelRGBA8 0 0 0 0
      _ -> PixelRGBA8 255 255 255 255

testImageOrientationCApi :: TestParams -> IO ()
testImageOrientationCApi _ = do
  jpeg <- encodeRGB 100 Nothing $ generateImage quadrant 64 32
  forM_ [(1, (64, 32), [red, green, blue, white]), (6, (32, 64), [blue, red, white, green])] $ \(orientation, (w, h), colours) -> do
    (OIOpened ImageInfo {frameWidth, frameHeight}, image) <- openDataUri ("data:image/jpg;base64," <> B64.encode (jpegWithExif False 8 orientation jpeg)) 64 64
    (frameWidth, frameHeight) `shouldBe` (w, h)
    (0, frame) <- readFrame image w h 0
    quadrants (ImageRGBA8 $ Image w h $ VS.fromList $ B.unpack frame) `shouldBe` colours
    readPaddedFrame image w h 4 0 `shouldReturn` (0, B.concat [B.take (w * 4) (B.drop (y * w * 4) frame) <> B.replicate 4 238 | y <- [0 .. h - 1]])
    cChatImageClose image

testImageJpegScaleCApi :: TestParams -> IO ()
testImageJpegScaleCApi _ = do
  jpeg <- encodeRGB 90 Nothing $ generateImage (\x y -> PixelRGB8 (fromIntegral $ x * 4) (fromIntegral $ y * 8) (fromIntegral $ x * y)) 64 32
  forM_ [(1, (32, 16), (32, 96)), (6, (16, 32), (48, 32))] $ \(orientation, box, otherBox) -> do
    let uri = "data:image/jpg;base64," <> B64.encode (jpegWithExif False 8 orientation jpeg)
    frame <- frameWithin uri box
    frameWithin uri otherBox `shouldReturn` frame
  where
    frameWithin uri (w, h) = do
      (OIOpened ImageInfo {frameWidth, frameHeight}, image) <- openDataUri uri w h
      frame <- readFrame image frameWidth frameHeight 0
      ((frameWidth, frameHeight), frame) <$ cChatImageClose image

testImageStatusCApi :: TestParams -> IO ()
testImageStatusCApi _ = do
  avif <- B.readFile avifFixture
  jpeg <- B.readFile "./tests/fixtures/test.jpg"
  forM_
    [ openImageFile avifFixture 64 64,
      openPickedFile avifFixture 64 64,
      openDataUri ("data:image/avif;base64," <> B64.encode avif) 64 64,
      openDataUri ("data:image/tiff;base64," <> B64.encode "II+\0") 64 64,
      openDataUri ("data:image/webp;base64," <> B64.encode ("RIFF" <> littleEndianInt 4 24 <> "WAVEfmt " <> B.replicate 16 0)) 64 64,
      openImageFile "./tests/fixtures/test.pdf" 64 64
    ]
    $ \open -> do
      (info, image) <- open
      info `shouldBe` OIUnsupported
      castStablePtrToPtr image `shouldBe` nullPtr
  forM_
    [ openImageFile "./tests/fixtures/missing.jpg" 64 64,
      openPickedFile "./tests/fixtures/missing.jpg" 64 64,
      openImageFile "./tests/fixtures/test.jpg" 0 64,
      openPickedFile "./tests/fixtures/test.jpg" 64 (-1),
      openDataUri ("data:image/png;base64," <> B64.encode pngShortImageData) 64 64,
      openDataUri ("data:image/jpg;base64," <> B.take 100 (B64.encode jpeg)) 64 64,
      openDataUri ("data:image/jpg;base64," <> B64.encode "\xFF\xD8") 64 64,
      openDataUri ("data:image/bmp;base64," <> B64.encode "BM") 64 64,
      openDataUri ("data:image/tiff;base64," <> B64.encode "II*\0") 64 64,
      openDataUri "data:image/jpg;base64,***" 64 64,
      openDataUri ("data:text/plain;base64," <> B64.encode jpeg) 64 64,
      openDataUri (B64.encode jpeg) 64 64
    ]
    $ \open -> do
      (info, image) <- open
      info `shouldBe` OIRefused
      castStablePtrToPtr image `shouldBe` nullPtr

testImageFormatCApi :: String -> (Image PixelRGB8 -> LB.ByteString) -> TestParams -> IO ()
testImageFormatCApi format encode ps = do
  let picture = LB.toStrict $ encode $ generateImage quadrant 64 32
      path = tmpPath ps </> ("test." <> format)
      rgba = B.pack $ concat [[r, g, b, 255] | y <- [0 .. 31], x <- [0 .. 63], let PixelRGB8 r g b = quadrant x y]
  B.writeFile path picture
  forM_ [openImageFile path 64 64, openPickedFile path 64 64, openDataUri ("data:image/" <> BS.pack format <> ";base64," <> B64.encode picture) 64 64] $ \open -> do
    (info, image) <- open
    info `shouldBe` OIOpened ImageInfo {frameWidth = 64, frameHeight = 32, frameCount = 1, loopCount = 1, hasAlpha = True, frameProfile = CPNone, shownFrames = AllFrames}
    readFrame image 64 32 0 `shouldReturn` (0, rgba)
    readFrame image 64 32 1 `shouldReturn` (0, swapRedBlue rgba)
    cChatImageClose image
  (OIOpened ImageInfo {frameWidth, frameHeight}, scaled) <- openImageFile path 16 16
  (frameWidth, frameHeight) `shouldBe` (16, 8)
  (0, frame) <- readFrame scaled 16 8 0
  quadrants (ImageRGBA8 $ Image 16 8 $ VS.fromList $ B.unpack frame) `shouldBe` [red, green, blue, white]
  cChatImageClose scaled

testImageTiffOrientationCApi :: TestParams -> IO ()
testImageTiffOrientationCApi _ =
  forM_ [True, False] $ \littleEndian -> do
    (info, image) <- openDataUri ("data:image/tiff;base64," <> B64.encode (orientedTiff littleEndian 6 $ generateImage pixel 64 32)) 32 64
    info `shouldBe` OIOpened ImageInfo {frameWidth = 32, frameHeight = 64, frameCount = 1, loopCount = 1, hasAlpha = True, frameProfile = CPNone, shownFrames = AllFrames}
    readFrame image 32 64 0 `shouldReturn` (0, B.pack $ concat [rgba $ pixel y (31 - x) | y <- [0 .. 63], x <- [0 .. 31]])
    cChatImageClose image
  where
    pixel :: Int -> Int -> PixelRGB8
    pixel x y = PixelRGB8 (fromIntegral $ x * 4) (fromIntegral $ y * 8) (fromIntegral $ x * y)
    rgba (PixelRGB8 r g b) = [r, g, b, 255]

testImageCameraRawCApi :: TestParams -> IO ()
testImageCameraRawCApi ps = do
  layouts <- forM (zip [1 :: Int ..] cameraRawTiffs) $ \(i, tiff) -> do
    let path = tmpPath ps </> ("raw-" <> show i <> ".tiff")
    path <$ B.writeFile path tiff
  forM_ (cameraRawFiles <> layouts) $ \path -> do
    raw <- B.readFile path
    forM_ [openImageFile path 64 64, openPickedFile path 64 64, openDataUri ("data:image/tiff;base64," <> B64.encode raw) 64 64] $ \open ->
      openedImage open `shouldReturn` OIUnsupported
    (jDecode =<< peekCAString =<< withCString path (\p -> cChatImagePrepare p 1 261120 14000 0)) `shouldReturn` Just (PIError "unsupported image format")
  let path = tmpPath ps </> "grey.tiff"
  B.writeFile path $ greyTiff "" 1 []
  openedImage (openPickedFile path 64 64) `shouldReturn` OIOpened ImageInfo {frameWidth = 1, frameHeight = 1, frameCount = 1, loopCount = 1, hasAlpha = True, frameProfile = CPNone, shownFrames = AllFrames}
  Just (PIResult _ _) <- jDecode =<< peekCAString =<< withCString path (\p -> cChatImagePrepare p 1 261120 14000 0)
  pure ()

testImageBmpHeaderCApi :: TestParams -> IO ()
testImageBmpHeaderCApi _ =
  forM_ bitmaps $ \bmp -> do
    (dib, len) <- cBuffer $ B.drop 14 bmp
    allocaBytes 14 $ \header -> do
      cChatImageBmpHeader dib len header
      B.packCStringLen (castPtr header, 14) `shouldReturn` B.take 14 bmp
  where
    bitmaps =
      [ LB.toStrict $ encodeBitmap $ generateImage quadrant 64 32,
        LB.toStrict $ encodeBitmap $ generateImage (\x y -> PixelRGBA8 (fromIntegral x) (fromIntegral y) 128 (fromIntegral $ x + y)) 37 23,
        LB.toStrict $ encodeBitmap (generateImage (\x y -> fromIntegral $ x * 5 + y * 3) 37 23 :: Image Pixel8)
      ]

testImageEncryptedFileCApi :: TestParams -> IO ()
testImageEncryptedFileCApi ps = do
  g <- C.newRandom
  args@(CFArgs key nonce) <- atomically $ CF.randomArgs g
  CFArgs otherKey _ <- atomically $ CF.randomArgs g
  let path = tmpPath ps </> "encrypted.jpg"
  Right () <- runExceptT . CF.writeFile (CryptoFile path $ Just args) . LB.fromStrict =<< B.readFile "./tests/fixtures/test.jpg"
  cKey <- encodedCString key
  cNonce <- encodedCString nonce
  cOtherKey <- encodedCString otherKey
  let open cKey' cNonce' = openedImage $ withCString path $ \cPath -> openImage $ cChatImageOpenFile cPath cKey' cNonce' 400 400
  open cKey cNonce `shouldReturn` OIOpened ImageInfo {frameWidth = 400, frameHeight = 225, frameCount = 1, loopCount = 1, hasAlpha = False, frameProfile = CPNone, shownFrames = AllFrames}
  open cOtherKey cNonce `shouldReturn` OIRefused
  open cKey nullPtr `shouldReturn` OIRefused
  open nullPtr cNonce `shouldReturn` OIRefused

testImagePixelLimitCApi :: String -> Bool -> ((Int, Int) -> IO ByteString) -> TestParams -> IO ()
testImagePixelLimitCApi format alpha encode ps =
  forM_ [(4320, opened64), (4321, OIRefused)] $ \(h, fromOthers) -> do
    picture <- encode (4320, h)
    let path = tmpPath ps </> ("4320x" <> show h <> "." <> format)
    B.writeFile path picture
    openedImage (openImageFile path 64 64) `shouldReturn` fromOthers
    openedImage (openDataUri ("data:image/" <> BS.pack format <> ";base64," <> B64.encode picture) 64 64) `shouldReturn` fromOthers
    openedImage (openPickedFile path 64 64) `shouldReturn` opened64
  where
    opened64 = OIOpened ImageInfo {frameWidth = 64, frameHeight = 64, frameCount = 1, loopCount = 1, hasAlpha = alpha, frameProfile = CPNone, shownFrames = AllFrames}

testImageLimitsCApi :: TestParams -> IO ()
testImageLimitsCApi ps = do
  let bmp = tmpPath ps </> "4320x4320-rgba.bmp"
  LB.writeFile bmp $ encodeBitmap $ generateImage (\_ _ -> PixelRGBA8 0 0 255 255) 4320 4320
  openedImage (openImageFile bmp 64 64) `shouldReturn` OIRefused
  openedImage (openPickedFile bmp 64 64) `shouldReturn` OIOpened ImageInfo {frameWidth = 64, frameHeight = 64, frameCount = 1, loopCount = 1, hasAlpha = True, frameProfile = CPNone, shownFrames = AllFrames}
  let large = tmpPath ps </> "large.jpg"
  copyFile "./tests/fixtures/test.jpg" large
  withBinaryFile large ReadWriteMode (`hSetFileSize` (128 * 1048576 + 1))
  openedImage (openImageFile large 400 400) `shouldReturn` OIRefused
  openedImage (openPickedFile large 400 400) `shouldReturn` OIOpened ImageInfo {frameWidth = 400, frameHeight = 225, frameCount = 1, loopCount = 1, hasAlpha = False, frameProfile = CPNone, shownFrames = AllFrames}

testImagePipeCApi :: TestParams -> IO ()
testImagePipeCApi _ = do
  jpeg <- B.readFile "./tests/fixtures/test.jpg"
  (Right (), picked) <- piped jpeg $ \path -> openedImage $ openPickedFile path 400 400
  picked `shouldBe` OIOpened ImageInfo {frameWidth = 400, frameHeight = 225, frameCount = 1, loopCount = 1, hasAlpha = False, frameProfile = CPNone, shownFrames = AllFrames}
  (Left _, received) <- piped (jpeg <> B.replicate (129 * 1048576) 0) $ \path -> openedImage $ openImageFile path 400 400
  received `shouldBe` OIRefused
  where
    piped s open = do
      (r, w) <- createPipeFd
      setNonBlockingFD r True
      h <- fdToHandle w
      concurrently (tryIOError (B.hPut h s) <* tryIOError (hClose h)) (open ("/dev/fd/" <> show r) <* c_close r)

testImageFrameArgumentsCApi :: TestParams -> IO ()
testImageFrameArgumentsCApi _ = do
  (_, image) <- openImageFile "./tests/fixtures/webp/lossy.webp" 128 128
  allocaBytes (128 * 128 * 4) $ \pixels -> do
    cChatImageNextFrame image pixels 512 2 `shouldReturn` (-1)
    cChatImageNextFrame image pixels 511 0 `shouldReturn` (-1)
    cChatImageNextFrame image nullPtr 512 0 `shouldReturn` (-1)
    cChatImageNextFrame (castPtrToStablePtr nullPtr) pixels 512 0 `shouldReturn` (-1)
    cChatImageNextFrame image pixels 512 0 `shouldReturn` 0
  cChatImageClose $ castPtrToStablePtr nullPtr
  cChatImageClose image
  (_, animation) <- openImageFile "./tests/fixtures/webp/animated.webp" 160 128
  allocaBytes (160 * 128 * 4) $ \pixels -> do
    cChatImageNextFrame animation pixels 640 2 `shouldReturn` (-1)
    cChatImageNextFrame animation pixels 639 0 `shouldReturn` (-1)
    cChatImageNextFrame animation nullPtr 640 0 `shouldReturn` (-1)
    cChatImageNextFrame animation pixels 640 0 `shouldReturn` 100
  cChatImageClose animation

testImageThreadsCApi :: TestParams -> IO ()
testImageThreadsCApi _ = do
  let pictures = concat $ replicate 4 ["test.jpg", "logo-large-rgba.png", "webp/lossy.webp", "webp/lossless-alpha.webp"]
  frames <- mapM pictureFrame pictures
  forConcurrently pictures pictureFrame `shouldReturn` frames
  where
    pictureFrame file = do
      (OIOpened ImageInfo {frameWidth, frameHeight}, image) <- openImageFile ("./tests/fixtures/" <> file) 400 400
      (0, frame) <- readFrame image frameWidth frameHeight 0
      frame <$ cChatImageClose image

testImageGifAnimationCApi :: TestParams -> IO ()
testImageGifAnimationCApi _ = do
  let gif = gifAnimation (4, 2) (LoopingRepeat 2) [gifFrame (4, 2) delay $ \_ _ -> colour | (colour, delay) <- [(0, 10), (1, 25), (2, 0)]]
  (info, image) <- openDataUri ("data:image/gif;base64," <> B64.encode gif) 64 64
  info `shouldBe` OIOpened ImageInfo {frameWidth = 4, frameHeight = 2, frameCount = 3, loopCount = 3, hasAlpha = True, frameProfile = CPNone, shownFrames = AllFrames}
  replicateM 4 (readFrame image 4 2 0) `shouldReturn` [(100, rgba 0), (250, rgba 1), (0, rgba 2), (100, rgba 0)]
  readFrame image 4 2 1 `shouldReturn` (250, bgra 1)
  cChatImageClose image
  where
    rgba i = let PixelRGB8 r g b = gifColours !! i in B.pack $ concat $ replicate 8 [r, g, b, 255]
    bgra i = let PixelRGB8 r g b = gifColours !! i in B.pack $ concat $ replicate 8 [b, g, r, 255]

testImageGifFrameErrorCApi :: TestParams -> IO ()
testImageGifFrameErrorCApi _ = do
  let gif = gifAnimation (4, 2) (LoopingRepeat 2) [gifFrame (4, 2) 10 $ \_ _ -> colour | colour <- [0, 1, 2]]
      afterLastDescriptor = B.length gif - B.length (fst $ B.breakSubstring (B.reverse "\x2C\0\0\0\0\x04\0\x02\0") $ B.reverse gif)
      damaged = B.take (afterLastDescriptor + 2) gif <> "\x02\xFF\xFF\0;"
  (info, image) <- openDataUri ("data:image/gif;base64," <> B64.encode damaged) 64 64
  info `shouldBe` OIOpened ImageInfo {frameWidth = 4, frameHeight = 2, frameCount = 3, loopCount = 3, hasAlpha = True, frameProfile = CPNone, shownFrames = AllFrames}
  replicateM 6 (readFrame image 4 2 0) `shouldReturn` concat (replicate 2 [(100, rgba 0), (100, rgba 1), (0, rgba 1)])
  cChatImageClose image
  where
    rgba i = let PixelRGB8 r g b = gifColours !! i in B.pack $ concat $ replicate 8 [r, g, b, 255]

testImageWebpAnimationCApi :: TestParams -> IO ()
testImageWebpAnimationCApi _ = do
  (info, image) <- openImageFile "./tests/fixtures/webp/animated.webp" 400 400
  info `shouldBe` OIOpened ImageInfo {frameWidth = 160, frameHeight = 128, frameCount = 2, loopCount = 0, hasAlpha = True, frameProfile = CPNone, shownFrames = AllFrames}
  frames <- replicateM 3 $ readFrame image 160 128 0
  [(duration, alphaAt 0 frame, alphaAt 159 frame) | (duration, frame) <- frames] `shouldBe` [(100, 255, 0), (100, 255, 255), (100, 255, 0)]
  cChatImageClose image
  (scaledInfo, scaled) <- openImageFile "./tests/fixtures/webp/animated.webp" 80 80
  scaledInfo `shouldBe` OIOpened ImageInfo {frameWidth = 80, frameHeight = 64, frameCount = 2, loopCount = 0, hasAlpha = True, frameProfile = CPNone, shownFrames = AllFrames}
  fst <$> readFrame scaled 80 64 1 `shouldReturn` 100
  cChatImageClose scaled
  where
    alphaAt x frame = B.index frame $ x * 4 + 3

testImageAnimationBoundsCApi :: TestParams -> IO ()
testImageAnimationBoundsCApi ps = do
  lossy <- B.readFile "./tests/fixtures/webp/lossy.webp"
  let path = tmpPath ps </> "animation"
      pixelFrames canvas n = gifAnimation canvas LoopingForever $ replicate n $ gifFrame (1, 1) 10 $ \_ _ -> 0
      webp canvas = webpAnimation canvas [((0, 0), (128, 128), lossy), ((0, 0), (128, 128), lossy)]
      fileOf size = B.take size $ pixelFrames (1, 1) 2 <> B.replicate size 0
  forM_
    [ (pixelFrames (1, 1) 2, (2, AllFrames)),
      (pixelFrames (1, 1) 1, (1, AllFrames)),
      (pixelFrames (1, 1) 1000, (1000, AllFrames)),
      (pixelFrames (1, 1) 1001, (1, FirstFrame)),
      (pixelFrames (4096, 900) 2, (2, AllFrames)),
      (pixelFrames (4096, 901) 2, (1, FirstFrame)),
      (pixelFrames (4097, 16) 2, (1, FirstFrame)),
      (pixelFrames (16, 4097) 2, (1, FirstFrame)),
      (pixelFrames (1920, 1920) 2, (2, AllFrames)),
      (pixelFrames (1921, 1920) 2, (1, FirstFrame)),
      (webp (4096, 128), (2, AllFrames)),
      (webp (4097, 128), (1, FirstFrame)),
      (webp (1920, 1920), (2, AllFrames)),
      (webp (1921, 1920), (1, FirstFrame)),
      (fileOf $ 32 * 1048576, (2, AllFrames)),
      (fileOf $ 32 * 1048576 + 1, (1, FirstFrame))
    ]
    $ \(picture, expected@(frames, _)) -> do
      B.writeFile path picture
      forM_ [openImageFile, openPickedFile] $ \open -> do
        (OIOpened ImageInfo {frameWidth, frameHeight, frameCount, shownFrames}, image) <- open path 64 64
        (frameCount, shownFrames) `shouldBe` expected
        fst <$> readFrame image frameWidth frameHeight 0 `shouldReturn` if frames > 1 then 100 else 0
        cChatImageClose image
  B.writeFile path $ pixelFrames (4320, 4321) 2
  openedImage (openImageFile path 64 64) `shouldReturn` OIRefused
  openedImage (openPickedFile path 64 64) `shouldReturn` OIOpened ImageInfo {frameWidth = 64, frameHeight = 64, frameCount = 1, loopCount = 1, hasAlpha = True, frameProfile = CPNone, shownFrames = FirstFrameBeyondReceivedLimits}
  B.writeFile path $ pixelFrames (1, 1) 2
  withBinaryFile path ReadWriteMode (`hSetFileSize` (128 * 1048576 + 1))
  openedImage (openImageFile path 64 64) `shouldReturn` OIRefused
  openedImage (openPickedFile path 64 64) `shouldReturn` OIOpened ImageInfo {frameWidth = 1, frameHeight = 1, frameCount = 1, loopCount = 1, hasAlpha = True, frameProfile = CPNone, shownFrames = FirstFrameBeyondReceivedLimits}

testImageFullSizeCApi :: TestParams -> IO ()
testImageFullSizeCApi ps = do
  let photo = generateImage (\x y -> PixelRGB8 (shade x y 0 $ x `div` 20) (shade x y 1 $ y `div` 20) (shade x y 2 $ (x + y) `div` 40)) 4320 4320
      shade x y c level = fromIntegral $ level + (((y * 4320 + x) * 3 + c) * 2654435761) `shiftR` 27 .&. 31
      gradient = generateImage (\x y -> PixelRGB8 (fromIntegral $ x `div` 17) (fromIntegral $ y `div` 17) 128) 4320 4320
      noise = (gifFrame (4320, 4320) 0 $ \x y -> fromIntegral $ (x * 1103515245 + y * 12345 + x * y * 2654435761) `shiftR` 11) {gfPalette = Just palette}
      palette = generateImage (\i _ -> PixelRGB8 (fromIntegral i) (fromIntegral $ i * 7) (fromIntegral $ i * 13)) 256 1
  Right resized <- prepareOne pickedImageLimits False (PreparedBytes (Just IFJpeg) 261120) $ LB.toStrict $ encodePng gradient
  forM_
    [ ("photo.jpg", baselineJpeg photo, False),
      ("resized.jpg", LB.toStrict resized, False),
      ("noise.gif", gifAnimation (4320, 4320) LoopingNever [noise], True)
    ]
    $ \(file, picture, alpha) -> do
      let path = tmpPath ps </> file
      B.writeFile path picture
      (info, image) <- openImageFile path 4320 4320
      info `shouldBe` OIOpened ImageInfo {frameWidth = 4320, frameHeight = 4320, frameCount = 1, loopCount = 1, hasAlpha = alpha, frameProfile = CPNone, shownFrames = AllFrames}
      frame@(0, _) <- readFrame image 4320 4320 0
      cChatImageClose image
      (_, picked) <- openPickedFile path 4320 4320
      readFrame picked 4320 4320 0 `shouldReturn` frame
      cChatImageClose picked

testImageColourProfileCApi :: TestParams -> IO ()
testImageColourProfileCApi _ = do
  jpeg <- encodeRGB 90 Nothing $ generateImage (\x y -> PixelRGB8 (fromIntegral x) (fromIntegral y) 128) 16 16
  logo <- B.readFile "./tests/fixtures/logo-large-rgba.png"
  animated <- B.readFile "./tests/fixtures/webp/animated.webp"
  let otherProfile = iccProfile "RGB " $ 33759 + 3 : drop 1 p3Primaries
      p3Animation = webpContainer [webpVp8x 0x32 (160, 128), webpChunk "ICCP" p3Profile, B.drop 30 animated]
  forM_
    [ ("data:image/jpg;base64," <> B64.encode (withIccProfile [iccChunk 1 1 p3Profile] jpeg), 1, CPDisplayP3),
      ("data:image/jpg;base64," <> B64.encode (withIccProfile [iccChunk 1 1 otherProfile] jpeg), 1, CPNone),
      ("data:image/png;base64," <> B64.encode (pngWithIccProfile p3Profile logo), 1, CPDisplayP3),
      ("data:image/png;base64," <> B64.encode logo, 1, CPNone),
      ("data:image/webp;base64," <> B64.encode p3Animation, 2, CPDisplayP3),
      ("data:image/webp;base64," <> B64.encode animated, 2, CPNone)
    ]
    $ \(uri, frames, profile) -> do
      (OIOpened ImageInfo {frameCount, frameProfile}, image) <- openDataUri uri 400 400
      (frameCount, frameProfile) `shouldBe` (frames, profile)
      cChatImageClose image

testImageColourConversionCApi :: TestParams -> IO ()
testImageColourConversionCApi _ = do
  let png = LB.toStrict $ encodePng $ generateImage (\_ _ -> PixelRGB8 128 128 128) 16 16
  forM_ [(srgbPrimaries, CPNone), (p3Primaries, CPDisplayP3)] $ \(primaries, profile) -> do
    (OIOpened ImageInfo {frameProfile}, image) <- openDataUri ("data:image/png;base64," <> B64.encode (pngWithIccProfile (linearProfile primaries) png)) 16 16
    frameProfile `shouldBe` profile
    (0, frame) <- readFrame image 16 16 0
    [r, g, b, 255] <- pure $ B.unpack $ B.take 4 frame
    all linear128AsSrgb [r, g, b] `shouldBe` True
    cChatImageClose image

testImageAdobeCmykCApi :: TestParams -> IO ()
testImageAdobeCmykCApi _ = do
  (info, image) <- openDataUri ("data:image/jpg;base64," <> B64.encode (adobeCmykJpeg $ generateImage quadrant 64 32)) 64 32
  info `shouldBe` OIOpened ImageInfo {frameWidth = 64, frameHeight = 32, frameCount = 1, loopCount = 1, hasAlpha = False, frameProfile = CPNone, shownFrames = AllFrames}
  (0, frame) <- readFrame image 64 32 0
  quadrants (ImageRGBA8 $ Image 64 32 $ VS.fromList $ B.unpack frame) `shouldBe` [red, green, blue, white]
  cChatImageClose image

testImageFixturesCApi :: TestParams -> IO ()
testImageFixturesCApi _ = do
  avif <- B.readFile avifFixture
  webp <- B.readFile "./tests/fixtures/webp/lossy.webp"
  fileOpens <- forM files $ \file -> (JK.fromString file J..=) <$> recordOpens (\w h info -> withCString (fixture file) $ \path -> cChatImageOpenFile path nullPtr nullPtr w h info)
  pickedOpens <- forM files $ \file -> (JK.fromString file J..=) <$> recordOpens (\w h info -> withCString (fixture file) $ \path -> cChatImageOpenPickedFile path w h info)
  uriOpens <- forM (uris avif webp) $ \uri -> (JK.fromString (BS.unpack uri) J..=) <$> recordOpens (\w h info -> B.useAsCString uri $ \cUri -> cChatImageOpenDataUri cUri w h info)
  writeFixture "api/images/open-frames" $ J.object ["chat_image_open_file" J..= J.object fileOpens, "chat_image_open_picked_file" J..= J.object pickedOpens, "chat_image_open_data_uri" J..= J.object uriOpens]
  where
    files = ["test.jpg", "test.bmp", "test.tiff", "tiff/deflate.tiff", "logo-large-rgba.png", "webp/lossless-alpha.webp", "webp/animated.webp", "webp/animated-4097x128.webp", "gif/animated-4320x4321.gif", "raw/blackmagic.dng", "test.pdf", "missing.jpg"]
    fixture = ("./tests/fixtures/" <>)
    uris avif webp =
      [ "data:image/gif;base64," <> B64.encode (gifAnimation (4, 2) (LoopingRepeat 2) [gifFrame (4, 2) delay $ \_ _ -> colour | (colour, delay) <- [(0, 10), (1, 25), (2, 0)]]),
        "data:image/jpg;base64," <> B64.encode rotated,
        "data:image/jpg;base64," <> B.take 100 (B64.encode rotated),
        "data:image/png;base64," <> B64.encode (LB.toStrict $ encodePng small),
        "data:image/webp;base64," <> B64.encode webp,
        "data:image/bmp;base64," <> B64.encode (LB.toStrict $ encodeBitmap $ generateImage (\_ _ -> PixelRGB8 0 0 0) 16 16),
        "data:image/tiff;base64," <> B64.encode (LB.toStrict $ encodeTiff small),
        "data:image/avif;base64," <> B64.encode avif
      ]
    rotated = jpegWithExif False 8 6 $ baselineJpeg $ generateImage quadrant 64 32
    small = generateImage (\x y -> quadrant (x * 4) (y * 4)) 16 8
    recordOpens open = J.object <$> forM [(16, 16), (1024, 1024), (4320, 4320)] (\(w, h) -> (JK.fromString (show w <> "x" <> show h) J..=) <$> recordOpen (open w h))
    recordOpen open = allocaBytes 28 $ \info -> do
      image <- open $ castPtr info
      fields <- peekArray 7 info :: IO [Int32]
      frames <- case fields of
        w : h : count : _ | castStablePtrToPtr image /= nullPtr -> recordFrames image (fromIntegral w) (fromIntegral h) (fromIntegral count)
        _ -> pure []
      cChatImageClose image
      pure $ J.object ["info" J..= fields, "frames" J..= frames]
    recordFrames image w h count
      | w * h > 16 * 16 = map (\(duration, _) -> J.object ["duration" J..= durationMs duration]) <$> frames 0
      | otherwise = do
          rgba <- frames 0
          bgra <- frames 1
          pure $ zipWith (\(duration, p) (_, p') -> J.object ["duration" J..= durationMs duration, "rgba" J..= base64 p, "bgra" J..= base64 p']) rgba bgra
      where
        frames = replicateM count . readFrame image w h
        durationMs = fromIntegral :: CInt -> Int
        base64 = BS.unpack . B64.encode

openImage :: (Ptr OpenedImage -> IO (StablePtr DisplayImage)) -> IO (OpenedImage, StablePtr DisplayImage)
openImage open = alloca $ \info -> do
  image <- open info
  opened <- peek info
  pure (opened, image)

openImageFile :: FilePath -> CInt -> CInt -> IO (OpenedImage, StablePtr DisplayImage)
openImageFile path w h = withCString path $ \cPath -> openImage $ cChatImageOpenFile cPath nullPtr nullPtr w h

openPickedFile :: FilePath -> CInt -> CInt -> IO (OpenedImage, StablePtr DisplayImage)
openPickedFile path w h = withCString path $ \cPath -> openImage $ cChatImageOpenPickedFile cPath w h

openDataUri :: ByteString -> CInt -> CInt -> IO (OpenedImage, StablePtr DisplayImage)
openDataUri uri w h = B.useAsCString uri $ \cUri -> openImage $ cChatImageOpenDataUri cUri w h

openedImage :: IO (OpenedImage, StablePtr DisplayImage) -> IO OpenedImage
openedImage open = do
  (info, image) <- open
  info <$ cChatImageClose image

readFrame :: StablePtr DisplayImage -> Int -> Int -> CInt -> IO (CInt, ByteString)
readFrame image w h = readPaddedFrame image w h 0

readPaddedFrame :: StablePtr DisplayImage -> Int -> Int -> Int -> CInt -> IO (CInt, ByteString)
readPaddedFrame image w h padding format = allocaBytes size $ \pixels -> do
  fillBytes pixels 238 size
  duration <- cChatImageNextFrame image pixels (fromIntegral rowBytes) format
  (,) duration <$> B.packCStringLen (castPtr pixels, size)
  where
    rowBytes = w * 4 + padding
    size = rowBytes * h

swapRedBlue :: ByteString -> ByteString
swapRedBlue rgba = B.pack $ concat [[at (i + 2), at (i + 1), at i, at (i + 3)] | i <- [0, 4 .. B.length rgba - 4]]
  where
    at = B.index rgba

greyImage :: (Int, Int) -> Image Pixel8
greyImage (w, h) = generateImage (\_ _ -> 128) w h

webpWithSides :: Int -> Int -> ByteString -> ByteString
webpWithSides w h webp = B.take 21 webp <> littleEndianInt 4 (w - 1 + (h - 1) * 16384 + 2 ^ (28 :: Int)) <> B.drop 25 webp

cBuffer :: ByteString -> IO (Ptr Word8, CInt)
cBuffer s = do
  ptr <- mallocBytes $ B.length s
  putByteString ptr s
  pure (ptr, fromIntegral $ B.length s)

-- Decode an FFI `BadgeResult` envelope, returning the result or failing on error.
ffiResult :: FromJSON r => String -> IO r
ffiResult s = case J.eitherDecode (LB.pack s) of
  Right (BadgeResult r) -> pure r
  Right (BadgeError e) -> error $ "badge FFI error: " <> show e
  Left e -> error $ "badge FFI decode failed: " <> e <> " in " <> s

jDecode :: FromJSON a => String -> IO (Maybe a)
jDecode = pure . J.decode . LB.pack

encodedCString :: StrEncoding a => a -> IO CString
encodedCString = newCAString . BS.unpack . strEncode
