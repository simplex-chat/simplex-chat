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
import qualified Codec.Compression.Zlib as Z
import Codec.Picture (Image, Pixel8, PixelRGB8 (..), PixelRGBA8 (..), encodeBitmap, encodeGifImage, encodePng, generateImage)
import Codec.Picture.JPEGTurbo (JpegHeader (..), encodeRGB, readJpegHeader)
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Monad (forM_, when)
import Control.Monad.Except
import Control.Monad.Reader (runReaderT)
import Data.Aeson (FromJSON)
import qualified Data.Aeson as J
import qualified Data.Aeson.Key as JK
import qualified Data.Aeson.TH as JQ
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Char8 as BS
import Data.ByteString.Internal (create)
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.List (isPrefixOf)
import qualified Data.List.NonEmpty as L
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Data.Time.Clock (getCurrentTime)
import Data.Word (Word8, Word32)
import Database.SQLite.Simple (Only (..))
import qualified Database.SQLite.Simple as SQL
import Foreign.C
import Foreign.Marshal.Alloc (alloca, allocaBytes, mallocBytes)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr
import Foreign.StablePtr
import Foreign.Storable (peek)
import GHC.IO.Encoding (setLocaleEncoding, setFileSystemEncoding, setForeignEncoding)
import qualified GHC.IO.FD as FD
import GHC.IO.Handle.FD (fdToHandle)
import ImageTests (blankPng, pngShortImageData, pngSideAbove16384, pngWithSides)
import JSONFixtures
import MediaSandboxTests (be, bytesReader, jpegOfSize, jpegWithExif, jpegWithIcc, le, readerInput, tiffWith, webpWithCanvas)
import Simplex.Chat
import Simplex.Chat.Badges (BadgeInfo (..), BadgeRequest (..), BadgeType (..), generateMasterKey, verifyCredential)
import Simplex.Chat.Controller (ChatCommand (APIAcceptConditions, APIGetServerOperators, APIGetUserServers), ChatConfig (..), ChatController (..), ChatDatabase (..), ChatResponse (CRServerOperatorConditions, CRUserServers), PresetServers (..))
import Simplex.Chat.Library.Commands (execChatCommand')
import Simplex.Chat.Picture (Input (..), PrepareOutput (..), framesSize, maxDecodeMemoryMB, open, othersLimits, pickedLimits, prepareOne)
import Simplex.Chat.Mobile hiding (error)
import Simplex.Chat.Mobile.Badges hiding (error)
import Simplex.Chat.Mobile.File
import Simplex.Chat.Mobile.Shared
import Simplex.Chat.Mobile.WebRTC
import Simplex.Chat.Operators (PresetOperator (..), ServerOperator' (..), ServerOperatorConditions (..), UsageConditions (..))
import Simplex.Chat.Options.DB
import Simplex.Chat.Store
import Simplex.Chat.Store.Profiles
import Simplex.Chat.Types (AgentUserId (..), Profile (..))
import Simplex.Messaging.Agent.Client (AgentClient (AgentClient, agentEnv))
import Simplex.Messaging.Agent.Env.SQLite (AgentConfig (..), Env (..))
import Simplex.Messaging.Agent.Protocol (AgentErrorType (..))
import Simplex.Messaging.Agent.Store.Entity (DBEntityId' (..))
import Simplex.Messaging.Agent.Store.Interface (DBOpts (..), closeDBStore, createDBStore)
import Simplex.Messaging.Agent.Store.Migrations.App (appMigrations)
import Simplex.Messaging.Agent.Store.Shared (Migration (..), MigrationConfig (..), MigrationConfirmation (..))
import qualified Simplex.Messaging.Agent.Store.SQLite.DB as DB
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.File (CryptoFile(..), CryptoFileArgs (..))
import qualified Simplex.Messaging.Crypto.File as CF
import Simplex.Messaging.Encoding.String
import Simplex.Messaging.Parsers (dropPrefix, sumTypeJSON)
import System.Directory (canonicalizePath, copyFile, doesFileExist, getSymbolicLinkTarget, listDirectory)
import System.FilePath ((</>))
import System.IO (IOMode (..), hClose, hSetFileSize, utf8, withBinaryFile)
import System.IO.Error (tryIOError)
import System.Info (os)
import System.Posix.Internals (c_open, fdStat, o_RDONLY, withFilePath)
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
    it "previews recorded for the apps" testPreviewsFixture
    it "should set queue size via C API" testChatMigrateInitQueueCApi
    it "should refuse pending migrations without applying them via C API" testChatMigrateInitRefuseCApi
    it "should close the chat database when agent migrations are refused via C API" testChatMigrateInitRefuseAgentCApi
    it "should close the databases when chat initialization throws" testChatMigrateInitException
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
      it "should prepare a preview from a file descriptor and close it via C API" testPrepareImageFdCApi
      it "should refuse malformed PNG via C API" testResizeMalformedPngCApi
      it "should prepare a picture and its preview in one call via C API" testPrepareImageCApi
      it "should prepare only a preview, cropped to a square, via C API" testPreparePreviewCApi
      it "should prepare a picture of the share extension within 2000 pixels and a picked one within 4320 via C API" testPrepareImageBoxesCApi
      it "should prepare animations, report HEIC and camera RAW as unsupported, and refuse other formats and too large pictures via C API" testPrepareImageStatusesCApi
      it "should refuse pictures from others above their pixel limit in every format via C API" testOthersPixelLimitCApi
      it "should open pictures and write their frames via C API" testImageOpenCApi
      it "should open animations by their bounds and limits via C API" testImageOpenAnimationsCApi
      it "should return -2 for a frame whose input read failed via C API" testImageTransientFrameCApi
      it "should refuse the frame of a preview from others needing more than 40 MiB, and show the same picture from a file, via C API" testPreviewMemoryCApi
      it "should read only the header of a picture opened in a box of 0 x 0, of a preview or a Markdown picture within the preview limits, refusing one over 64 KiB unread, and of another data URI from others, such as a theme's picture, within others' limits, via C API" testImageHeaderCApi
      it "should read the header of a file opened in a box of 0 x 0 only from its first 16 KB, plain and encrypted, via C API" testImageHeaderPrefixCApi
      it "should prepare a DIB as its BMP file via C API" testPrepareDibCApi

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

testPreviewsFixture :: TestParams -> IO ()
testPreviewsFixture ps = do
  Right db <- createChatDatabase dbOpts (MigrationConfig MCYesUp Nothing)
  Right cc <- newChatController db Nothing cfg (mobileChatOpts dbOpts $ fromIntegral mobileQueueSize) False
  let succeeds cmd = chatSendCmd cc cmd >>= (`shouldSatisfy` ("{\"result\":" `LB.isPrefixOf`))
  succeeds "/_create user {\"profile\": {\"displayName\": \"citester\", \"fullName\": \"\"}, \"pastTimestamp\": false, \"userChatRelay\": false}"
  succeeds "/_start main=on snd_files=on media_sizes=on"
  Right (CRServerOperatorConditions ServerOperatorConditions {serverOperators, currentConditions = UsageConditions {conditionsId}}) <-
    execChatCommand' APIGetServerOperators 0 `runReaderT` cc
  Right CRServerOperatorConditions {} <-
    execChatCommand' (APIAcceptConditions conditionsId $ L.fromList [opId | ServerOperator {operatorId = DBEntityId opId, enabled = True} <- serverOperators]) 0 `runReaderT` cc
  Right (CRUserServers _ userServers) <- execChatCommand' (APIGetUserServers 1) 0 `runReaderT` cc
  let userServersJSON = LB.unpack $ J.encode userServers
  responses <- fixtureResponses cc FixtureRequests {frMarkdown = "hello" : chainAddressTexts, frUris = [], frCommands = startCommands <> previewCommands <> ["/_validate_servers 1 " <> userServersJSON]}
  servers <- mapM (\s -> (JK.fromString s J..=) <$> (either fail pure (J.eitherDecode $ chatParseServer $ BS.pack s) :: IO J.Value)) serverAddresses
  validNames <- mapM (\n -> (JK.fromString n J..=) <$> (peekCString =<< cChatValidName =<< newCString n)) [""]
  jsonLengths <- mapM (\s -> (JK.fromString s J..=) . (fromIntegral :: CInt -> Int) <$> (cChatJsonLength =<< newCString s)) [""]
  writeApiFixture "previews" [(userServersJSON, "USER_SERVERS"), ("ci-iphone", "DEVICE_NAME")] $
    responses <> ["servers" J..= J.object servers, "names" J..= J.object validNames, "jsonLengths" J..= J.object jsonLengths]
  where
    dbOpts = ChatDbOpts (tmpPath ps </> "1") "" DB.TQOff True
    ChatConfig {presetServers = presets@PresetServers {operators}} = defaultMobileConfig
    cfg = defaultMobileConfig {presetServers = presets {operators = L.map (\op -> op {useSMP = 0, useXFTP = 0}) operators}}
    startCommands = ["/_operators", "/users", "/_show_address 1", "/_ttl 1", "/_get chats 1 pcc=on", "/_get tags 1", "/_badge state 1", "/_ntf get "]
    previewCommands =
      [ "/_servers 1",
        "/_members #1",
        "/_info @1",
        "/_get code @1",
        "/_get chat @1 before=9 count=100",
        "/set device name ci-iphone",
        "/list remote ctrls",
        "/_get link #1",
        "/_create link #1 member",
        "/_info #1 1",
        "/get subs total 1"
      ]
    serverAddresses = ["", "smp://abcd@smp8.simplex.im", "xftp://abcd@xftp8.simplex.im", "smp://abcd@smp9.simplex.im"]
    chainAddressTexts =
      [ "Donations: " <> btcAddr <> ". Cheers",
        "Suggested donation: bitcoin:" <> btcAddr <> "?amount=0.001&label=SimpleX Thank you!",
        "For the coffee: " <> lnInvoice <> " thanks!",
        "If you want to support the project: [Donate](monero:" <> xmrAddr <> "). Cheers",
        "Or this exact amount: monero:" <> xmrAddr <> "?tx_amount=0.25&recipient_name=SimpleX",
        "Cheaper on Arbitrum: ethereum:" <> ethAddr <> "@42161?value=1e16",
        "Stablecoins: ethereum:0xc2132D05D31c914a87C6611C10748AEb04B58e8F@137/transfer?address=" <> ethAddr <> "&uint256=10000000",
        "Other networks: t1fwjQW5gpFhDqXNhxqDWyF9j9WeKvVS5Jg, ltc1q2gy6f02nn6vvcxs0pnu29tpnpyz0qf66snwfdv, D99pV4n9TrPxBPCkQGx4w4SMSa6QjRBxPf, qq6c8vfvxqrk6rhdysgvkhqc24sggkfsx5nqvdlqcg, solana:7JCf5m3TiHmYKZVr6jCu1KeZVtb9Y1jRMQDU69p5ARnu",
        "On Ethereum: " <> ethAddr,
        "Other chain: ethereum:" <> ethAddr <> "@100?value=1e16",
        "Unknown tokens: ethereum:0x1111111111111111111111111111111111111111@137/transfer?address=" <> ethAddr <> "&uint256=10000000, ethereum:0xdAC17F958D2ee523a2206206994597C13D831ec7@99999/transfer?address=" <> ethAddr <> "&uint256=10000000",
        "[Dinner](ethereum:0xc2132D05D31c914a87C6611C10748AEb04B58e8F@137/transfer?address=" <> ethAddr <> "&uint256=10000000)",
        "donate " <> btcAddr,
        "thanks, or ltc1q2gy6f02nn6vvcxs0pnu29tpnpyz0qf66snwfdv"
      ]
    btcAddr = "bc1q2gy6f02nn6vvcxs0pnu29tpnpyz0qf66505d4u"
    ethAddr = "0xD7047Fe3Eecb2f2FF78d839dD927Be27Bc12c86a"
    xmrAddr = "8A3ZWAXrrQddvnT1fPrtbK86ZAoM4nai3Gjg1LEow3JWcryJtovMnHYZnxTJpCLmAbfWbnPMeTzPmMBjAhyd4xoM89hYq1c"
    lnInvoice = "lnbc2500u1pvjluezsp5zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zygspp5qqqsyqcyq5rqwzqfqqqsyqcyq5rqwzqfqqqsyqcyq5rqwzqfqypqdq5xysxxatsyp3k7enxv4jsxqzpu9qrsgquk0rl77nj30yxdy8j9vdx85fkpmdla2087ne0xh8nhedh8w27kyke0lp53ut353s06fv3qfegext0eh0ymjpf39tuven09sam30g4vgpfna3rh"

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

testChatMigrateInitRefuseCApi :: TestParams -> IO ()
testChatMigrateInitRefuseCApi ps = do
  recordRefusal "upgrade" (init migrations) (length migrations - 1)
  recordRefusal "downgrade" (migrations <> [newer $ Just "DROP TABLE newer;"]) (length migrations + 1)
  recordRefusal "incompatible" (migrations <> [newer Nothing]) (length migrations + 1)
  where
    newer = Migration "99991231_newer" "CREATE TABLE newer (newer_id INTEGER PRIMARY KEY) STRICT;"
    recordRefusal fixture dbMigrations applied = do
      let dbPrefix = tmpPath ps </> fixture
          chatDb = dbPrefix <> chatSuffix
      Right st <- createDBStore (DBOpts chatDb chatDBFunctions "" False True DB.TQOff) dbMigrations (MigrationConfig MCError Nothing)
      closeDBStore st
      cPath <- newCString dbPrefix
      cKey <- newCString ""
      cConfirm <- newCString "error"
      r <- alloca $ \ctrlPtr -> peekCAString =<< cChatMigrateInitKey cPath cKey 1 cConfirm 1 ctrlPtr
      json <- either fail pure $ J.eitherDecode (LB.pack r)
      writeFixture ("api/migrations/" <> fixture) $ stableJSON json
      SQL.withConnection chatDb (`SQL.query_` "SELECT count(1) FROM migrations") `shouldReturn` [Only applied]
      doesFileExist (dbPrefix <> agentSuffix) `shouldReturn` False

testChatMigrateInitRefuseAgentCApi :: TestParams -> IO ()
testChatMigrateInitRefuseAgentCApi ps = do
  let dbPrefix = tmpPath ps </> "1"
      chatDb = dbPrefix <> chatSuffix
      agentDb = dbPrefix <> agentSuffix
  Right chatSt <- createDBStore (DBOpts chatDb chatDBFunctions "" False True DB.TQOff) migrations (MigrationConfig MCError Nothing)
  when (os == "linux") $ openedFiles chatDb >>= (`shouldSatisfy` (> 0))
  closeDBStore chatSt
  Right agentSt <- createDBStore (DBOpts agentDb [] "" False True DB.TQOff) (init appMigrations) (MigrationConfig MCError Nothing)
  closeDBStore agentSt
  cPath <- newCString dbPrefix
  cKey <- newCString ""
  cConfirm <- newCString "error"
  r <- alloca $ \ctrlPtr -> peekCAString =<< cChatMigrateInitKey cPath cKey 1 cConfirm 1 ctrlPtr
  r `shouldContain` "\"errorMigration\""
  r `shouldContain` agentDb
  when (os == "linux") $ openedFiles chatDb `shouldReturn` 0

testChatMigrateInitException :: TestParams -> IO ()
testChatMigrateInitException ps = do
  let dbPrefix = tmpPath ps </> "1"
      chatDb = dbPrefix <> chatSuffix
  Right chatSt <- createDBStore (DBOpts chatDb chatDBFunctions "" False True DB.TQOff) migrations (MigrationConfig MCError Nothing)
  withTransaction chatSt (`DB.execute_` "DROP TABLE users")
  closeDBStore chatSt
  Left e <- chatMigrateInitKey (ChatDbOpts dbPrefix "" DB.TQOff True) False "error" True mobileQueueSize
  case e of
    DBMAgentError INTERNAL {} -> pure ()
    _ -> expectationFailure $ show e
  when (os == "linux") $ mapM openedFiles [chatDb, dbPrefix <> agentSuffix] `shouldReturn` [0, 0]

openedFiles :: FilePath -> IO Int
openedFiles f = do
  path <- canonicalizePath f
  fds <- listDirectory "/proc/self/fd"
  length . filter (== Right path) <$> mapM (tryIOError . getSymbolicLinkTarget . ("/proc/self/fd" </>)) fds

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

instance FromJSON PreparedPicture where
  parseJSON = $(JQ.mkParseJSON (sumTypeJSON $ dropPrefix "PP") ''PreparedPicture)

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
  "https://example.com/page?name=abc" `sanitizedAs` Nothing
  "https://example.com/page?name=abc&ref=123" `sanitizedAs` Just "https://example.com/page?name=abc"
  "https://example.com/page?ref=123#section" `sanitizedAs` Just "https://example.com/page#section"
  "https://user:pass@example.com:8080/page?ref=123" `sanitizedAs` Just "https://user:pass@example.com:8080/page"
  "https://user%40name@example.com/page?ref=123" `sanitizedAs` Just "https://user%40name@example.com/page"
  "https://ex%61mple.com/page?ref=123" `sanitizedAs` Just "https://ex%61mple.com/page"
  "https://[::ffff:1.2.3.4]/page?ref=123" `sanitizedAs` Just "https://[::ffff:1.2.3.4]/page"
  "https://example.com/a%2Fb?ref=123" `sanitizedAs` Just "https://example.com/a%2Fb"
  where
    s `sanitizedAs` res = mapM_ (\safe -> parsedSanitized (chatParseUri safe s) `shouldBe` Just res) [False, True]
    parsedSanitized r = case J.decode r of
      Just ParsedUri {uriInfo = Just UriInfo {sanitized}} -> Just sanitized
      _ -> Nothing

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

testPrepareImageFdCApi :: TestParams -> IO ()
testPrepareImageFdCApi ps = do
  jpeg <- openFd "./tests/fixtures/test.jpg"
  jpegFile <- fdStat jpeg
  PPPrepared Nothing uri <- preparedFd jpeg
  T.unpack uri `shouldStartWith` "data:image/jpg;base64,"
  T.length uri `shouldSatisfy` (<= 14000)
  isOpen jpeg jpegFile `shouldReturn` False
  piped <- pipeFd =<< B.readFile "./tests/fixtures/test.jpg"
  pipedFile <- fdStat piped
  PPPrepared Nothing pipedUri <- preparedFd piped
  T.unpack pipedUri `shouldStartWith` "data:image/jpg;base64,"
  isOpen piped pipedFile `shouldReturn` False
  pdf <- openFd "./tests/fixtures/test.pdf"
  pdfFile <- fdStat pdf
  preparedFd pdf `shouldReturn` PPUnknownFormat
  isOpen pdf pdfFile `shouldReturn` False
  dir <- withFilePath "./tests/fixtures" $ \path -> c_open path o_RDONLY 0
  dirFile <- fdStat dir
  preparedFd dir >>= (`shouldSatisfy` notPrepared)
  isOpen dir dirFile `shouldReturn` False
  preparedFd 1000000 >>= (`shouldSatisfy` notPrepared)
  preparedFd (-1) >>= (`shouldSatisfy` notPrepared)
  oversized <- openFd =<< oversizedJpegFile ps
  oversizedFile <- fdStat oversized
  preparedFd oversized `shouldReturn` PPTooLarge
  isOpen oversized oversizedFile `shouldReturn` False
  where
    openFd path = FD.fdFD . fst <$> FD.openFile path ReadMode False
    isOpen fd file = either (const False) (== file) <$> tryIOError (fdStat fd)
    preparedFd fd = do
      json <- peekCAString =<< withCString (prepareOptions True False Nothing 14000 Nothing) (cChatPrepareImage nullPtr fd)
      either fail pure $ J.eitherDecode $ LB.pack json
    notPrepared PPPrepared {} = False
    notPrepared _ = True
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

testPrepareImageCApi :: TestParams -> IO ()
testPrepareImageCApi _ = do
  (ptr, len) <- cBuffer =<< B.readFile "./tests/fixtures/test.jpg"
  picture <- peekCAString =<< cChatResizeImage ptr len 261120 (-1)
  preview <- peekCAString =<< cChatResizeImageUri ptr len 14000
  let prepared = PPPrepared {picture = Just $ T.pack picture, preview = T.pack preview}
  prepareImageC (Just "./tests/fixtures/test.jpg") True Nothing `shouldReturn` prepared
  jpeg <- FD.fdFD . fst <$> FD.openFile "./tests/fixtures/test.jpg" ReadMode False
  json <- peekCAString =<< withCString (prepareOptions True False (Just 261120) 14000 Nothing) (cChatPrepareImage nullPtr jpeg)
  J.eitherDecode (LB.pack json) `shouldBe` Right prepared
  PPRefused refusal <- preparedC (Just "./tests/fixtures/test.jpg") "{\"picked\":true}"
  refusal `shouldSatisfy` ("invalid options: " `isPrefixOf`)

testPreparePreviewCApi :: TestParams -> IO ()
testPreparePreviewCApi _ = do
  jpeg <- B.readFile "./tests/fixtures/test.jpg"
  forM_ [(False, 14000), (True, 12500)] $ \(square, previewMaxSize) -> do
    Right preview <- prepareOne pickedLimits (InputBytes jpeg) square (PrepareDataUri previewMaxSize)
    preparedC (Just "./tests/fixtures/test.jpg") (prepareOptions True square Nothing previewMaxSize Nothing) `shouldReturn` PPPrepared {picture = Nothing, preview = decodeLatin1 preview}

testPrepareImageBoxesCApi :: TestParams -> IO ()
testPrepareImageBoxesCApi ps = do
  path <- writeTmp ps "wide.jpg" =<< encodeRGB 90 Nothing (generateImage (\_ _ -> PixelRGB8 128 128 128) 4400 1100)
  forM_ [(Just 512, (2000, 500)), (Nothing, (2200, 550))] $ \(shareMemoryMB, size) -> do
    PPPrepared (Just picture) _ <- prepareImageC (Just path) True shareMemoryMB
    Right JpegHeader {jpegWidth, jpegHeight} <- readJpegHeader =<< either fail pure (B64.decode $ encodeUtf8 picture)
    (shareMemoryMB, (jpegWidth, jpegHeight)) `shouldBe` (shareMemoryMB, size)

testPrepareImageStatusesCApi :: TestParams -> IO ()
testPrepareImageStatusesCApi ps = do
  PPAnimation preview <- prepareImageC (Just "./tests/fixtures/gif/animated.gif") True Nothing
  preview `shouldSatisfy` ("data:image/" `T.isPrefixOf`)
  PPAnimation _ <- prepareImageC (Just "./tests/fixtures/gif/animated-1921x1920.gif") False Nothing
  PPAnimationBeyondOthers _ <- prepareImageC (Just "./tests/fixtures/gif/animated-4320x4321.gif") True Nothing
  prepareImageC (Just "./tests/fixtures/gif/animated-4320x4321.gif") False Nothing `shouldReturn` PPTooLarge
  wide <- writeTmp ps "wide.webp" . webpWithCanvas (4320, 4320) =<< B.readFile "./tests/fixtures/webp/animated.webp"
  PPAnimationBeyondOthers _ <- prepareImageC (Just wide) True Nothing
  forM_ unsupported $ \(name, bytes) -> do
    path <- writeTmp ps name bytes
    r <- prepareImageC (Just path) True Nothing
    (name, r) `shouldBe` (name, PPUnsupported)
  forM_ unknownFormat $ \(name, bytes) -> do
    path <- writeTmp ps name bytes
    r <- prepareImageC (Just path) True Nothing
    (name, r) `shouldBe` (name, PPUnknownFormat)
  broken <- writeTmp ps "broken.jpg" "\xFF\xD8\xFF\xD9"
  PPRefused _ <- prepareImageC (Just broken) True Nothing
  PPTransient _ <- prepareImageC (Just "./tests/fixtures/missing.jpg") True Nothing
  prepareImageC (Just "./tests/fixtures/test.jpg") True (Just 17) `shouldReturn` PPTooLarge
  PPPrepared _ _ <- prepareImageC (Just "./tests/fixtures/test.jpg") True (Just 512)
  PPPrepared _ _ <- prepareImageC (Just "./tests/fixtures/test.jpg") True (Just 100000)
  pure ()
  where
    unsupported =
      [ ("photo.heic", "\0\0\0\x18" <> "ftypheic" <> B.replicate 12 0),
        ("photo.dng", tiffWith [(256, 3, 16), (50706, 1, 0x00040101)]),
        ("photo.nef", tiffWith [(254, 4, 1), (256, 3, 16), (330, 4, 64)])
      ]
    unknownFormat =
      [ ("photo.avif", "\0\0\0\x18" <> "ftypavif" <> B.replicate 12 0),
        ("big.tif", "II+\0\8\0\0\0" <> B.replicate 16 0),
        ("test.pdf", "%PDF-1.4" <> B.replicate 16 0)
      ]

testOthersPixelLimitCApi :: TestParams -> IO ()
testOthersPixelLimitCApi ps = do
  jpeg <- encodeRGB 90 Nothing $ generateImage (\_ _ -> PixelRGB8 128 128 128) 16 16
  webp <- B.readFile "./tests/fixtures/webp/lossless-alpha-9000x9000.webp"
  let gif = LB.toStrict $ encodeGifImage (generateImage (\_ _ -> 0) 2 2 :: Image Pixel8)
      bmp = LB.toStrict $ encodeBitmap $ generateImage (\_ _ -> PixelRGB8 0 0 0) 2 2
      large =
        [ ("large.jpg", jpegOfSize (4321, 4320) jpeg),
          ("large.png", pngWithSides 4321 4320 $ blankPng 2 2),
          ("large.gif", B.take 6 gif <> le 2 4321 <> le 2 4320 <> B.drop 10 gif),
          ("large.bmp", B.take 18 bmp <> le 4 4321 <> le 4 4320 <> B.drop 26 bmp),
          ("large.tif", tiffWith [(256, 3, 4321), (257, 3, 4320), (258, 3, 8), (259, 3, 1), (262, 3, 1), (273, 4, 8), (277, 3, 1), (278, 3, 4320), (279, 4, 4321 * 4320)]),
          ("large.webp", webp)
        ]
  forM_ large $ \(name, bytes) -> do
    path <- writeTmp ps name bytes
    r <- prepareImageC (Just path) False Nothing
    (name, r) `shouldBe` (name, PPTooLarge)
  PPPrepared _ _ <- prepareImageC (Just $ tmpPath ps </> "large.webp") True Nothing
  pure ()

testImageOpenCApi :: TestParams -> IO ()
testImageOpenCApi ps = do
  (jpegPtr, jpegLen) <- cBuffer =<< B.readFile "./tests/fixtures/test.jpg"
  uri <- peekCAString =<< cChatResizeImageUri jpegPtr jpegLen 14000
  ([0, w, h, 1, 1, 0, 0], image) <- imageOpen uri Nothing 0 (4320, 4320)
  (duration, pixels) <- nextImageFrame image (w, h) 0
  cChatImageClose image
  duration `shouldBe` 0
  [B.index pixels i | i <- [3, 7 .. B.length pixels - 1]] `shouldSatisfy` all (== 255)
  red <- writeTmp ps "red.png" $ LB.toStrict $ encodePng $ generateImage (\_ _ -> PixelRGB8 255 0 0) 2 2
  ([0, 2, 2, 1, 1, 0, 0], redImage) <- imageOpen red Nothing 0 (4320, 4320)
  nextImageFrame redImage (2, 2) 0 `shouldReturn` (0, B.concat $ replicate 4 "\255\0\0\255")
  fst <$> nextImageFrame redImage (2, 2) 0 `shouldReturn` (-1)
  cChatImageClose redImage
  ([0, 2, 2, 1, 1, 0, 0], bgraImage) <- imageOpen red Nothing 0 (4320, 4320)
  nextImageFrame bgraImage (2, 2) 1 `shouldReturn` (0, B.concat $ replicate 4 "\0\0\255\255")
  cChatImageClose bgraImage
  args <- atomically . CF.randomArgs =<< C.newRandom
  let encrypted = tmpPath ps </> "encrypted.jpg"
  Right () <- runExceptT . CF.writeFile (CryptoFile encrypted $ Just args) . LB.fromStrict =<< B.readFile "./tests/fixtures/test.jpg"
  (info, plainImage) <- imageOpen "./tests/fixtures/test.jpg" Nothing 0 (100, 100)
  info `shouldBe` [0, 100, 56, 1, 1, 0, 0]
  cChatImageClose plainImage
  let CFArgs key nonce = args
  (encryptedInfo, encryptedImage) <- imageOpen encrypted (Just (BS.unpack $ strEncode key, BS.unpack $ strEncode nonce)) 0 (100, 100)
  encryptedInfo `shouldBe` info
  cChatImageClose encryptedImage
  (wrongKeyInfo, wrongKeyImage) <- imageOpen encrypted (Just (BS.unpack $ strEncode key, "")) 0 (100, 100)
  (take 1 wrongKeyInfo, wrongKeyImage == nullPtr) `shouldBe` ([2], True)
  quadrants <- encodeRGB 100 Nothing $ generateImage (\x y -> PixelRGB8 (fromIntegral x) (fromIntegral y) 0) 64 32
  rotated <- writeTmp ps "rotated.jpg" $ jpegWithExif 6 quadrants
  ([0, 32, 64, 1, 1, 0, 0], rotatedImage) <- imageOpen rotated Nothing 1 (4320, 4320)
  cChatImageClose rotatedImage
  displayP3 <- B.readFile "cbits/media-sandbox/compact-icc-profiles/profiles/DisplayP3-v4.icc"
  p3 <- writeTmp ps "p3.jpg" $ jpegWithIcc displayP3 quadrants
  ([0, 64, 32, 1, 1, 0, 1], p3Image) <- imageOpen p3 Nothing 1 (4320, 4320)
  cChatImageClose p3Image
  heic <- writeTmp ps "photo.heic" $ "\0\0\0\x18" <> "ftypheic" <> B.replicate 12 0
  icon <- writeTmp ps "favicon.ico" $ "\0\0\1\0\1\0" <> B.replicate 16 0
  broken <- writeTmp ps "broken.jpg" "\xFF\xD8\xFF\xD9"
  forM_ [(heic, (4320, 4320), 1), (icon, (4320, 4320), 1), (broken, (4320, 4320), 2), ("./tests/fixtures/missing.jpg", (4320, 4320), 5), ("./tests/fixtures/test.jpg", (0, 4320), 2), ("./tests/fixtures/test.jpg", (4320, 0), 2), ("data:image/jpg;base64,!", (4320, 4320), 2)] $ \(source, box, status) -> do
    (info', image') <- imageOpen source Nothing 1 box
    (source, take 1 info', image' == nullPtr) `shouldBe` (source, [status :: Int], True)

testPreviewMemoryCApi :: TestParams -> IO ()
testPreviewMemoryCApi ps = do
  (0 : 2048 : 2048 : _, previewImage) <- retryWhileRefused $ imageOpen ("data:image/tiff;base64," <> BS.unpack (B64.encode tiledTiff)) Nothing 2 (4320, 4320)
  fst <$> nextImageFrame previewImage (2048, 2048) 0 `shouldReturn` (-1)
  cChatImageClose previewImage
  tiffPath <- writeTmp ps "tile.tif" tiledTiff
  (0 : 2048 : 2048 : _, fileImage) <- imageOpen tiffPath Nothing 0 (4320, 4320)
  fst <$> nextImageFrame fileImage (2048, 2048) 0 `shouldReturn` 0
  cChatImageClose fileImage
  where
    tiledTiff = "II*\0" <> le 4 tileIfdAt <> tiffTile <> B.replicate (tileBitsAt - tileEnd) 0 <> B.concat (replicate 4 $ le 2 16) <> tiffIfd
    tiffTile = LB.toStrict $ Z.compressWith Z.defaultCompressParams {Z.compressLevel = Z.bestCompression} $ LB.replicate (2048 * 2048 * 8) '\0'
    tileEnd = 8 + B.length tiffTile
    tileBitsAt = tileEnd + tileEnd `mod` 2
    tileIfdAt = tileBitsAt + 8
    tiffIfd = le 2 (length tiffEntries) <> foldMap tiffEntry tiffEntries <> le 4 0
    tiffEntry (entryTag, entryKind, entryCount, entryValue) = le 2 entryTag <> le 2 entryKind <> le 4 entryCount <> le 4 entryValue
    tiffEntries = [(256, 4, 1, 2048), (257, 4, 1, 2048), (258, 3, 4, tileBitsAt), (259, 3, 1, 8), (262, 3, 1, 2), (277, 3, 1, 4), (284, 3, 1, 1), (322, 4, 1, 2048), (323, 4, 1, 2048), (324, 4, 1, 8), (325, 4, 1, B.length tiffTile), (338, 3, 1, 2)]

testImageHeaderCApi :: TestParams -> IO ()
testImageHeaderCApi ps = do
  (jpegPtr, jpegLen) <- cBuffer =<< B.readFile "./tests/fixtures/test.jpg"
  uri <- peekCAString =<< cChatResizeImageUri jpegPtr jpegLen 14000
  ([0, w, h, 1, 1, 0, 0], image) <- imageOpen uri Nothing 0 (4320, 4320)
  cChatImageClose image
  imageOpen uri Nothing 0 (0, 0) `shouldReturn` ([0, w, h, 1, 1, 0, 0], nullPtr)
  retryWhileRefused (imageOpen "./tests/fixtures/test.jpg" Nothing 0 (0, 0)) `shouldReturn` ([0, 1280, 720, 1, 1, 0, 0], nullPtr)
  args <- atomically . CF.randomArgs =<< C.newRandom
  let encrypted = tmpPath ps </> "encrypted.jpg"
      CFArgs key nonce = args
  Right () <- runExceptT . CF.writeFile (CryptoFile encrypted $ Just args) . LB.fromStrict =<< B.readFile "./tests/fixtures/test.jpg"
  retryWhileRefused (imageOpen encrypted (Just (BS.unpack $ strEncode key, BS.unpack $ strEncode nonce)) 0 (0, 0)) `shouldReturn` ([0, 1280, 720, 1, 1, 0, 0], nullPtr)
  quadrants <- encodeRGB 100 Nothing $ generateImage (\x y -> PixelRGB8 (fromIntegral x) (fromIntegral y) 0) 64 32
  rotated <- writeTmp ps "rotated.jpg" $ jpegWithExif 6 quadrants
  retryWhileRefused (imageOpen rotated Nothing 1 (0, 0)) `shouldReturn` ([0, 32, 64, 1, 1, 0, 0], nullPtr)
  retryWhileRefused (imageOpen "./tests/fixtures/gif/animated.gif" Nothing 0 (0, 0)) `shouldReturn` ([4, 160, 128, 2, 0, 0, 0], nullPtr)
  (3 : _, beyondOthers) <- retryWhileRefused $ imageOpen "./tests/fixtures/gif/animated-4320x4321.gif" Nothing 1 (0, 0)
  beyondOthers `shouldBe` nullPtr
  imageOpen (dataUri $ jpegOfSize (2049, 2048) quadrants) Nothing 0 (0, 0) `shouldReturn` ([0, 2049, 2048, 1, 1, 0, 0], nullPtr)
  retryWhileRefused (imageOpen (dataUri $ jpegOfSize (2048, 2048) quadrants) Nothing 2 (0, 0)) `shouldReturn` ([0, 2048, 2048, 1, 1, 0, 0], nullPtr)
  imageOpen (dataUri $ jpegOfSize (2049, 2048) quadrants) Nothing 2 (0, 0) `shouldReturn` ([2, 0, 0, 0, 0, 0, 0], nullPtr)
  let padded n = dataUri $ quadrants <> B.replicate (n - B.length quadrants) 0
  retryWhileRefused (imageOpen (padded 65536) Nothing 2 (0, 0)) `shouldReturn` ([0, 64, 32, 1, 1, 0, 0], nullPtr)
  imageOpen (padded 65537) Nothing 2 (0, 0) `shouldReturn` ([2, 0, 0, 0, 0, 0, 0], nullPtr)
  imageOpen (padded 65537) Nothing 0 (0, 0) `shouldReturn` ([0, 64, 32, 1, 1, 0, 0], nullPtr)
  imageOpen (padded 65536) Nothing 3 (0, 0) `shouldReturn` ([2, 0, 0, 0, 0, 0, 0], nullPtr)
  heic <- writeTmp ps "photo.heic" $ "\0\0\0\x18" <> "ftypheic" <> B.replicate 12 0
  avif <- writeTmp ps "photo.avif" $ "\0\0\0\x18" <> "ftypavif" <> B.replicate 12 0
  broken <- writeTmp ps "broken.jpg" "\xFF\xD8\xFF\xD9"
  forM_ [(heic, 1), (avif, 1), ("./tests/fixtures/missing.jpg", 5)] $ \(source, status) ->
    retryWhileRefused (imageOpen source Nothing 1 (0, 0)) `shouldReturn` ([status, 0, 0, 0, 0, 0, 0], nullPtr)
  forM_ [broken, "data:image/jpg;base64,!"] $ \source ->
    imageOpen source Nothing 1 (0, 0) `shouldReturn` ([2, 0, 0, 0, 0, 0, 0], nullPtr)
  where
    dataUri bytes = "data:image/jpg;base64," <> BS.unpack (B64.encode bytes)

testImageHeaderPrefixCApi :: TestParams -> IO ()
testImageHeaderPrefixCApi ps = do
  let chunks = "VP8X" <> le 4 10 <> B.pack [0x20, 0, 0, 0] <> le 3 299 <> le 3 199 <> "ICCP" <> le 4 20000 <> B.replicate 20008 0xFF
      webp = "RIFF" <> le 4 (4 + B.length chunks) <> "WEBP" <> chunks
  cut <- writeTmp ps "cut.webp" webp
  retryWhileRefused (imageOpen cut Nothing 0 (0, 0)) `shouldReturn` ([0, 300, 200, 1, 1, 0, 0], nullPtr)
  args <- atomically . CF.randomArgs =<< C.newRandom
  let encrypted = tmpPath ps </> "cut-encrypted.webp"
      CFArgs key nonce = args
  Right () <- runExceptT $ CF.writeFile (CryptoFile encrypted $ Just args) $ LB.fromStrict webp
  retryWhileRefused (imageOpen encrypted (Just (BS.unpack $ strEncode key, BS.unpack $ strEncode nonce)) 0 (0, 0)) `shouldReturn` ([0, 300, 200, 1, 1, 0, 0], nullPtr)
  jpeg <- encodeRGB 100 Nothing $ generateImage (\x y -> PixelRGB8 (fromIntegral x) (fromIntegral y) 0) 64 32
  lateSize <- writeTmp ps "late-size.jpg" $ B.take 2 jpeg <> "\xFF\xE1" <> be 2 20000 <> B.replicate 19998 0 <> B.drop 2 jpeg
  imageOpen lateSize Nothing 0 (0, 0) `shouldReturn` ([2, 0, 0, 0, 0, 0, 0], nullPtr)

testImageOpenAnimationsCApi :: TestParams -> IO ()
testImageOpenAnimationsCApi ps = do
  ([4, 160, 128, 2, 0, 1, 0], gif) <- imageOpen "./tests/fixtures/gif/animated.gif" Nothing 0 (4320, 4320)
  durations <- mapM (const $ fst <$> nextImageFrame gif (160, 128) 0) [1 .. 3 :: Int]
  cChatImageClose gif
  durations `shouldBe` [500, 500, 500]
  ([4, 160, 128, 2, 0, 1, 0], webp) <- imageOpen "./tests/fixtures/webp/animated.webp" Nothing 0 (4320, 4320)
  webpDurations <- mapM (const $ fst <$> nextImageFrame webp (160, 128) 0) [1 .. 2 :: Int]
  cChatImageClose webp
  webpDurations `shouldBe` [100, 100]
  (3 : _, outsideBounds) <- imageOpen "./tests/fixtures/gif/animated-1921x1920.gif" Nothing 0 (100, 100)
  cChatImageClose outsideBounds
  ([3, w, h, 2, _, _, _], beyondOthers) <- imageOpen "./tests/fixtures/gif/animated-4320x4321.gif" Nothing 1 (100, 100)
  (duration, _) <- nextImageFrame beyondOthers (w, h) 0
  cChatImageClose beyondOthers
  duration `shouldBe` 0
  (2 : _, refused) <- imageOpen "./tests/fixtures/gif/animated-4320x4321.gif" Nothing 0 (100, 100)
  refused `shouldBe` nullPtr
  wide <- writeTmp ps "wide.webp" . webpWithCanvas (4320, 4320) =<< B.readFile "./tests/fixtures/webp/animated.webp"
  ([3, 100, 100, 2, 0, 1, 0], beyondOthersMemory) <- imageOpen wide Nothing 1 (100, 100)
  cChatImageClose beyondOthersMemory

testImageTransientFrameCApi :: TestParams -> IO ()
testImageTransientFrameCApi _ = do
  jpeg <- B.readFile "./tests/fixtures/test.jpg"
  let cut = B.length jpeg `div` 2
      failing = readerInput jpeg $ \offset p n -> if toInteger offset + toInteger n > toInteger cut then pure False else bytesReader jpeg offset p n
  Right (_, frames) <- open othersLimits failing (4320, 4320)
  image <- castStablePtrToPtr <$> newStablePtr frames
  (duration, _) <- nextImageFrame image (framesSize frames) 0
  cChatImageClose image
  duration `shouldBe` (-2)

testPrepareDibCApi :: TestParams -> IO ()
testPrepareDibCApi ps =
  forM_ (zip [1 :: Int ..] bitmaps) $ \(i, bmp) -> do
    bmpPath <- writeTmp ps ("picture-" <> show i <> ".bmp") bmp
    dibPath <- writeTmp ps ("picture-" <> show i <> ".dib") $ B.drop 14 bmp
    fromBmp@PPPrepared {} <- prepareImageC (Just bmpPath) True Nothing
    preparedC (Just dibPath) (dibOptions $ prepareOptions True False (Just 261120) 14000 Nothing) `shouldReturn` fromBmp
    prepareImageC (Just dibPath) True Nothing `shouldReturn` PPUnknownFormat
  where
    dibOptions options = init options <> ",\"dib\":true}"
    bitmaps =
      [ LB.toStrict $ encodeBitmap $ generateImage (\x y -> PixelRGB8 (fromIntegral x) (fromIntegral y) 0) 64 32,
        LB.toStrict $ encodeBitmap $ generateImage (\x y -> PixelRGBA8 (fromIntegral x) (fromIntegral y) 128 (fromIntegral $ x + y)) 37 23,
        LB.toStrict $ encodeBitmap (generateImage (\x y -> fromIntegral $ x * 5 + y * 3) 37 23 :: Image Pixel8)
      ]

writeTmp :: TestParams -> FilePath -> ByteString -> IO FilePath
writeTmp ps name bytes = path <$ B.writeFile path bytes
  where
    path = tmpPath ps </> name

prepareImageC :: Maybe FilePath -> Bool -> Maybe Int -> IO PreparedPicture
prepareImageC path picked = preparedC path . prepareOptions picked False (Just 261120) 14000

prepareOptions :: Bool -> Bool -> Maybe Int -> Int -> Maybe Int -> String
prepareOptions picked square maxSize previewMaxSize shareMemoryMB =
  LB.unpack . J.encode . J.object $
    ["picked" J..= picked, "square" J..= square, "previewMaxSize" J..= previewMaxSize]
      <> maybe [] (\size -> ["picture" J..= J.object ["maxSize" J..= size, "format" J..= ("auto" :: String)]]) maxSize
      <> maybe [] (\mb -> ["shareMemoryMB" J..= mb]) shareMemoryMB

preparedC :: Maybe FilePath -> String -> IO PreparedPicture
preparedC path options = do
  json <- peekCAString =<< maybe ($ nullPtr) withCString path (\cPath -> withCString options $ cChatPrepareImage cPath (-1))
  either fail pure $ J.eitherDecode $ LB.pack json

imageOpen :: String -> Maybe (String, String) -> CInt -> (CInt, CInt) -> IO ([Int], Ptr ())
imageOpen source keyNonce origin (maxWidth, maxHeight) =
  withCString source $ \cSource -> maybe ($ nullPtr) withCString (fst <$> keyNonce) $ \cKey -> maybe ($ nullPtr) withCString (snd <$> keyNonce) $ \cNonce -> allocaArray 7 $ \info -> do
    image <- cChatImageOpen cSource cKey cNonce origin maxWidth maxHeight info
    values <- map fromIntegral <$> peekArray 7 info
    pure (values, image)

retryWhileRefused :: IO ([Int], Ptr ()) -> IO ([Int], Ptr ())
retryWhileRefused opened = attempt (3 :: Int)
  where
    attempt n = do
      r <- opened
      case r of
        (2 : _, _) | n > 1 -> threadDelay 100000 >> attempt (n - 1)
        _ -> pure r

nextImageFrame :: Ptr () -> (Int, Int) -> CInt -> IO (Int, ByteString)
nextImageFrame image (w, h) bgra = allocaBytes (w * h * 4) $ \pixels -> do
  duration <- cChatImageNextFrame image pixels (fromIntegral $ w * 4) (fromIntegral h) bgra
  (\frame -> (fromIntegral duration, frame)) <$> B.packCStringLen (castPtr pixels, w * h * 4)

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
