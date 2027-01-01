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
import Codec.Picture (PixelRGB8 (..), generateImage)
import Codec.Picture.JPEGTurbo (encodeRGB)
import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Control.Monad (when)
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
import qualified Data.List.NonEmpty as L
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Data.Time.Clock (getCurrentTime)
import Data.Word (Word8, Word32)
import Database.SQLite.Simple (Only (..))
import qualified Database.SQLite.Simple as SQL
import Foreign.C
import Foreign.Marshal.Alloc (alloca, mallocBytes)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr
import Foreign.StablePtr
import Foreign.Storable (peek)
import GHC.IO.Encoding (setLocaleEncoding, setFileSystemEncoding, setForeignEncoding)
import qualified GHC.IO.FD as FD
import GHC.IO.Handle.FD (fdToHandle)
import ImageTests (pngShortImageData, pngSideAbove16384)
import JSONFixtures
import Simplex.Chat
import Simplex.Chat.Badges (BadgeInfo (..), BadgeRequest (..), BadgeType (..), generateMasterKey, verifyCredential)
import Simplex.Chat.Controller (ChatCommand (APIAcceptConditions, APIGetServerOperators, APIGetUserServers), ChatConfig (..), ChatController (..), ChatDatabase (..), ChatResponse (CRServerOperatorConditions, CRUserServers), PresetServers (..))
import Simplex.Chat.Image (maxDecodeMemoryMB)
import Simplex.Chat.Library.Commands (execChatCommand')
import Simplex.Chat.Mobile hiding (error)
import Simplex.Chat.Mobile.Badges hiding (error)
import Simplex.Chat.Mobile.File
import Simplex.Chat.Mobile.Shared
import Simplex.Chat.Mobile.WebRTC
import Simplex.Chat.Model (CoreM (..))
import Simplex.Chat.Operators (PresetOperator (..), ServerOperator' (..), ServerOperatorConditions (..), UsageConditions (..))
import Simplex.Chat.Options.DB
import Simplex.Chat.Store
import Simplex.Chat.Store.Profiles
import Simplex.Chat.Types (AgentUserId (..), Profile (..))
import Simplex.Core.Interface.Types (CoreApi (..))
import Simplex.Messaging.Agent.Client (AgentClient (AgentClient, agentEnv), agentClientStore)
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
    it "should open the databases without the statement cache in background mode" testStatementCacheBackgroundMode
    it "should return the subscription totals with the store closed" testSubsTotalClosedStore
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
      it "should resize image from a file descriptor via C API" testResizeImageFdCApi
      it "should refuse malformed PNG via C API" testResizeMalformedPngCApi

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

testSubsTotalClosedStore :: TestParams -> IO ()
testSubsTotalClosedStore ps = do
  Right db <- createChatDatabase dbOpts (MigrationConfig MCYesUp Nothing)
  Right cc <- newChatController db Nothing defaultMobileConfig (mobileChatOpts dbOpts $ fromIntegral mobileQueueSize) False
  let succeeds cmd = chatSendCmd cc cmd >>= (`shouldSatisfy` ("{\"result\":" `LB.isPrefixOf`))
  succeeds "/_create user {\"profile\": {\"displayName\": \"citester\", \"fullName\": \"\"}, \"pastTimestamp\": false, \"userChatRelay\": false}"
  succeeds "/_start main=on snd_files=on"
  chatCloseStore cc `shouldReturn` ""
  totals <- runCoreM (userSubsTotals Nothing M.empty) `runReaderT` cc
  M.keys totals `shouldBe` [1]
  where
    dbOpts = ChatDbOpts (tmpPath ps </> "1") "" DB.TQOff True

testPreviewsFixture :: TestParams -> IO ()
testPreviewsFixture ps = do
  Right db <- createChatDatabase dbOpts (MigrationConfig MCYesUp Nothing)
  Right cc <- newChatController db Nothing cfg (mobileChatOpts dbOpts $ fromIntegral mobileQueueSize) False
  let succeeds cmd = chatSendCmd cc cmd >>= (`shouldSatisfy` ("{\"result\":" `LB.isPrefixOf`))
  succeeds "/_create user {\"profile\": {\"displayName\": \"citester\", \"fullName\": \"\"}, \"pastTimestamp\": false, \"userChatRelay\": false}"
  succeeds "/_start main=on snd_files=on"
  Right (CRServerOperatorConditions ServerOperatorConditions {serverOperators, currentConditions = UsageConditions {conditionsId}}) <-
    execChatCommand' APIGetServerOperators 0 `runReaderT` cc
  Right CRServerOperatorConditions {} <-
    execChatCommand' (APIAcceptConditions conditionsId $ L.fromList [opId | ServerOperator {operatorId = DBEntityId opId, enabled = True} <- serverOperators]) 0 `runReaderT` cc
  Right (CRUserServers _ userServers) <- execChatCommand' (APIGetUserServers 1) 0 `runReaderT` cc
  let userServersJSON = LB.unpack $ J.encode userServers
  responses <- fixtureResponses cc FixtureRequests {frMarkdown = "hello" : "/filter 2" : "Which one is faster?" : chainAddressTexts, frUris = [], frCommands = startCommands <> previewCommands <> ["/_validate_servers 1 " <> userServersJSON]}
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
        "/_info #1 1"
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
      Right st <- createDBStore (DBOpts chatDb chatDBFunctions "" False True DB.TQOff True) dbMigrations (MigrationConfig MCError Nothing)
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
  Right chatSt <- createDBStore (DBOpts chatDb chatDBFunctions "" False True DB.TQOff True) migrations (MigrationConfig MCError Nothing)
  when (os == "linux") $ openedFiles chatDb >>= (`shouldSatisfy` (> 0))
  closeDBStore chatSt
  Right agentSt <- createDBStore (DBOpts agentDb [] "" False True DB.TQOff True) (init appMigrations) (MigrationConfig MCError Nothing)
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
  Right chatSt <- createDBStore (DBOpts chatDb chatDBFunctions "" False True DB.TQOff True) migrations (MigrationConfig MCError Nothing)
  withTransaction chatSt (`DB.execute_` "DROP TABLE users")
  closeDBStore chatSt
  Left e <- chatMigrateInitKey (ChatDbOpts dbPrefix "" DB.TQOff True) False "error" True mobileQueueSize
  case e of
    DBMAgentError INTERNAL {} -> pure ()
    _ -> expectationFailure $ show e
  when (os == "linux") $ mapM openedFiles [chatDb, dbPrefix <> agentSuffix] `shouldReturn` [0, 0]

testStatementCacheBackgroundMode :: TestParams -> IO ()
testStatementCacheBackgroundMode ps = do
  Right cc <- chatMigrateInitKey (ChatDbOpts (tmpPath ps </> "app") "" DB.TQOff True) False "yesUp" False mobileQueueSize
  cachesStatements cc `shouldReturn` [True, True]
  Right nseCC <- chatMigrateInitKey (ChatDbOpts (tmpPath ps </> "nse") "" DB.TQOff True) False "yesUp" True mobileQueueSize
  cachesStatements nseCC `shouldReturn` [False, False]
  where
    cachesStatements ChatController {chatStore, smpAgent} =
      mapM (`withTransaction` (pure . isJust . DB.statements)) [chatStore, agentClientStore smpAgent]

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
  let keyStr = strEncodeBytes key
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
  let keyStr = strEncodeBytes key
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

testResizeImageFileCApi :: TestParams -> IO ()
testResizeImageFileCApi ps = do
  uri <- peekCAString =<< withCString "./tests/fixtures/test.jpg" (`cChatResizeImageFileUri` 14000)
  uri `shouldStartWith` "data:image/jpg;base64,"
  length uri `shouldSatisfy` (<= 14000)
  Right bytes <- B64.decode . BS.pack <$> (peekCAString =<< withCString "./tests/fixtures/logo-large-rgba.png" (\path -> cChatResizeImageFile path 100000 (-1)))
  B.take 8 bytes `shouldBe` "\x89PNG\r\n\x1a\n"
  (peekCAString =<< withCString "./tests/fixtures/missing.jpg" (`cChatResizeImageFileUri` 14000)) `shouldReturn` ""
  oversized <- oversizedJpegFile ps
  (peekCAString =<< withCString oversized (`cChatResizeImageFileUri` 14000)) `shouldReturn` ""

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
    openFd path = do
      (fd, _) <- FD.openFile path ReadMode False
      FD.release fd
      pure $ FD.fdFD fd
    isOpen fd file = either (const False) (== file) <$> tryIOError (fdStat fd)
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
encodedCString = newCAString . BS.unpack . strEncodeBytes
