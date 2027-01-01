{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

module RemoteTests where

import ChatClient
import ChatTests.DBUtils
import ChatTests.Utils
import qualified Control.Exception as E
import Control.Logger.Simple
import Control.Monad
import Control.Monad.Except (runExceptT)
import qualified Data.Aeson as J
import qualified Data.ByteString as B
import Data.ByteString.Builder (toLazyByteString)
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.Int (Int64)
import Data.List (find, isPrefixOf, sort)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Word (Word32)
import ModelTests (agentSubsTotal)
import Numeric (showFFloat)
import Simplex.Chat.Controller (ChatCommand (..), ChatConfig (..), versionNumber)
import Simplex.Chat.Files (mediaFileName, safeFileNameStr)
import Simplex.Chat.Messages (CIFile (..), CIFileStatus (..), FileProtocol (..), allowedContentUpdate)
import Simplex.Chat.Library.Commands (parseChatCommand)
import qualified Simplex.Chat.Controller as Controller
import Simplex.Chat.Mobile.File
import Simplex.Chat.Model (callLocal, currentSubsTotal)
import Simplex.Chat.Model.Types (SubsTotal (..))
import Simplex.Chat.Protocol (MsgContent (MCFile, MCImage, MCText, MCVideo, MCVoice))
import Simplex.Chat.Remote (dropCall, handleGet, observeCall, remoteFilesFolder, stopObservers, validRemoteFileName)
import Simplex.Chat.Remote.API (ACallValue (..), ADataCall (..), DataCall (..))
import Simplex.Chat.Remote.Protocol (RemoteCommand (RCGet), RemoteResponse (RRUpdate), encryptEncodeHTTP2Body, parseDecryptHTTP2Body, remoteStoreFile)
import Simplex.Chat.Remote.Types
import Simplex.Chat.Types (ImageData (..))
import Simplex.Messaging.Agent.Client (SMPServerSubs (..))
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.File (CryptoFileArgs (..))
import qualified Simplex.Messaging.Crypto.File as CF
import Simplex.Messaging.Encoding (smpEncodeBytes)
import Simplex.Messaging.Encoding.String (strEncodeBytes)
import qualified Simplex.Messaging.TMap as TM
import Simplex.Messaging.Transport (TSbChainKeys (..))
import Simplex.Messaging.Transport.HTTP2 (HTTP2BodyChunk (..), getHTTP2Body)
import Simplex.Messaging.Util
import Simplex.RemoteControl.Types (RCCtrlAddress (..))
import System.FilePath (takeFileName, (</>))
import Test.Hspec hiding (it)
import UnliftIO
import UnliftIO.Concurrent
import UnliftIO.Directory

remoteTests :: SpecWith TestParams
remoteTests = describe "Remote" $ do
  describe "/start remote host parser" $ do
    it "parses iface name with a space followed by port=" $ \_ ->
      parseChatCommand "/start remote host new addr=192.168.1.5 iface=\"Ethernet 2\" port=12345"
        `shouldSatisfy` \case
          Right (StartRemoteHost Nothing (Just (RCCtrlAddress _ "Ethernet 2")) (Just 12345)) -> True
          _ -> False
  describe "stored file name" $ do
    it "rejects names with directory components" $ \_ ->
      filter validRemoteFileName ["../x", "../../etc/passwd", "/etc/cron.d/x", "a/b", "x/", "", ".", ".."]
        `shouldBe` []
    it "accepts bare file names" $ \_ ->
      filter (not . validRemoteFileName) ["test.pdf", "test_1.pdf", ".hidden", "a b.tar.gz"]
        `shouldBe` []
    it "sanitizes any name to a real file name" $ \_ ->
      filter (not . sanitized) fileNames `shouldBe` []
    it "sanitizes to a name with no directory components" $ \_ ->
      filter (not . bareName) fileNames `shouldBe` []
    it "replaces backslashes" $ \_ ->
      filter (elem '\\' . safeFileNameStr) ["..\\..\\x", "a\\b.txt", "\\"] `shouldBe` []
    it "replaces control and format characters" $ \_ ->
      map safeFileNameStr ["a\nx.txt", "a\r\nx.txt", "a\x85x.txt", "a\x2028x.txt", "a\x202Ex.txt", "a\x2067x\x2069.txt", "a\x200Fx.txt", "a\x061Cx.txt", "a\x200Bx.txt", "a\x2064x.txt", "\xFEFFx.txt", "a\x1F468\x200D\x1F469.txt", "\x0645\x06CC\x200C\x062E\x0648\x0627\x0647\x0645.txt"]
        `shouldBe` ["a_x.txt", "a__x.txt", "a_x.txt", "a_x.txt", "a_x.txt", "a_x_.txt", "a_x.txt", "a_x.txt", "a_x.txt", "a_x.txt", "_x.txt", "a\x1F468\x200D\x1F469.txt", "\x0645\x06CC\x200C\x062E\x0648\x0627\x0647\x0645.txt"]
    it "gives media files the extension of their content type" $ \_ ->
      map
        (uncurry mediaFileName)
        [ (image, "IMG_1.jpg"),
          (image, "IMG_1.WEBP"),
          (image, "IMG_1.heic"),
          (image, "test.pdf"),
          (image, "test.pdf.jpg"),
          (image, "test"),
          (video, "video_1.3gp"),
          (video, "video_1.mkv"),
          (video, "video_1.divx"),
          (video, "test.txt"),
          (video, "test.txt.mp4"),
          (video, "VIDEO_1.MP4"),
          (video, "test.dif"),
          (voice, "voice_1.m4a"),
          (voice, "test.pdf"),
          (voice, "test.pdf.m4a"),
          (image, "test.pdf."),
          (image, safeFileNameStr "x/"),
          (MCFile "", "test.pdf")
        ]
        `shouldBe` ["IMG_1.jpg", "IMG_1.WEBP", "IMG_1.heic", "test.pdf.jpg", "test.pdf.jpg", "test.jpg", "video_1.3gp", "video_1.mkv", "video_1.divx", "test.txt.mp4", "test.txt.mp4", "VIDEO_1.MP4", "test.dif.mp4", "voice_1.m4a", "test.pdf.m4a", "test.pdf.m4a", "test.pdf..jpg", "_.jpg", "test.pdf"]
    it "accepts media file extensions in ASCII only" $ \_ ->
      map (uncurry mediaFileName) [(video, "test.m\x212Av"), (image, "test.g\x130\&f")]
        `shouldBe` ["test.m\x212Av.mp4", "test.g\x130\&f.jpg"]
    it "keeps media file names with the added extension within 255 bytes" $ \_ ->
      map (mediaFileName image) [replicate 251 'a', replicate 252 'a', replicate 126 '\x448']
        `shouldBe` [replicate 251 'a' <> ".jpg", replicate 251 'a' <> ".jpg", replicate 125 '\x448' <> ".jpg"]
    it "allows items with files to change content type only to a type without media" $ \_ -> do
      map
        (\(oldMC, mc) -> allowedContentUpdate oldMC mc (Just $ rcvFile "test.jpg"))
        [ (image, MCImage "edited" (ImageData "")),
          (MCFile "", image),
          (image, MCText "edited"),
          (image, MCFile "edited"),
          (video, voice)
        ]
        `shouldBe` [True, False, True, True, False]
      allowedContentUpdate (MCText "") image Nothing `shouldBe` True
  describe "skipped keys" $ do
    it "keeps the most recent skipped keys" $ \_ -> do
      (_, pk) <- atomically . C.generateKeyPair =<< C.newRandom
      let (ck, _) = C.sbcInit "" ("secret" :: B.ByteString)
      sndCounter <- newTVarIO 0
      rcvCounter <- newTVarIO 0
      sndKey <- newTVarIO ck
      rcvKey <- newTVarIO ck
      skippedKeys <- newTVarIO M.empty
      let rc = RemoteCrypto {sessionCode = "", sndCounter, rcvCounter, chainKeys = TSbChainKeys {sndKey, rcvKey}, skippedKeys, signatures = RSSign pk pk, compression = False}
          receive corrId = eitherToMaybe <$> atomically (getRemoteRcvKeys rc corrId)
      sent <- replicateM 1280 $ atomically $ getRemoteSndKeys rc
      let sentKeys = M.fromList [(corrId, (cmdKN, fileKN)) | (corrId, cmdKN, fileKN) <- sent]
      forM_ [256, 512 .. 1280] $ \corrId -> receive corrId `shouldReturn` M.lookup corrId sentKeys
      M.size <$> readTVarIO skippedKeys `shouldReturn` 1024
      receive 251 `shouldReturn` Nothing
      receive 252 `shouldReturn` M.lookup 252 sentKeys
  describe "body size limit" $ do
    it "rejects encrypted body above limit without reading it" $ \_ -> do
      rc <- testRemoteCrypto
      chunks <- newIORef [smpEncodeBytes (1 :: Word32, 1025 :: Word32), "body"]
      r <- parseDecryptChunks 1024 rc chunks
      r `shouldSatisfy` \case
        Left RPEInvalidSize -> True
        _ -> False
      readIORef chunks `shouldReturn` ["body"]
    it "rejects decompressed body above limit" $ \_ -> do
      rc <- testRemoteCrypto
      (corrId, cmdKN, _) <- atomically $ getRemoteSndKeys rc
      Right encBody <- runExceptT $ encryptEncodeHTTP2Body corrId cmdKN rc $ LB.replicate 1025 'a'
      chunks <- newIORef $ LB.toChunks $ toLazyByteString encBody
      r <- parseDecryptChunks 1024 rc chunks
      r `shouldSatisfy` \case
        Left (RPEInvalidBody _) -> True
        _ -> False
  describe "No compression" $ aroundWith (. ((False, False),)) runRemoteTests
  describe "Mobile offers compression" $ aroundWith (. ((True, False),)) runRemoteTests
  describe "Desktop offers compression" $ aroundWith (. ((False, True),)) runRemoteTests
  describe "With compression" $ aroundWith (. ((True, True),)) runRemoteTests
  describe "Core model" $ do
    it "observes a call once, keeps its newest value until a poll takes it, restarts a failed observer and unregisters a stopped one" remoteObservationTest
    it "sends a poll and its update of the totals in 512 bytes each" $ \_ -> remoteUpdateBytesTest
    around_ withModelStore . aroundWith (. ((True, True),)) $ do
      it "shows the zone's totals in the desktop's cell, keeps a session's calls across zone switches, and drops a call replaced by new arguments" remoteModelSubsTotalTest
      it "shows the controlled phone's totals on a desktop without a profile" remoteModelNoProfileTest
      it "ends the session when the phone refuses an observation" remoteModelRefusedObservationTest
      it "processes the phone's messages while no update poll waits, keeping the newest value of each call" remoteModelNoPollTest
      it "measures the time from a change on the phone to the desktop's cell" remoteModelLatencyTest
  where
    fileNames :: [FilePath]
    fileNames = ["", ".", "..", "...", "../x", "../../etc/passwd", "/etc/cron.d/x", "a/b", "x/", "test.pdf", ".hidden", "a b.tar.gz"]
    sanitized n = let n' = safeFileNameStr n in n' /= "" && n' /= "." && n' /= ".."
    bareName n = let n' = safeFileNameStr n in n' == takeFileName n'
    image = MCImage "" (ImageData "")
    video = MCVideo "" (ImageData "") 10
    voice = MCVoice "" 10
    rcvFile n = CIFile {fileId = 1, fileName = n, fileSize = 1, fileSource = Nothing, fileStatus = CIFSRcvInvitation, fileProtocol = FPXFTP, fileExpires = Nothing, fileProhibited = Nothing}

runRemoteTests :: SpecWith ((Bool, Bool), TestParams)
runRemoteTests = do
  describe "protocol handshake" $ do
    it "connects with new pairing (stops mobile)" $ remoteHandshakeTest False
    it "connects with new pairing (stops desktop)" $ remoteHandshakeTest True
    it "connects with stored pairing" remoteHandshakeStoredTest
    xitMacCI "connects with multicast discovery" remoteHandshakeDiscoverTest
    it "refuses invalid client cert" remoteHandshakeRejectTest
    it "connects with stored server bindings" storedBindingsTest
  it "sends messages" remoteMessageTest
  describe "remote files" $ do
    it "store/get/send/receive files" remoteStoreFileTest
    it "stores a locally encrypted file without a plain copy on the desktop" remoteStoreEncryptedFileTest
    it "should send files from CLI without /store" remoteCLIFileTest
    it "should send files from CLI to a host that encrypts files" remoteCLIEncryptedFileTest
  it "switches remote hosts" switchRemoteHostTest
  it "indicates remote hosts" indicateRemoteHostTest
  it "works with multiple profiles" multipleProfilesTest

-- * Chat commands

remoteHandshakeTest :: HasCallStack => Bool -> ((Bool, Bool), TestParams) -> IO ()
remoteHandshakeTest viaDesktop = testRemote $ \compress mobile desktop -> do
  desktop ##> "/list remote hosts"
  desktop <## "No remote hosts"
  mobile ##> "/list remote ctrls"
  mobile <## "No remote controllers"

  startRemote compress mobile desktop

  desktop ##> "/list remote hosts"
  desktop <## "Remote hosts:"
  desktop <## "1. Mobile (connected)"

  mobile ##> "/list remote ctrls"
  mobile <## "Remote controllers:"
  mobile <## "1. My desktop (connected)"

  if viaDesktop then stopDesktop mobile desktop else stopMobile mobile desktop

  desktop ##> "/delete remote host 1"
  desktop <## "ok"
  desktop ##> "/list remote hosts"
  desktop <## "No remote hosts"

  mobile ##> "/delete remote ctrl 1"
  mobile <## "ok"
  mobile ##> "/list remote ctrls"
  mobile <## "No remote controllers"

remoteHandshakeStoredTest :: HasCallStack => ((Bool, Bool), TestParams) -> IO ()
remoteHandshakeStoredTest = testRemote $ \compress mobile desktop -> do
  logNote "Starting new session"
  startRemote compress mobile desktop
  stopMobile mobile desktop `catchAny` (logError . tshow)

  logNote "Starting stored session"
  startRemoteStored compress mobile desktop
  stopDesktop mobile desktop `catchAny` (logError . tshow)

  desktop ##> "/list remote hosts"
  desktop <## "Remote hosts:"
  desktop <## "1. Mobile"
  mobile ##> "/list remote ctrls"
  mobile <## "Remote controllers:"
  mobile <## "1. My desktop"

  logNote "Starting stored session again"
  startRemoteStored compress mobile desktop
  stopMobile mobile desktop `catchAny` (logError . tshow)

remoteHandshakeDiscoverTest :: HasCallStack => ((Bool, Bool), TestParams) -> IO ()
remoteHandshakeDiscoverTest = testRemote $ \compress mobile desktop -> do
  logNote "Preparing new session"
  startRemote compress mobile desktop
  stopMobile mobile desktop `catchAny` (logError . tshow)

  logNote "Starting stored session with multicast"
  startRemoteDiscover compress mobile desktop
  stopMobile mobile desktop `catchAny` (logError . tshow)

remoteHandshakeRejectTest :: HasCallStack => ((Bool, Bool), TestParams) -> IO ()
remoteHandshakeRejectTest = testRemote3 $ \compress mobile desktop mobileBob -> do
  logNote "Starting new session"
  startRemote compress mobile desktop
  stopMobile mobile desktop

  mobileBob ##> "/set device name MobileBob"
  mobileBob <## "ok"
  desktop ##> "/start remote host 1"
  desktop <##. "remote host 1 started on "
  (_, inv) <- getRemoteInvitation desktop
  mobileBob ##> ("/connect remote ctrl " <> inv)
  mobileBob <## ("connecting new remote controller: My desktop, v" <> versionNumber)
  getTermLine mobileBob >>= \case
    "new remote controller connected" -> do
      mobileBob <## "Compare session code with controller and use:"
      void $ getTermLine mobileBob
      mobileBob ##> "/stop remote ctrl"
      mobileBob <## "ok"
    l -> l `shouldBe` "remote controller stopped: this link was used with another controller, please create a new link on the host"

  -- the server remains active after rejecting invalid client
  mobile ##> ("/connect remote ctrl " <> inv)
  mobile <## ("connecting remote controller 1: My desktop, v" <> versionNumber)
  desktop <## "remote host 1 connecting"
  desktop <## "Compare session code with host:"
  sessId <- getTermLine desktop
  mobile <## "remote controller 1 connected"
  mobile <## "Compare session code with controller and use:"
  mobile <## ("/verify remote ctrl " <> sessId)
  mobile ##> ("/verify remote ctrl " <> sessId)
  mobile <## ("remote controller 1 session started with My desktop" <> compress)
  desktop <## ("remote host 1 connected" <> compress)
  stopMobile mobile desktop

storedBindingsTest :: HasCallStack => ((Bool, Bool), TestParams) -> IO ()
storedBindingsTest = testRemote $ \compress mobile desktop -> do
  desktop ##> "/set device name My desktop"
  desktop <## "ok"
  mobile ##> "/set device name Mobile"
  mobile <## "ok"

  desktop ##> "/start remote host new"
  started <- dropStrPrefix "new remote host started on " <$> getTermLine desktop
  (addrs, _) <- getRemoteInvitation desktop
  Just localAddress <- pure $ find ("127." `isPrefixOf`) $ takeWhile (/= ':') started : addrs
  desktop ##> "/stop remote host new"
  desktop <## "ok"

  desktop ##> ("/start remote host new addr=" <> localAddress <> " iface=\"lo\" port=" <> remoteTestPort desktop)
  desktop <## ("new remote host started on " <> localAddress <> ":" <> remoteTestPort desktop)
  (_, inv) <- getRemoteInvitation desktop

  mobile ##> ("/connect remote ctrl " <> inv)
  mobile <## ("connecting new remote controller: My desktop, v" <> versionNumber)
  desktop <## "new remote host connecting"
  mobile <## "new remote controller connected"
  verifyRemoteCtrl mobile desktop
  mobile <## ("remote controller 1 session started with My desktop" <> compress)
  desktop <## "new remote host 1 added: Mobile"
  desktop <## ("remote host 1 connected" <> compress)

  desktop ##> "/list remote hosts"
  desktop <## "Remote hosts:"
  desktop <##. "1. Mobile (connected) ["
  stopDesktop mobile desktop
  desktop ##> "/list remote hosts"
  desktop <## "Remote hosts:"
  desktop <##. "1. Mobile ["

-- TODO: more parser tests

remoteMessageTest :: HasCallStack => ((Bool, Bool), TestParams) -> IO ()
remoteMessageTest = testRemote3 $ \compress mobile desktop bob -> do  
  startRemote compress mobile desktop
  contactBob desktop bob

  logNote "sending messages"
  desktop #> "@bob hello there 🙂"
  bob <# "alice> hello there 🙂"
  bob #> "@alice hi"
  desktop <# "bob> hi"

  logNote "post-remote checks"
  stopMobile mobile desktop

  mobile ##> "/contacts"
  mobile <## "bob (Bob)"

  bob ##> "/contacts"
  bob <## "alice (Alice)"

  desktop ##> "/contacts"
  -- empty contact list on desktop-local

  threadDelay 1000000
  logNote "done"

remoteStoreFileTest :: HasCallStack => ((Bool, Bool), TestParams) -> IO ()
remoteStoreFileTest =
  testRemote3 $ \compress mobile desktop bob ->
    withXFTPServer mobile $ do
      let mobileFiles = tmpFile mobile "mobile_files"
      mobile ##> ("/_files_folder " <> mobileFiles)
      mobile <## "ok"
      let desktopFiles = tmpFile desktop "desktop_files"
      desktop ##> ("/_files_folder " <> desktopFiles)
      desktop <## "ok"
      let desktopHostFiles = tmpFile desktop "remote_hosts_data"
      desktop ##> ("/remote_hosts_folder " <> desktopHostFiles)
      desktop <## "ok"
      let bobFiles = tmpFile bob "bob_files"
      bob ##> ("/_files_folder " <> bobFiles)
      bob <## "ok"

      startRemote compress mobile desktop
      contactBob desktop bob

      rhs <- readTVarIO (Controller.remoteHostSessions $ chatController desktop)
      (rhClient, desktopHostStore) <- case M.lookup (RHId 1) rhs of
        Just (_, RHSessionConnected {rhClient, storePath}) ->
          pure (rhClient, desktopHostFiles </> storePath </> remoteFilesFolder)
        _ -> fail "Host session 1 should be started"
      desktop ##> "/store remote file 1 tests/fixtures/test.pdf"
      desktop <## "file test.pdf stored on remote host 1"
      src <- B.readFile "tests/fixtures/test.pdf"
      B.readFile (mobileFiles </> "test.pdf") `shouldReturn` src
      B.readFile (desktopHostStore </> "test.pdf") `shouldReturn` src
      desktop ##> "/store remote file 1 tests/fixtures/test.pdf"
      desktop <## "file test_1.pdf stored on remote host 1"
      B.readFile (mobileFiles </> "test_1.pdf") `shouldReturn` src
      B.readFile (desktopHostStore </> "test_1.pdf") `shouldReturn` src
      desktop ##> "/store remote file 1 encrypt=on tests/fixtures/test.pdf"
      desktop <## "file test_2.pdf stored on remote host 1"
      Just cfArgs@(CFArgs key nonce) <- J.decode . LB.pack <$> getTermLine desktop
      chatReadFile (mobileFiles </> "test_2.pdf") (strEncodeBytes key) (strEncodeBytes nonce) `shouldReturn` Right (LB.fromStrict src)
      chatReadFile (desktopHostStore </> "test_2.pdf") (strEncodeBytes key) (strEncodeBytes nonce) `shouldReturn` Right (LB.fromStrict src)

      -- the host rejects a traversal name before draining the attachment; only calling the protocol
      -- directly can put such a name on the wire, as /store remote file sanitizes it controller-side
      runExceptT (remoteStoreFile rhClient (CF.plain "tests/fixtures/test.pdf") "../x") >>= \case
        Left (RPEInvalidBody _) -> pure ()
        r -> fail $ "expected RPEInvalidBody, got " <> show r
      doesFileExist (tmpFile mobile "x") `shouldReturn` False
      -- the undrained attachment did not break the session
      desktop ##> "/store remote file 1 tests/fixtures/test.pdf"
      desktop <## "file test_3.pdf stored on remote host 1"
      B.readFile (mobileFiles </> "test_3.pdf") `shouldReturn` src

      removeFile (desktopHostStore </> "test_1.pdf")
      removeFile (desktopHostStore </> "test_2.pdf")

      -- cannot get file before it is used
      desktop ##> "/get remote file 1 {\"userId\": 1, \"fileId\": 1, \"sent\": true, \"fileSource\": {\"filePath\": \"test_1.pdf\"}}"
      hostError desktop "SEFileNotFound"
      -- send file not encrypted locally on mobile host
      desktop ##> "/_send @2 json [{\"filePath\": \"test_1.pdf\", \"msgContent\": {\"type\": \"file\", \"text\": \"sending a file\"}}]"
      desktop <# "@bob sending a file"
      desktop <# "/f @bob test_1.pdf"
      desktop <## "use /fc 1 to cancel sending"
      bob <# "alice> sending a file"
      bob <# "alice> sends file test_1.pdf (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      bob ##> "/fr 1"
      concurrentlyN_
        [ do
            desktop <## "completed uploading file 1 (test_1.pdf) for bob",
          do
            bob
              <### [ "saving file 1 from alice to test_1.pdf",
                     "started receiving file 1 (test_1.pdf) from alice"
                   ]
            bob <## "completed receiving file 1 (test_1.pdf) from alice"
        ]
      B.readFile (bobFiles </> "test_1.pdf") `shouldReturn` src
      -- returns error for inactive user
      desktop ##> "/get remote file 1 {\"userId\": 2, \"fileId\": 1, \"sent\": true, \"fileSource\": {\"filePath\": \"test_1.pdf\"}}"
      hostError desktop "CEDifferentActiveUser"
      -- returns error with incorrect file ID
      desktop ##> "/get remote file 1 {\"userId\": 1, \"fileId\": 2, \"sent\": true, \"fileSource\": {\"filePath\": \"test_1.pdf\"}}"
      hostError desktop "SEFileNotFound"
      -- gets file
      doesFileExist (desktopHostStore </> "test_1.pdf") `shouldReturn` False
      desktop ##> "/get remote file 1 {\"userId\": 1, \"fileId\": 1, \"sent\": true, \"fileSource\": {\"filePath\": \"test_1.pdf\"}}"
      desktop <## "ok"
      B.readFile (desktopHostStore </> "test_1.pdf") `shouldReturn` src

      -- send file encrypted locally on mobile host
      desktop ##> ("/_send @2 json [{\"fileSource\": {\"filePath\":\"test_2.pdf\", \"cryptoArgs\": " <> LB.unpack (J.encode cfArgs) <> "}, \"msgContent\": {\"type\": \"file\", \"text\": \"\"}}]")
      desktop <# "/f @bob test_2.pdf"
      desktop <## "use /fc 2 to cancel sending"
      bob <# "alice> sends file test_2.pdf (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 2 [<dir>/ | <path>] to receive it"
      bob ##> "/fr 2"
      concurrentlyN_
        [ do
            desktop <## "completed uploading file 2 (test_2.pdf) for bob",
          do
            bob
              <### [ "saving file 2 from alice to test_2.pdf",
                     "started receiving file 2 (test_2.pdf) from alice"
                   ]
            bob <## "completed receiving file 2 (test_2.pdf) from alice"
        ]
      B.readFile (bobFiles </> "test_2.pdf") `shouldReturn` src

      -- receive file via remote host
      copyFile "./tests/fixtures/test.jpg" (bobFiles </> "test.jpg")
      bob #> "/f @alice test.jpg"
      bob <## "use /fc 3 to cancel sending"
      desktop <# "bob> sends file test.jpg (136.5 KiB / 139737 bytes)"
      desktop <## "use /fr 3 [<dir>/ | <path>] to receive it"
      desktop ##> "/fr 3 encrypt=on"
      concurrentlyN_
        [ do
            bob <## "completed uploading file 3 (test.jpg) for alice",
          do
            desktop
              <### [ "saving file 3 from bob to test.jpg",
                     "started receiving file 3 (test.jpg) from bob"
                   ]
            desktop <## "completed receiving file 3 (test.jpg) from bob"
        ]
      Just cfArgs'@(CFArgs key' nonce') <- J.decode . LB.pack <$> getTermLine desktop
      desktop <## "File received to connected remote host 1"
      desktop <## "To download to this device use:"
      getCmd <- getTermLine desktop
      getCmd `shouldBe` ("/get remote file 1 {\"userId\":1,\"fileId\":3,\"sent\":false,\"fileSource\":{\"filePath\":\"test.jpg\",\"cryptoArgs\":" <> LB.unpack (J.encode cfArgs') <> "}}")
      src' <- B.readFile (bobFiles </> "test.jpg")
      chatReadFile (mobileFiles </> "test.jpg") (strEncodeBytes key') (strEncodeBytes nonce') `shouldReturn` Right (LB.fromStrict src')
      doesFileExist (desktopHostStore </> "test.jpg") `shouldReturn` False
      -- returns error with incorrect key
      desktop ##> "/get remote file 1 {\"userId\": 1, \"fileId\": 3, \"sent\": false, \"fileSource\": {\"filePath\": \"test.jpg\", \"cryptoArgs\": null}}"
      hostError desktop "SEFileNotFound"
      doesFileExist (desktopHostStore </> "test.jpg") `shouldReturn` False
      desktop ##> getCmd
      desktop <## "ok"
      chatReadFile (desktopHostStore </> "test.jpg") (strEncodeBytes key') (strEncodeBytes nonce') `shouldReturn` Right (LB.fromStrict src')

      stopMobile mobile desktop
  where
    hostError cc err = do
      r <- getTermLine cc
      r `shouldStartWith` "remote host 1 error"
      r `shouldContain` err

remoteCLIFileTest :: HasCallStack => ((Bool, Bool), TestParams) -> IO ()
remoteCLIFileTest = testRemote3 $ \compress mobile desktop bob -> withXFTPServer mobile $ do
  let mobileFiles = tmpFile mobile "mobile_files"
  mobile ##> ("/_files_folder " <> mobileFiles)
  mobile <## "ok"
  let bobFiles = tmpFile bob "bob_files/"
  createDirectoryIfMissing True bobFiles
  let desktopHostFiles = tmpFile desktop "remote_hosts_data"
  desktop ##> ("/remote_hosts_folder " <> desktopHostFiles)
  desktop <## "ok"

  startRemote compress mobile desktop
  contactBob desktop bob

  rhs <- readTVarIO (Controller.remoteHostSessions $ chatController desktop)
  desktopHostStore <- case M.lookup (RHId 1) rhs of
    Just (_, RHSessionConnected {storePath}) -> pure $ desktopHostFiles </> storePath </> remoteFilesFolder
    _ -> fail "Host session 1 should be started"

  mobileName <- userName mobile

  bob #> ("/f @" <> mobileName <> " " <> "tests/fixtures/test.pdf")
  bob <## "use /fc 1 to cancel sending"

  desktop <# "bob> sends file test.pdf (266.0 KiB / 272376 bytes)"
  desktop <## "use /fr 1 [<dir>/ | <path>] to receive it"
  desktop ##> "/fr 1"
  concurrentlyN_
    [ do
        bob <## "completed uploading file 1 (test.pdf) for alice",
      do
        desktop
          <### [ "saving file 1 from bob to test.pdf",
                 "started receiving file 1 (test.pdf) from bob"
               ]
        desktop <## "completed receiving file 1 (test.pdf) from bob"
    ]

  desktop <## "File received to connected remote host 1"
  desktop <## "To download to this device use:"
  getCmd <- getTermLine desktop
  src <- B.readFile "tests/fixtures/test.pdf"
  B.readFile (mobileFiles </> "test.pdf") `shouldReturn` src
  doesFileExist (desktopHostStore </> "test.pdf") `shouldReturn` False
  desktop ##> getCmd
  desktop <## "ok"
  B.readFile (desktopHostStore </> "test.pdf") `shouldReturn` src

  desktop `send` "/f @bob tests/fixtures/test.jpg"
  desktop <# "/f @bob test.jpg"
  desktop <## "use /fc 2 to cancel sending"

  bob <# "alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
  bob <## "use /fr 2 [<dir>/ | <path>] to receive it"
  bob ##> ("/fr 2 " <> bobFiles)
  concurrentlyN_
    [ do
        desktop <## "completed uploading file 2 (test.jpg) for bob",
      do
        bob
          <### [ ConsoleString ("saving file 2 from alice to " <> bobFiles <> "test.jpg"),
                 "started receiving file 2 (test.jpg) from alice"
               ]
        bob <## "completed receiving file 2 (test.jpg) from alice"
    ]

  src' <- B.readFile "tests/fixtures/test.jpg"
  B.readFile (mobileFiles </> "test.jpg") `shouldReturn` src'
  B.readFile (desktopHostStore </> "test.jpg") `shouldReturn` src'
  B.readFile (bobFiles </> "test.jpg") `shouldReturn` src'

  stopMobile mobile desktop

remoteCLIEncryptedFileTest :: HasCallStack => ((Bool, Bool), TestParams) -> IO ()
remoteCLIEncryptedFileTest = testRemote3 $ \compress mobile desktop bob -> withXFTPServer mobile $ do
  mobile ##> ("/_files_folder " <> tmpFile mobile "mobile_files")
  mobile <## "ok"
  mobile ##> "/_files_encrypt on"
  mobile <## "ok"
  let bobFiles = tmpFile bob "bob_files/"
  createDirectoryIfMissing True bobFiles

  startRemote compress mobile desktop
  contactBob desktop bob

  desktop `send` "/f @bob tests/fixtures/test.jpg"
  desktop <# "/f @bob test.jpg"
  desktop <## "use /fc 1 to cancel sending"

  bob <# "alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
  bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
  bob ##> ("/fr 1 " <> bobFiles)
  concurrentlyN_
    [ do
        desktop <## "completed uploading file 1 (test.jpg) for bob",
      do
        bob
          <### [ ConsoleString ("saving file 1 from alice to " <> bobFiles <> "test.jpg"),
                 "started receiving file 1 (test.jpg) from alice"
               ]
        bob <## "completed receiving file 1 (test.jpg) from alice"
    ]

  src <- B.readFile "tests/fixtures/test.jpg"
  B.readFile (bobFiles </> "test.jpg") `shouldReturn` src

  stopMobile mobile desktop

switchRemoteHostTest :: HasCallStack => ((Bool, Bool), TestParams) -> IO ()
switchRemoteHostTest = testRemote3 $ \compress mobile desktop bob -> do
  startRemote compress mobile desktop
  contactBob desktop bob

  desktop ##> "/contacts"
  desktop <## "bob (Bob)"

  desktop ##> "/switch remote host local"
  desktop <## "Using local profile"
  desktop ##> "/contacts"

  desktop ##> "/switch remote host 1"
  desktop <## "Using remote host 1 (Mobile)"
  desktop ##> "/contacts"
  desktop <## "bob (Bob)"

  desktop ##> "/switch remote host 123"
  desktop <## "no remote host 123"

  stopDesktop mobile desktop
  desktop ##> "/contacts"
  desktop ##> "/switch remote host 1"
  desktop <## "remote host 1 error: RHEInactive"
  desktop ##> "/contacts"

indicateRemoteHostTest :: HasCallStack => ((Bool, Bool), TestParams) -> IO ()
indicateRemoteHostTest = testRemote4 $ \compress mobile desktop bob cath -> do
  connectUsers desktop cath
  startRemote compress mobile desktop
  contactBob desktop bob
  -- remote contact -> remote host
  bob #> "@alice hi"
  desktop <#. "bob> hi"
  -- local -> remote
  cath #> "@alice_desktop hello"
  (desktop, "[local] ") ^<# "cath> hello"
  -- local -> local
  desktop ##> "/switch remote host local"
  desktop <## "Using local profile"
  desktop <##> cath
  -- local -> remote
  bob #> "@alice what's up?"
  (desktop, "[remote: 1] ") ^<# "bob> what's up?"

  -- local -> local after disconnect
  stopDesktop mobile desktop
  desktop <##> cath
  cath <##> desktop

multipleProfilesTest :: HasCallStack => ((Bool, Bool), TestParams) -> IO ()
multipleProfilesTest = testRemote4 $ \compress mobile desktop bob cath -> do
  connectUsers desktop cath

  desktop ##> "/create user desk_bottom"
  desktop <## "user profile: desk_bottom"
  desktop <## "use /p <name> [<bio>] to change it"
  desktop ##> "/users"
  desktop <## "alice_desktop (Alice Desktop)"
  desktop <## "desk_bottom (active)"

  startRemote compress mobile desktop
  contactBob desktop bob
  desktop ##> "/users"
  desktop <## "alice (Alice) (active)"

  desktop ##> "/create user alt_alice"
  desktop <## "user profile: alt_alice"
  desktop <## "use /p <name> [<bio>] to change it"

  desktop ##> "/users"
  desktop <## "alice (Alice)"
  desktop <## "alt_alice (active)"

  desktop ##> "/user"
  desktop <## "user profile: alt_alice"
  desktop <## "use /p <name> [<bio>] to change it"

  bob #> "@alice hi"
  (desktop, "[user: alice] ") ^<# "bob> hi"

  cath #> "@alice_desktop hello"
  (desktop, "[local, user: alice_desktop] ") ^<# "cath> hello"

  desktop ##> "/switch remote host local"
  desktop <## "Using local profile"
  desktop ##> "/user"
  desktop <## "user profile: desk_bottom"
  desktop <## "use /p <name> [<bio>] to change it"

  bob #> "@alice hey"
  (desktop, "[remote: 1, user: alice] ") ^<# "bob> hey"

  stopDesktop mobile desktop

remoteStoreEncryptedFileTest :: HasCallStack => ((Bool, Bool), TestParams) -> IO ()
remoteStoreEncryptedFileTest =
  testRemote $ \compress mobile desktop -> do
    let mobileFiles = tmpFile mobile "mobile_files"
    mobile ##> ("/_files_folder " <> mobileFiles)
    mobile <## "ok"
    let desktopHostFiles = tmpFile desktop "remote_hosts_data"
    desktop ##> ("/remote_hosts_folder " <> desktopHostFiles)
    desktop <## "ok"
    startRemote compress mobile desktop
    rhs <- readTVarIO (Controller.remoteHostSessions $ chatController desktop)
    desktopHostStore <- case M.lookup (RHId 1) rhs of
      Just (_, RHSessionConnected {storePath}) -> pure $ desktopHostFiles </> storePath </> remoteFilesFolder
      _ -> fail "Host session 1 should be started"
    let text = "a long message text"
        writeEncrypted name s = do
          let path = tmpFile desktop name
          WFResult (CFArgs key nonce) <- chatWriteFile (chatController desktop) path s
          pure (path, "key=" <> strString key <> " nonce=" <> strString nonce)
        strString x = LB.unpack $ LB.fromStrict $ strEncodeBytes x
    (path1, args1) <- writeEncrypted "message.md" text
    desktop ##> ("/store remote file 1 " <> args1 <> " " <> path1)
    desktop <## "file message.md stored on remote host 1"
    B.readFile (mobileFiles </> "message.md") `shouldReturn` text
    doesFileExist (desktopHostStore </> "message.md") `shouldReturn` False
    doesFileExist path1 `shouldReturn` False
    (path2, args2) <- writeEncrypted "message_1.md" text
    desktop ##> ("/store remote file 1 encrypt=on " <> args2 <> " " <> path2)
    desktop <## "file message_1.md stored on remote host 1"
    Just (CFArgs key nonce) <- J.decode . LB.pack <$> getTermLine desktop
    chatReadFile (mobileFiles </> "message_1.md") (strEncodeBytes key) (strEncodeBytes nonce) `shouldReturn` Right (LB.fromStrict text)
    chatReadFile (desktopHostStore </> "message_1.md") (strEncodeBytes key) (strEncodeBytes nonce) `shouldReturn` Right (LB.fromStrict text)
    doesFileExist path2 `shouldReturn` False
    let large = B.replicate (1024 * 1024 + 1) 97
    (path3, args3) <- writeEncrypted "large.md" large
    desktop ##> ("/store remote file 1 " <> args3 <> " " <> path3)
    desktop <## "file large.md stored on remote host 1"
    B.readFile (mobileFiles </> "large.md") `shouldReturn` large
    doesFileExist (desktopHostStore </> "large.md") `shouldReturn` False
    stopMobile mobile desktop

-- * Core model

remoteObservationTest :: HasCallStack => TestParams -> IO ()
remoteObservationTest =
  testChat3 aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    let call = DCSubsTotal $ S.singleton 1
        callJSON t = J.toJSON [ACallValue call t]
    observation@RemoteObservation {observers, pendingValues} <- RemoteObservation <$> newTVarIO (Just M.empty) <*> TM.emptyIO
    let observe = observeCall (chatController alice) observation $ ADataCall call
        getObserver = readTVarIO observers >>= maybe (fail "The call should be observed") pure . (M.lookup (ADataCall call) =<<)
    observe `shouldReturn` True
    observe `shouldReturn` False
    length <$> handleGet 1000000 pendingValues `shouldReturn` 1
    connectUsers alice bob
    connectUsers alice cath
    t <- agentSubsTotal alice
    ssActive (subs t) `shouldBe` 2
    (J.toJSON . M.elems <$> readTVarIO pendingValues) `shouldEventuallyReturn` callJSON t
    J.toJSON <$> handleGet 1000000 pendingValues `shouldReturn` callJSON t
    length <$> handleGet 100000 pendingValues `shouldReturn` 0
    observer <- getObserver
    E.throwTo (asyncThreadId observer) $ userError "observer test"
    J.toJSON <$> handleGet 3000000 pendingValues `shouldReturn` callJSON t
    asyncThreadId <$> getObserver `shouldReturn` asyncThreadId observer
    cancel observer
    fmap M.keys <$> readTVarIO observers `shouldReturn` Just []
    observe `shouldReturn` True
    J.toJSON <$> handleGet 1000000 pendingValues `shouldReturn` callJSON t
    dropCall observation $ ADataCall call
    fmap M.keys <$> readTVarIO observers `shouldReturn` Just []
    alice ##> "/d bob"
    alice <## "bob: contact is deleted"
    bob <## "alice (Alice) deleted contact with you"
    length <$> handleGet 1000000 pendingValues `shouldReturn` 0
    stopObservers observation
    observe `shouldReturn` False

remoteUpdateBytesTest :: IO ()
remoteUpdateBytesTest =
  forM_ [False, True] $ \compression -> do
    rc <- testRemoteCrypto
    (idPubKey, _) <- atomically . C.generateKeyPair =<< C.newRandom
    (sessPubKey, _) <- atomically . C.generateKeyPair =<< C.newRandom
    let desktopCrypto = rc {sessionCode = "0123456789abcdef0123456789abcdef", compression}
        phoneCrypto = desktopCrypto {signatures = RSVerify {idPubKey, sessPubKey}}
    pollBytes <- bodyBytes desktopCrypto $ J.encode $ RCGet 10000000
    updateBytes <- bodyBytes phoneCrypto $ J.encode $ RRUpdate [ACallValue (DCSubsTotal $ S.fromList [1, 2]) (SubsTotal (SMPServerSubs 120 3) True)]
    putStrLn $ "remote update bytes, compression " <> show compression <> ": poll " <> show pollBytes <> ", update " <> show updateBytes
    pollBytes `shouldSatisfy` (<= 512)
    updateBytes `shouldSatisfy` (<= 512)
  where
    bodyBytes rc s = do
      (corrId, cmdKN, _) <- atomically $ getRemoteSndKeys rc
      Right b <- runExceptT $ encryptEncodeHTTP2Body corrId cmdKN rc s
      pure $ LB.length $ toLazyByteString b

remoteModelSubsTotalTest :: HasCallStack => ((Bool, Bool), TestParams) -> IO ()
remoteModelSubsTotalTest = testRemote4 $ \compress mobile desktop bob cath -> do
  startWithModel desktop
  mobile ##> "/create user alisa"
  showActiveUser mobile "alisa"
  connectUsers mobile bob
  mobile ##> "/hide user my_password"
  mobile <## "current user alisa:"
  mobile <## "messages are hidden (use /tail to view)"
  mobile <## "profile is hidden"
  mobile ##> "/user alice"
  showActiveUser mobile "alice (Alice)"
  connectUsers mobile cath
  cellShows Nothing desktop 0
  startRemote compress mobile desktop
  cellShows (Just 1) mobile 1
  observedCalls mobile desktop `shouldEventuallyReturn` subsTotalCalls [1]
  contactBob desktop bob
  cellShows (Just 1) mobile 2
  desktop ##> "/switch remote host local"
  desktop <## "Using local profile"
  cellShows Nothing desktop 0
  observedCalls mobile desktop `shouldReturn` subsTotalCalls [1]
  desktop ##> "/switch remote host 1"
  desktop <## "Using remote host 1 (Mobile)"
  cellShows (Just 1) mobile 2
  observedCalls mobile desktop `shouldReturn` subsTotalCalls [1]
  desktop ##> "/d bob"
  desktop <## "bob: contact is deleted"
  bob <## "alice (Alice) deleted contact with you"
  cellShows (Just 1) mobile 1
  desktop ##> "/user alisa my_password"
  showActiveUser desktop "alisa"
  cellShows (Just 1) mobile 2
  observedCalls mobile desktop `shouldEventuallyReturn` subsTotalCalls [1, 2]
  desktop ##> "/user alice"
  showActiveUser desktop "alice (Alice)"
  cellShows (Just 1) mobile 1
  observedCalls mobile desktop `shouldEventuallyReturn` subsTotalCalls [1]
  stopMobile mobile desktop
  cellShows Nothing desktop 0

remoteModelNoProfileTest :: HasCallStack => ((Bool, Bool), TestParams) -> IO ()
remoteModelNoProfileTest = testRemote3 $ \compress mobile desktop bob -> do
  connectUsers mobile bob
  desktop ##> "/_delete user 1 del_smp=off"
  desktop <## "ok"
  startWithModel desktop
  (fmap fst <$> modelSubsTotal) `shouldEventuallyReturn` Just Nothing
  startRemote compress mobile desktop
  cellShows (Just 1) mobile 1
  stopMobile mobile desktop
  (fmap fst <$> modelSubsTotal) `shouldEventuallyReturn` Just Nothing

remoteModelRefusedObservationTest :: HasCallStack => ((Bool, Bool), TestParams) -> IO ()
remoteModelRefusedObservationTest = testRemote3 $ \compress mobile desktop bob -> do
  connectUsers mobile bob
  startWithModel desktop
  startRemote compress mobile desktop
  cellShows (Just 1) mobile 1
  observedCalls mobile desktop `shouldEventuallyReturn` subsTotalCalls [1]
  M.lookup (RHId 1) <$> readTVarIO (Controller.remoteHostSessions $ chatController desktop) >>= \case
    Just (_, RHSessionConnected {rhClient = RemoteHostClient {callReplicas}}) -> atomically $ TM.delete (ADataCall DCHiddenUsers) callReplicas
    _ -> fail "Host session 1 should be started"
  desktop <## "remote host 1 stopped"
  mobile <## "remote controller stopped"
  cellShows Nothing desktop 0
  observedCalls mobile desktop `shouldReturn` ([], [])

remoteModelNoPollTest :: HasCallStack => ((Bool, Bool), TestParams) -> IO ()
remoteModelNoPollTest = testRemote3 $ \compress mobile desktop bob -> do
  startWithModel desktop
  startRemote compress mobile desktop
  contactBob desktop bob
  cellShows (Just 1) mobile 1
  M.lookup (RHId 1) <$> readTVarIO (Controller.remoteHostSessions $ chatController desktop) >>= \case
    Just (_, RHSessionConnected {updatesAction}) -> cancel updatesAction
    _ -> fail "Host session 1 should be started"
  threadDelay 11000000
  forM_ [1 .. 20 :: Int] $ \i -> do
    bob #> ("@alice message " <> show i)
    desktop <# ("bob> message " <> show i)
  desktop ##> "/ad"
  _ <- getContactLink desktop True
  t <- agentSubsTotal mobile
  ssActive (subs t) `shouldBe` 2
  RemoteObservation {pendingValues} <- phoneObservation mobile
  (J.toJSON . M.elems <$> readTVarIO pendingValues) `shouldEventuallyReturn` J.toJSON [ACallValue (DCSubsTotal $ S.singleton 1) t]
  fmap (ssActive . subs . snd) <$> modelSubsTotal `shouldReturn` Just 1
  stopMobile mobile desktop

remoteModelLatencyTest :: HasCallStack => ((Bool, Bool), TestParams) -> IO ()
remoteModelLatencyTest = testRemote4 $ \compress mobile desktop bob cath -> do
  mobile ##> "/create user alisa"
  showActiveUser mobile "alisa"
  connectUsers mobile bob
  mobile ##> "/hide user my_password"
  mobile <## "current user alisa:"
  mobile <## "messages are hidden (use /tail to view)"
  mobile <## "profile is hidden"
  mobile ##> "/user alice"
  showActiveUser mobile "alice (Alice)"
  connectUsers mobile cath
  startWithModel desktop
  startRemote compress mobile desktop
  connected <- getMonotonicTime
  sessionStart <- subtract connected <$> cellSettled (Just 1) mobile
  observedCalls mobile desktop `shouldEventuallyReturn` subsTotalCalls [1]
  let userPrivacy messagesLine profileLine = do
        mobile <## "user alisa:"
        mobile <## messagesLine
        mobile <## profileLine
      addressCommand i
        | odd i = ("/ad", void $ getContactLink mobile True)
        | otherwise = ("/da", mobile <## "Your chat address is deleted - accepted contacts will remain connected." >> mobile <## "To create a new chat address use /ad")
  cold <- forM [1 .. 20 :: Int] $ \i -> do
    threadDelay 1000000
    if odd i
      then changeLatency mobile "/_unhide user 2 \"my_password\"" $ userPrivacy "messages are shown" "profile is visible"
      else changeLatency mobile "/_hide user 2 \"my_password\"" $ userPrivacy "messages are hidden (use /tail to view)" "profile is hidden"
  warm <- forM [1 .. 20 :: Int] $ \i -> do
    threadDelay 1000000
    uncurry (changeLatency mobile) $ addressCommand i
  threadDelay 1000000
  burst <- burstToCell mobile $ map addressCommand [1 .. 21 :: Int]
  switches <- forM [1 .. 20 :: Int] $ \i -> do
    let (cmd, answer, hostId_, cc) = if odd i then ("/switch remote host local", "Using local profile", Nothing, desktop) else ("/switch remote host 1", "Using remote host 1 (Mobile)", Just 1, mobile)
    t0 <- getMonotonicTime
    desktop `send` cmd
    t1 <- cellSettled hostId_ cc
    desktop <## cmd
    desktop <## answer
    pure $ t1 - t0
  observedCalls mobile desktop `shouldReturn` subsTotalCalls [1]
  putStrLn $ "remote cell latency, ms: session start " <> showMs sessionStart <> "; a change after a quiet second, cold, a new observation: " <> latencyStats cold <> "; warm, an observed call: " <> latencyStats warm <> "; " <> burst <> "; a zone switch: " <> latencyStats switches
  stopMobile mobile desktop

cellShows :: HasCallStack => Maybe Int64 -> TestCC -> Int -> Expectation
cellShows hostId_ cc n = ((\t c -> (ssActive $ subs t, c == Just (hostId_, t))) <$> agentSubsTotal cc <*> modelSubsTotal) `shouldEventuallyReturn` (n, True)

observedCalls :: TestCC -> TestCC -> IO ([ADataCall], [ADataCall])
observedCalls mobile desktop = (,) <$> phoneCalls <*> desktopCalls
  where
    phoneCalls =
      readTVarIO (Controller.remoteCtrlSession $ chatController mobile) >>= \case
        Just (_, Controller.RCSessionConnected {Controller.observation = RemoteObservation {observers}}) -> maybe [] M.keys <$> readTVarIO observers
        _ -> pure []
    desktopCalls =
      M.lookup (RHId 1) <$> readTVarIO (Controller.remoteHostSessions $ chatController desktop) >>= \case
        Just (_, RHSessionConnected {rhClient = RemoteHostClient {callReplicas}}) -> M.keys <$> readTVarIO callReplicas
        _ -> pure []

subsTotalCalls :: [Int64] -> ([ADataCall], [ADataCall])
subsTotalCalls userIds = (calls, calls)
  where
    calls = [ADataCall DCActiveUser, ADataCall DCHiddenUsers, ADataCall $ DCSubsTotal $ S.fromList userIds]

phoneObservation :: TestCC -> IO RemoteObservation
phoneObservation mobile =
  readTVarIO (Controller.remoteCtrlSession $ chatController mobile) >>= \case
    Just (_, Controller.RCSessionConnected {Controller.observation}) -> pure observation
    _ -> fail "Remote controller session should be connected"

localSubsTotal :: TestCC -> IO SubsTotal
localSubsTotal TestCC {chatController = cc} = atomically $ callLocal cc DCActiveUser >>= currentSubsTotal cc

cellSettled :: Maybe Int64 -> TestCC -> IO Double
cellSettled hostId_ cc = timeout 10000000 settle >>= maybe (fail "The cell should show the zone's totals in 10 seconds") pure
  where
    settle = do
      t <- getMonotonicTime
      v <- localSubsTotal cc
      c <- modelSubsTotal
      if c == Just (hostId_, v) then pure t else threadDelay 100 >> settle

changeLatency :: HasCallStack => TestCC -> String -> IO () -> IO Double
changeLatency mobile cmd output = do
  v0 <- localSubsTotal mobile
  mobile `send` cmd
  t0 <- timeout 10000000 (changed v0) >>= maybe (fail $ "The phone's totals should change after " <> cmd) pure
  t1 <- cellSettled (Just 1) mobile
  mobile <## cmd
  output
  pure $ t1 - t0
  where
    changed v0 = do
      t <- getMonotonicTime
      v <- localSubsTotal mobile
      if v /= v0 then pure t else threadDelay 100 >> changed v0

burstToCell :: HasCallStack => TestCC -> [(String, IO ())] -> IO String
burstToCell mobile cmds = do
  c0 <- modelSubsTotal >>= maybe (fail "The cell should hold the totals before the burst") pure
  t0 <- getMonotonicTime
  burster <- async $ forM_ cmds (\(cmd, output) -> mobile ##> cmd >> output) >> getMonotonicTime
  (writeTimes, tEnd, tFinal) <- timeout 20000000 (sampleCell burster [(t0, c0)] Nothing) >>= maybe (fail "The cell should show the burst's last change in 20 seconds") pure
  let gaps = zipWith subtract writeTimes (drop 1 writeTimes)
      intervals = if null gaps then "" else ", intervals: min " <> showMs (minimum gaps) <> ", " <> latencyStats gaps
  pure $ "a burst of " <> show (length cmds) <> " changes in " <> showMs (tEnd - t0) <> ": " <> show (length writeTimes) <> " writes to the cell" <> intervals <> ", the last change in the cell " <> showMs (tFinal - tEnd) <> " after the burst"
  where
    sampleCell burster ws tEnd_ = do
      t <- getMonotonicTime
      c_ <- modelSubsTotal
      let ws' = case (c_, ws) of
            (Just c, (_, c') : _) | c /= c' -> (t, c) : ws
            _ -> ws
      tEnd_' <- maybe (poll burster >>= traverse (either throwIO pure)) (pure . Just) tEnd_
      v <- localSubsTotal mobile
      case tEnd_' of
        Just tEnd | c_ == Just (Just 1, v) -> pure (map fst $ drop 1 $ reverse ws', tEnd, t)
        _ -> threadDelay 100 >> sampleCell burster ws' tEnd_'

latencyStats :: [Double] -> String
latencyStats ts = "median " <> showMs median <> ", p95 " <> showMs (sorted !! (ceiling (0.95 * fromIntegral n :: Double) - 1)) <> ", max " <> showMs (sorted !! (n - 1))
  where
    sorted = sort ts
    n = length sorted
    median = (sorted !! ((n - 1) `div` 2) + sorted !! (n `div` 2)) / 2

showMs :: Double -> String
showMs t = showFFloat (Just 1) (t * 1000) ""

-- * Utils

testRemote :: HasCallStack => (String -> TestCC -> TestCC -> IO()) -> ((Bool, Bool), TestParams) -> IO ()
testRemote test ((mobileCompression, desktopCompression), ps) =
  withNewTestChatCfg ps testCfg {remoteCompression = mobileCompression} "mobile" aliceProfile $ \mobile ->
    withNewTestChatCfg ps testCfg {remoteCompression = desktopCompression} "desktop" aliceDesktopProfile $ \desktop ->
      let compress = " (" <> (if mobileCompression && desktopCompression then "with" else "no") <> " compression)"
       in test compress mobile desktop
  

testRemote3 :: HasCallStack => (String -> TestCC -> TestCC -> TestCC -> IO()) -> ((Bool, Bool), TestParams) -> IO ()
testRemote3 test ps =
  testRemote
    (\compress mobile desktop -> withNewTestChat (snd ps) "bob" bobProfile $ test compress mobile desktop)
    ps

testRemote4 :: HasCallStack => (String -> TestCC -> TestCC -> TestCC -> TestCC -> IO()) -> ((Bool, Bool), TestParams) -> IO ()
testRemote4 test ps =
  testRemote3
    (\compress mobile desktop bob -> withNewTestChat (snd ps) "cath" cathProfile $ test compress mobile desktop bob)
    ps

startRemote :: String -> TestCC -> TestCC -> IO ()
startRemote compress mobile desktop = do
  desktop ##> "/set device name My desktop"
  desktop <## "ok"
  mobile ##> "/set device name Mobile"
  mobile <## "ok"
  desktop ##> "/start remote host new"
  desktop <##. "new remote host started on "
  (_, inv) <- getRemoteInvitation desktop
  mobile ##> ("/connect remote ctrl " <> inv)
  mobile <## ("connecting new remote controller: My desktop, v" <> versionNumber)
  desktop <## "new remote host connecting"
  mobile <## "new remote controller connected"
  verifyRemoteCtrl mobile desktop
  mobile <## ("remote controller 1 session started with My desktop" <> compress)
  desktop <## "new remote host 1 added: Mobile"
  desktop <## ("remote host 1 connected" <> compress)

startRemoteStored :: String -> TestCC -> TestCC -> IO ()
startRemoteStored compress mobile desktop = do
  desktop ##> "/start remote host 1"
  desktop <##. "remote host 1 started on "
  (_, inv) <- getRemoteInvitation desktop
  mobile ##> ("/connect remote ctrl " <> inv)
  mobile <## ("connecting remote controller 1: My desktop, v" <> versionNumber)
  desktop <## "remote host 1 connecting"
  mobile <## "remote controller 1 connected"
  verifyRemoteCtrl mobile desktop
  mobile <## ("remote controller 1 session started with My desktop" <> compress)
  desktop <## ("remote host 1 connected" <> compress)

startRemoteDiscover :: String -> TestCC -> TestCC -> IO ()
startRemoteDiscover compress mobile desktop = do
  desktop ##> "/start remote host 1 multicast=on"
  desktop <##. "remote host 1 started on "
  void $ getRemoteInvitation desktop -- will use multicast instead
  mobile ##> "/find remote ctrl"
  mobile <## "ok"
  mobile <## ("remote controller 1 found: My desktop, v" <> versionNumber)
  mobile <## "use /confirm remote ctrl 1 to connect"
  mobile ##> "/confirm remote ctrl 1"

  mobile <## ("connecting remote controller 1: My desktop, v" <> versionNumber)
  desktop <## "remote host 1 connecting"
  mobile <## "remote controller 1 connected"
  verifyRemoteCtrl mobile desktop
  mobile <## ("remote controller 1 session started with My desktop" <> compress)
  desktop <## ("remote host 1 connected" <> compress)

getRemoteInvitation :: HasCallStack => TestCC -> IO ([String], String)
getRemoteInvitation desktop = do
  addrs <- getTermLine desktop >>= \case
    "Remote session invitation:" -> pure []
    l -> evaluate (words $ dropStrPrefix "other addresses: " l) <* desktop <## "Remote session invitation:"
  (addrs,) <$> getTermLine desktop

verifyRemoteCtrl :: TestCC -> TestCC -> IO ()
verifyRemoteCtrl mobile desktop = do
  desktop <## "Compare session code with host:"
  sessId <- getTermLine desktop
  mobile <## "Compare session code with controller and use:"
  mobile <## ("/verify remote ctrl " <> sessId)
  mobile ##> ("/verify remote ctrl " <> sessId)

contactBob :: TestCC -> TestCC -> IO ()
contactBob desktop bob = do
  logNote "exchanging contacts"
  bob ##> "/c"
  inv' <- getInvitation bob
  desktop ##> ("/c " <> inv')
  desktop <## "confirmation sent!"
  concurrently_
    (desktop <## "bob (Bob): contact is connected")
    (bob <## "alice (Alice): contact is connected")

stopDesktop :: HasCallStack => TestCC -> TestCC -> IO ()
stopDesktop mobile desktop = do
  logWarn "stopping via desktop"
  desktop ##> "/stop remote host 1"
  desktop <## "ok"
  eventually 3 $ mobile <## "remote controller stopped"

stopMobile :: HasCallStack => TestCC -> TestCC -> IO ()
stopMobile mobile desktop = do
  logWarn "stopping via mobile"
  mobile ##> "/stop remote ctrl"
  mobile <## "ok"
  eventually 3 $ desktop <## "remote host 1 stopped"

-- | Run action with extended timeout
eventually :: Int -> IO a -> IO a
eventually retries action =
  tryAny action >>= \case
    -- TODO: only catch timeouts
    Left err | retries == 0 -> throwIO err
    Left _ -> eventually (retries - 1) action
    Right r -> pure r

newtype TestBody = TestBody (IORef [B.ByteString])

instance HTTP2BodyChunk TestBody where
  getBodyChunk (TestBody chunks) = atomicModifyIORef' chunks $ \case
    c : cs -> (cs, c)
    [] -> ([], "")
  getBodySize _ = Nothing

testRemoteCrypto :: IO RemoteCrypto
testRemoteCrypto = do
  drg <- C.newRandom
  (_, idPrivKey) <- atomically $ C.generateKeyPair drg
  (_, sessPrivKey) <- atomically $ C.generateKeyPair drg
  let (chainKey, _) = C.sbcInit "" ("secret" :: B.ByteString)
  chainKeys <- TSbChainKeys <$> newTVarIO chainKey <*> newTVarIO chainKey
  sndCounter <- newTVarIO 0
  rcvCounter <- newTVarIO 0
  skippedKeys <- TM.emptyIO
  pure RemoteCrypto {sessionCode = "", sndCounter, rcvCounter, chainKeys, skippedKeys, signatures = RSSign {idPrivKey, sessPrivKey}, compression = True}

parseDecryptChunks :: Int -> RemoteCrypto -> IORef [B.ByteString] -> IO (Either RemoteProtocolError ())
parseDecryptChunks maxSize rc chunks = do
  body <- getHTTP2Body (TestBody chunks) 0
  runExceptT . void $ parseDecryptHTTP2Body maxSize rc (TestBody chunks) body
