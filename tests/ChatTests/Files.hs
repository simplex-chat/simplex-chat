{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PostfixOperators #-}
{-# OPTIONS_GHC -fno-warn-ambiguous-fields #-}

module ChatTests.Files where

import ChatClient
import ChatTests.DBUtils
import ChatTests.Groups (agentSendBody, contactAgentConnId, itemSharedMsgId, relayConnIdToMember)
import ChatTests.Profiles (addTestBadge, futureDate, issueTestBadge, issueTestBadgeType, sendAddressRequest, testBadgeKeys)
import ChatTests.Utils
import Codec.Picture.Png (encodePng)
import Control.Concurrent (isEmptyMVar, newEmptyMVar, putMVar, readMVar, threadDelay, tryPutMVar)
import Control.Concurrent.Async (concurrently_)
import Control.Concurrent.STM (TVar, atomically, check, modifyTVar', newTVarIO, readTVar, readTVarIO, writeTVar)
import Control.Logger.Simple
import Control.Monad (forM_, forever, void, when)
import Control.Monad.Except (runExceptT)
import Control.Monad.Reader (runReaderT)
import qualified Data.Aeson as J
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy.Char8 as LB
import Data.Int (Int64)
import qualified Data.Text as T
import Network.HTTP.Types.URI (urlEncode)
import Data.Time.Clock (addUTCTime, getCurrentTime, nominalDay)
import GHC.IO.Handle.Internals (withHandle_)
import Simplex.Chat (defaultChatConfig)
import Simplex.Chat.Badges (BadgeStatus (..), BadgeType (..), FileSizeLimits (..), ProofPresHeader (..), badgeProof, defaultFileSizeLimits)
import Simplex.Chat.Controller (ChatCommand (APIGetChat), ChatConfig (..), ChatController (measureMediaSizes, rcvFiles), ChatEvent (CEvtChatItemUpdated, CEvtNewChatItems, CEvtRcvFileComplete, CEvtRcvFileDescrReady), ChatHooks (..), ChatPagination (CPLast), ChatResponse (CRApiChat, CRChatItemUpdated, CRNewChatItems), defaultChatHooks)
import Simplex.Chat.Core (sendChatCmdStr)
import MediaSandboxTests (be, bytesReader, gradient, jpegOfSize, jpegWithExif, readerInput)
import Simplex.Chat.Library.Commands (execChatCommand', fixedImagePreview)
import Simplex.Chat.Library.Internal (badgeProofStatus, closeFileHandle, encodeConnInfo, getFileHandle, mediaLimits, pictureMedia, roundedFDCount, sendDirectContactMessage)
import Simplex.Chat.Markdown (parseMaybeMarkdownList)
import Simplex.Chat.Messages (AChat (..), AChatItem (..), AChatItemUpdate (..), CChatItem (..), CIFile (..), CIMedia (..), CIMediaSize (..), CIQuote (CIQuote, content, formattedText), Chat (..), ChatItem (..), ChatRef (..), ChatType (..), SndMessage (SndMessage, sharedMsgId))
import Simplex.Chat.Messages.CIContent (MsgDirectionI, ciMsgContent)
import Simplex.Chat.Mobile.File
import Simplex.Chat.Options (ChatOpts (..), CoreChatOpts (maintenance))
import Simplex.Chat.Protocol (ChatMessage (ChatMessage), ChatMsgEvent (BFileChunk, XContact, XMsgNew, XMsgUpdate), FileChunk (FileChunk), MsgContainer (file), MsgContent (MCFile, MCImage, MCText), MsgEncodingI, MsgPriority (MPNormal), chatMsgToBody, mcSimple, supportedChatVRange)
import Simplex.Chat.Types (ContactId, FileInvitation (FileInvitation), ImageData (..), InlineFileMode (..), SharedMsgId (..), XContactId (..))
import Simplex.FileTransfer.Server.Env (XFTPServerConfig (..), XFTPStoreConfig (..))
import Simplex.Messaging.Agent.Env.SQLite (AgentConfig (..))
import Simplex.Messaging.Agent.Protocol (ConnId)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Messaging.Crypto.BBS (BBSPublicKey, bbsKeyGen)
import Simplex.Messaging.Crypto.File (CryptoFile (..), CryptoFileArgs (..))
import Simplex.Messaging.Encoding.String
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist, getFileSize)
import System.FilePath ((</>))
import System.IO (IOMode (..), hClose)
import System.Timeout (timeout)
import Test.Hspec hiding (it)

chatFileTests :: SpecWith TestParams
chatFileTests = do
  describe "messages with files" $ do
    it "send and receive message with file" runTestMessageWithFile
    it "send and receive image" testSendImage
    it "send image with generated preview" testSendImagePreview
    it "forward image with a preview within the limits of pictures from others" testForwardImagePreview
    it "sender marking chat item deleted cancels file" testSenderMarkItemDeleted
    it "files folder: send and receive image" testFilesFoldersSendImage
    it "files folder: sender deleted file" testFilesFoldersImageSndDelete -- TODO add test deleting during upload
    it "files folder: recipient deleted file" testFilesFoldersImageRcvDelete -- TODO add test deleting during download
    it "send and receive image with text and quote" testSendImageWithTextAndQuote
    it "image reply to voice message has quote parsed from its full text" testImageReplyToVoiceMessage
    it "send and receive image to group" testGroupSendImage
    it "send and receive image with text and quote to group" testGroupSendImageWithTextAndQuote
    it "image of another file type in group gets the image extension" testGroupImageOfOtherFileType
    it "ignore update of a file message to an image of another file type" testUpdateFileToImage
    it "ignore update of a group file message to an image of another file type" testGroupUpdateFileToImage
  describe "batch send messages with files" $ do
    it "with files folder: send multiple files to contact" testSendMultiFilesDirect
    it "with files folder: send multiple files to group" testSendMultiFilesGroup
  describe "file transfer over XFTP" $ do
    it "round file description count" $ const testXFTPRoundFDCount
    it "send and receive file" testXFTPFileTransfer
    it "send and receive locally encrypted files" testXFTPFileTransferEncrypted
    it "send and receive file, accepting after upload" testXFTPAcceptAfterUpload
    it "send and receive file in group" testXFTPGroupFileTransfer
    it "delete uploaded file" testXFTPDeleteUploadedFile
    it "delete uploaded file in group" testXFTPDeleteUploadedFileGroup
    it "delete agent file after upload error" testXFTPUploadErrorDeletesAgentFile
    it "delete agent file when contact is deleted during upload" testXFTPContactDeletedDuringUpload
    it "delete agent file when item is marked deleted during upload" testXFTPMarkDeletedDuringUpload
    it "delete agent file when file user is missing during upload" testXFTPMissingUserDuringUpload
    it "complete upload before chat is suspended" testXFTPSuspendDuringUpload
    it "record upload: send text" testXFTPRecordSendText
    it "record upload: send file" testXFTPRecordSendFile
    it "record upload: send group file" testXFTPRecordSendGroupFile
    it "record upload: complete" testXFTPRecordUploadComplete
    it "record upload: error" testXFTPRecordUploadError
    it "record upload: cancel" testXFTPRecordCancel
    it "record upload: delete" testXFTPRecordDelete
    it "show agent file error without file ID" testXFTPAgentErrorWithoutFileId
    it "with relative paths: send and receive file" testXFTPWithRelativePaths
    it "continue receiving file after restart" testXFTPContinueRcv
    it "receive file marked to receive on chat start" testXFTPMarkToReceive
    it "receive file whose description was redelivered after chat stop" testXFTPRedeliveredDescription
    it "error receiving file" testXFTPRcvError
    it "receive accepted file whose description was redelivered after chat stop" testXFTPRedeliveredDescriptionAccepted
    it "cancel receiving file, repeat receive" testXFTPCancelRcvRepeat
    it "cancel receiving file before accepting it" testXFTPCancelNotAccepted
    it "receiving file from unknown relays resets it, the event has the previous item" testXFTPRcvRelaysNotApproved
    it "should accept file automatically with CLI option" testAutoAcceptFile
    it "should prohibit file transfers in groups based on preference" testProhibitFiles
  describe "file transfer over XFTP without chat items" $ do
    it "send and receive small standalone file" testXFTPStandaloneSmall
    it "send and receive small standalone file with extra information" testXFTPStandaloneSmallInfo
    it "send and receive large standalone file" testXFTPStandaloneLarge
    it "send and receive large standalone file with extra information" testXFTPStandaloneLargeInfo
    it "send and receive large standalone file using relative paths" testXFTPStandaloneRelativePaths
    it "removes sent file from server" testXFTPStandaloneCancelSnd
    it "removes received temporary files" testXFTPStandaloneCancelRcv
  describe "send larger files with badges" $ do
    it "send and receive file with badge proof" testXFTPFileBadgeProof
    it "send and receive file with badge proof in group" testXFTPGroupFileBadgeProof
    it "file above the limit without badge proof is not accepted" testXFTPFileNoBadgeProof
    it "file above the limit the badge allows is not accepted" testXFTPFileBadgeAboveLimit
    it "sending file above the limit the badge allows fails" testXFTPSndFileBadgeLimit
    it "sending file with a badge expired past the send grace fails" testXFTPSndFileBadgeGrace
    it "file proof is rejected under another binding, size or expired badge" testFileBadgeProofStatus
  describe "file handles" $ do
    it "should stop closing a file at its time limit" testCloseFileTimeLimit
  describe "media sizes" $ do
    it "image, video and link items have their preview's size; an image has its file's size when sent, forwarded or received" testMediaSizes
    it "encrypted image files have their size from their first 16 KB, in their orientation" testMediaSizesEncrypted
    it "an image file received in SMP chunks has its size when its last chunk is saved" testMediaSizeSMPFile
    it "a size beyond the file's first 16 KB keeps the preview's size, and a bad preview or one whose bytes are not of its data URI's type has none" testMediaSizeKeptOrNone
    it "a WebP file over 16 KB has its size from its first 16 KB" testMediaSizeWebP
    it "an edit that replaces a link preview gives the item the new preview's size, and a priority update without measuring keeps it" testMediaSizeEdited
    it "a group edit that replaces a link preview gives the item the new preview's size for its sender and members, and a priority update or a text edit without measuring keeps it" testMediaSizeGroupEdited
    it "an edit of an image's caption or preview keeps its file's size on both sides without reading the file again, also without measuring, and an edit into a text leaves no size" testMediaSizeCaptionEdited
    it "a contact request whose message is replaced gives its item the new preview's size, and one whose text alone is replaced without measuring keeps it" testMediaSizeRequestUpdated
    it "the welcome message of an address has its preview's size" testMediaSizeWelcome
    it "note folder items have their picture's size, also after an edit, and a text edit without measuring keeps it" testMediaSizesNotes
    it "nothing is measured without the opt-in, and loading a chat measures nothing" testMediaSizesOff
    it "the start command opts in to measuring" testMediaSizesOptIn
    it "a size read past its time limit has no size" $ const testMediaSizeTimeLimits
    it "media sizes recorded for the apps" testMediaSizesFixtures

runTestMessageWithFile :: HasCallStack => TestParams -> IO ()
runTestMessageWithFile = testChat2 aliceProfile bobProfile $ \alice bob -> withXFTPServer alice $ do
  connectUsers alice bob
  let testJpg = tmpFile bob "test.jpg"

  alice ##> "/_send @2 json [{\"filePath\": \"./tests/fixtures/test.jpg\", \"msgContent\": {\"type\": \"file\", \"text\": \"hi, sending a file\"}}]"
  alice <# "@bob hi, sending a file"
  alice <# "/f @bob ./tests/fixtures/test.jpg"
  alice <## "use /fc 1 to cancel sending"
  bob <# "alice> hi, sending a file"
  bob <# "alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
  bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
  alice <## "completed uploading file 1 (test.jpg) for bob"

  bob ##> ("/fr 1 " <> tmpDir bob)
  bob
    <### [ ConsoleString $ "saving file 1 from alice to " <> testJpg,
           "started receiving file 1 (test.jpg) from alice"
         ]
  bob <## "completed receiving file 1 (test.jpg) from alice"
  bob #> "@alice received"
  alice <# "bob> received"

  src <- B.readFile "./tests/fixtures/test.jpg"
  dest <- B.readFile testJpg
  dest `shouldBe` src

  alice #$> ("/_get chat @2 count=100", chatF, chatFeaturesF <> [((1, "hi, sending a file"), Just "./tests/fixtures/test.jpg"), ((0, "received"), Nothing)])
  alice ##> "/_get content types @2"
  alice <## "Chat content types: file, text"
  alice #$> ("/_get chat @2 content=file count=100", chatF, [((1, "hi, sending a file"), Just "./tests/fixtures/test.jpg")])

  bob #$> ("/_get chat @2 count=100", chatF, chatFeaturesF <> [((0, "hi, sending a file"), Just testJpg), ((1, "received"), Nothing)])
  bob ##> "/_get content types @2"
  bob <## "Chat content types: file, text"
  bob #$> ("/_get chat @2 content=file count=100", chatF, [((0, "hi, sending a file"), Just testJpg)])

  -- Test file with link in text - should appear in both file and link filters
  alice ##> "/_send @2 json [{\"filePath\": \"./tests/fixtures/test.pdf\", \"msgContent\": {\"type\": \"file\", \"text\": \"check https://example.com for docs\"}}]"
  alice <# "@bob check https://example.com for docs"
  alice <# "/f @bob ./tests/fixtures/test.pdf"
  alice <## "use /fc 2 to cancel sending"
  bob <# "alice> check https://example.com for docs"
  bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
  bob <## "use /fr 2 [<dir>/ | <path>] to receive it"
  alice <## "completed uploading file 2 (test.pdf) for bob"

  alice ##> "/_get content types @2"
  alice <## "Chat content types: file, text"
  alice #$> ("/_get chat @2 content=file count=100", chatF, [((1, "hi, sending a file"), Just "./tests/fixtures/test.jpg"), ((1, "check https://example.com for docs"), Just "./tests/fixtures/test.pdf")])
  alice #$> ("/_get chat @2 content=link count=100", chatF, [((1, "check https://example.com for docs"), Just "./tests/fixtures/test.pdf")])

  bob ##> "/_get content types @2"
  bob <## "Chat content types: file, text"
  bob #$> ("/_get chat @2 content=file count=100", chatF, [((0, "hi, sending a file"), Just testJpg), ((0, "check https://example.com for docs"), Nothing)])
  bob #$> ("/_get chat @2 content=link count=100", chatF, [((0, "check https://example.com for docs"), Nothing)])

testSendImage :: HasCallStack => TestParams -> IO ()
testSendImage =
  testChat2 aliceProfile bobProfile $
    \alice bob -> withXFTPServer alice $ do
      connectUsers alice bob
      let testJpg = tmpFile bob "test.jpg"
      alice ##> "/_send @2 json [{\"filePath\": \"./tests/fixtures/test.jpg\", \"msgContent\": {\"text\":\"\",\"type\":\"image\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\"}}]"
      alice <# "/f @bob ./tests/fixtures/test.jpg"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 1 (test.jpg) for bob"

      bob ##> ("/fr 1 " <> tmpDir bob)
      bob
        <### [ ConsoleString $ "saving file 1 from alice to " <> testJpg,
               "started receiving file 1 (test.jpg) from alice"
             ]
      bob <## "completed receiving file 1 (test.jpg) from alice"

      src <- B.readFile "./tests/fixtures/test.jpg"
      dest <- B.readFile testJpg
      dest `shouldBe` src
      alice #$> ("/_get chat @2 count=100", chatF, chatFeaturesF <> [((1, ""), Just "./tests/fixtures/test.jpg")])
      bob #$> ("/_get chat @2 count=100", chatF, chatFeaturesF <> [((0, ""), Just testJpg)])
      -- deleting contact without files folder set should not remove file
      bob ##> "/d alice"
      bob <## "alice: contact is deleted"
      alice <## "bob (Bob) deleted contact with you"
      fileExists <- doesFileExist testJpg
      fileExists `shouldBe` True

testSendImagePreview :: HasCallStack => TestParams -> IO ()
testSendImagePreview =
  testChat2 aliceProfile bobProfile $
    \alice bob -> withXFTPServer alice $ do
      connectUsers alice bob
      alice ##> "/img @bob ./tests/fixtures/logo.jpg"
      alice <# "/f @bob ./tests/fixtures/logo.jpg"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file logo.jpg (31.3 KiB / 32080 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 1 (logo.jpg) for bob"
      preview <- lastImagePreview bob 2
      T.length preview `shouldSatisfy` (<= 14000)
      preview `shouldSatisfy` ("data:image/jpg;base64," `T.isPrefixOf`)

testForwardImagePreview :: HasCallStack => TestParams -> IO ()
testForwardImagePreview =
  testChat2 aliceProfile bobProfile $
    \alice bob -> withXFTPServer alice $ do
      connectUsers alice bob
      let sent = tmpFile alice "alice" </> "large.jpg"
          received = tmpFile bob "large.jpg"
          ImageData fixed = fixedImagePreview
      createDirectoryIfMissing True $ tmpFile alice "alice"
      B.writeFile sent . jpegOfSize (4321, 4320) =<< B.readFile "./tests/fixtures/logo.jpg"
      alice ##> ("/img @bob " <> sent)
      alice <# ("/f @bob " <> sent)
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file large.jpg (31.3 KiB / 32080 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 1 (large.jpg) for bob"
      preview <- lastImagePreview bob 2
      preview `shouldSatisfy` ("data:image/jpg;base64," `T.isPrefixOf`)
      bob ##> ("/fr 1 " <> tmpDir bob)
      bob
        <### [ ConsoleString $ "saving file 1 from alice to " <> received,
               "started receiving file 1 (large.jpg) from alice"
             ]
      bob <## "completed receiving file 1 (large.jpg) from alice"
      bob ##> "/imgf @alice 1"
      bob <# ("/f @alice " <> received)
      bob <## "use /fc 2 to cancel sending"
      alice <# "bob> sends file large.jpg (31.3 KiB / 32080 bytes)"
      alice <## "use /fr 2 [<dir>/ | <path>] to receive it"
      bob <## "completed uploading file 2 (large.jpg) for alice"
      lastImagePreview alice 2 `shouldReturn` fixed

lastImagePreview :: TestCC -> Int64 -> IO T.Text
lastImagePreview TestCC {chatController = cc} contactId = do
  r <- execChatCommand' (APIGetChat (ChatRef CTDirect contactId Nothing) Nothing (CPLast 1) Nothing) 0 `runReaderT` cc
  case r of
    Right (CRApiChat _ (AChat _ Chat {chatItems = [CChatItem _ ChatItem {content = itemContent}]}) _)
      | Just (MCImage _ (ImageData image)) <- ciMsgContent itemContent -> pure image
    _ -> fail $ "no image item: " <> show r

testSenderMarkItemDeleted :: HasCallStack => TestParams -> IO ()
testSenderMarkItemDeleted =
  testChat2 aliceProfile bobProfile $
    \alice bob -> withXFTPServer alice $ do
      connectUsers alice bob
      alice ##> "/_send @2 json [{\"filePath\": \"./tests/fixtures/test_1MB.pdf\", \"msgContent\": {\"type\": \"text\", \"text\": \"hi, sending a file\"}}]"
      alice <# "@bob hi, sending a file"
      alice <# "/f @bob ./tests/fixtures/test_1MB.pdf"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> hi, sending a file"
      bob <# "alice> sends file test_1MB.pdf (1017.7 KiB / 1042157 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 1 (test_1MB.pdf) for bob"

      alice #$> ("/_delete item @2 " <> itemId 1 <> " broadcast", id, "message marked deleted")
      bob <# "alice> [marked deleted] hi, sending a file"

      bob ##> ("/fr 1 " <> tmpDir bob)
      bob <## "file cancelled: test_1MB.pdf"

      bob ##> "/fs 1"
      bob <## "receiving file 1 (test_1MB.pdf) cancelled"

testFilesFoldersSendImage :: HasCallStack => TestParams -> IO ()
testFilesFoldersSendImage =
  testChat2 aliceProfile bobProfile $
    \alice bob -> withXFTPServer alice $ do
      connectUsers alice bob
      let bobFiles = tmpFile bob "app_files"
      alice #$> ("/_files_folder ./tests/fixtures", id, "ok")
      bob #$> ("/_files_folder " <> bobFiles, id, "ok")
      alice ##> "/_send @2 json [{\"filePath\": \"test.jpg\", \"msgContent\": {\"text\":\"\",\"type\":\"image\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\"}}]"
      alice <# "/f @bob test.jpg"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 1 (test.jpg) for bob"

      bob ##> "/fr 1"
      bob
        <### [ "saving file 1 from alice to test.jpg",
               "started receiving file 1 (test.jpg) from alice"
             ]
      bob <## "completed receiving file 1 (test.jpg) from alice"

      src <- B.readFile "./tests/fixtures/test.jpg"
      dest <- B.readFile (bobFiles </> "test.jpg")
      dest `shouldBe` src
      alice #$> ("/_get chat @2 count=100", chatF, chatFeaturesF <> [((1, ""), Just "test.jpg")])
      bob #$> ("/_get chat @2 count=100", chatF, chatFeaturesF <> [((0, ""), Just "test.jpg")])
      -- deleting contact with files folder set should remove file
      checkActionDeletesFile (bobFiles </> "test.jpg") $ do
        bob ##> "/d alice"
        bob <## "alice: contact is deleted"
        alice <## "bob (Bob) deleted contact with you"

testGroupImageOfOtherFileType :: HasCallStack => TestParams -> IO ()
testGroupImageOfOtherFileType =
  testChat2 aliceProfile bobProfile $
    \alice bob -> withXFTPServer alice $ do
      createGroup2 "team" alice bob
      alice ##> "/_send #1 json [{\"filePath\": \"./tests/fixtures/test.pdf\", \"msgContent\": {\"text\":\"\",\"type\":\"image\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\"}}]"
      alice <# "/f #team ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      bob <# "#team alice> sends file test.pdf.jpg (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 1 (test.pdf) for #team"
      imageItemId <- lastItemId alice
      alice ##> ("/_update item #1 " <> imageItemId <> " json {\"msgContent\": {\"type\": \"image\", \"text\": \"caption\", \"image\": \"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\"}, \"mentions\": {}}")
      alice <# "#team [edited] caption"
      bob <# "#team alice> [edited] caption"

testUpdateFileToImage :: HasCallStack => TestParams -> IO ()
testUpdateFileToImage =
  testChat2 aliceProfile bobProfile $
    \alice bob -> withXFTPServer alice $ do
      connectUsers alice bob
      alice #> "/f @bob ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 1 (test.pdf) for bob"
      fileItemId <- lastItemId alice
      alice ##> ("/_update item @2 " <> fileItemId <> " json {\"msgContent\": {\"type\": \"image\", \"text\": \"image\", \"image\": \"\"}, \"mentions\": {}}")
      alice <## "cannot update this item"
      connId <- contactAgentConnId alice "bob"
      sendUpdate <- updateSender alice connId
      sendUpdate $ MCImage "image" (ImageData "")
      bob <## "error: x.msg.update: contact attempted invalid message update"
      bob #$> ("/_get chat @2 count=1", chat, [(0, "")])
      sendUpdate $ MCText "text"
      bob <# "alice> [edited] text"

testGroupUpdateFileToImage :: HasCallStack => TestParams -> IO ()
testGroupUpdateFileToImage =
  testChat2 aliceProfile bobProfile $
    \alice bob -> withXFTPServer alice $ do
      createGroup2 "team" alice bob
      alice #> "/f #team ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      bob <# "#team alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 1 (test.pdf) for #team"
      fileItemId <- lastItemId alice
      alice ##> ("/_update item #1 " <> fileItemId <> " json {\"msgContent\": {\"type\": \"image\", \"text\": \"image\", \"image\": \"\"}, \"mentions\": {}}")
      alice <## "cannot update this item"
      connId <- relayConnIdToMember alice "bob"
      sendUpdate <- updateSender alice connId
      sendUpdate $ MCImage "image" (ImageData "")
      bob <## "error: x.msg.update: invalid message update"
      bob #$> ("/_get chat #1 count=1", chat, [(0, "")])
      sendUpdate $ MCFile "file"
      bob <# "#team alice> [edited] file"

updateSender :: TestCC -> ConnId -> IO (MsgContent -> IO ())
updateSender cc connId = do
  sharedId <- itemSharedMsgId cc
  pure $ \mc -> agentSendBody cc connId $ chatMsgToBody $ ChatMessage supportedChatVRange Nothing (XMsgUpdate sharedId mc mempty Nothing Nothing Nothing Nothing MPNormal Nothing)

testFilesFoldersImageSndDelete :: HasCallStack => TestParams -> IO ()
testFilesFoldersImageSndDelete =
  testChat2 aliceProfile bobProfile $
    \alice bob -> withXFTPServer alice $ do
      connectUsers alice bob
      let aliceFiles = tmpFile alice "alice_app_files"
          bobFiles = tmpFile bob "bob_app_files"
      alice #$> ("/_files_folder " <> aliceFiles, id, "ok")
      copyFile "./tests/fixtures/test_1MB.pdf" (aliceFiles </> "test_1MB.pdf")
      bob #$> ("/_files_folder " <> bobFiles, id, "ok")
      alice ##> "/_send @2 json [{\"filePath\": \"test_1MB.pdf\", \"msgContent\": {\"text\":\"\",\"type\":\"image\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\"}}]"
      alice <# "/f @bob test_1MB.pdf"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file test_1MB.pdf.jpg (1017.7 KiB / 1042157 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 1 (test_1MB.pdf) for bob"

      bob ##> "/fr 1"
      bob
        <### [ "saving file 1 from alice to test_1MB.pdf.jpg",
               "started receiving file 1 (test_1MB.pdf.jpg) from alice"
             ]
      bob <## "completed receiving file 1 (test_1MB.pdf.jpg) from alice"

      -- deleting contact should remove file
      checkActionDeletesFile (aliceFiles </> "test_1MB.pdf") $ do
        alice ##> "/d bob"
        alice <## "bob: contact is deleted"
        bob <## "alice (Alice) deleted contact with you"
        bob ##> "/fs 1"
        bob <##. "receiving file 1 (test_1MB.pdf.jpg) complete"
      checkActionDeletesFile (bobFiles </> "test_1MB.pdf.jpg") $ do
        bob ##> "/d alice"
        bob <## "alice: contact is deleted"

testFilesFoldersImageRcvDelete :: HasCallStack => TestParams -> IO ()
testFilesFoldersImageRcvDelete =
  testChat2 aliceProfile bobProfile $
    \alice bob -> withXFTPServer alice $ do
      connectUsers alice bob
      let bobFiles = tmpFile bob "app_files"
      alice #$> ("/_files_folder ./tests/fixtures", id, "ok")
      bob #$> ("/_files_folder " <> bobFiles, id, "ok")
      alice ##> "/_send @2 json [{\"filePath\": \"test.jpg\", \"msgContent\": {\"text\":\"\",\"type\":\"image\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\"}}]"
      alice <# "/f @bob test.jpg"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 1 (test.jpg) for bob"

      bob ##> "/fr 1"
      bob
        <### [ "saving file 1 from alice to test.jpg",
               "started receiving file 1 (test.jpg) from alice"
             ]
      bob <## "completed receiving file 1 (test.jpg) from alice"

      -- deleting contact should remove file
      checkActionDeletesFile (bobFiles </> "test.jpg") $ do
        bob ##> "/d alice"
        bob <## "alice: contact is deleted"
        alice <## "bob (Bob) deleted contact with you"

testSendImageWithTextAndQuote :: HasCallStack => TestParams -> IO ()
testSendImageWithTextAndQuote =
  testChat2 aliceProfile bobProfile $
    \alice bob -> withXFTPServer alice $ do
      connectUsers alice bob
      bob #> "@alice hi alice"
      alice <# "bob> hi alice"
      alice ##> ("/_send @2 json [{\"filePath\": \"./tests/fixtures/test.jpg\", \"quotedItemId\": " <> itemId 1 <> ", \"msgContent\": {\"text\":\"hey bob\",\"type\":\"image\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\"}}]")
      alice <# "@bob > hi alice"
      alice <## "      hey bob"
      alice <# "/f @bob ./tests/fixtures/test.jpg"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> > hi alice"
      bob <## "      hey bob"
      bob <# "alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 1 (test.jpg) for bob"

      bob ##> ("/fr 1 " <> tmpDir bob)
      bob
        <### [ ConsoleString $ "saving file 1 from alice to " <> tmpFile bob "test.jpg",
               "started receiving file 1 (test.jpg) from alice"
             ]
      bob <## "completed receiving file 1 (test.jpg) from alice"

      src <- B.readFile "./tests/fixtures/test.jpg"
      B.readFile (tmpFile bob "test.jpg") `shouldReturn` src
      alice #$> ("/_get chat @2 count=100", chat'', chatFeatures'' <> [((0, "hi alice"), Nothing, Nothing), ((1, "hey bob"), Just (0, "hi alice"), Just "./tests/fixtures/test.jpg")])
      alice @@@ [("@bob", "hey bob")]
      bob #$> ("/_get chat @2 count=100", chat'', chatFeatures'' <> [((1, "hi alice"), Nothing, Nothing), ((0, "hey bob"), Just (1, "hi alice"), Just $ tmpFile bob "test.jpg")])
      bob @@@ [("@alice", "hey bob")]

      -- quoting (file + text) with file uses quoted text
      bob ##> ("/_send @2 json [{\"filePath\": \"./tests/fixtures/test.pdf\", \"quotedItemId\": " <> itemId 2 <> ", \"msgContent\": {\"text\":\"\",\"type\":\"file\"}}]")
      bob <# "@alice > hey bob"
      bob <## "      test.pdf"
      bob <# "/f @alice ./tests/fixtures/test.pdf"
      bob <## "use /fc 2 to cancel sending"
      alice <# "bob> > hey bob"
      alice <## "      test.pdf"
      alice <# "bob> sends file test.pdf (266.0 KiB / 272376 bytes)"
      alice <## "use /fr 2 [<dir>/ | <path>] to receive it"
      bob <## "completed uploading file 2 (test.pdf) for alice"

      alice ##> ("/fr 2 " <> tmpDir alice)
      alice
        <### [ ConsoleString $ "saving file 2 from bob to " <> tmpFile alice "test.pdf",
               "started receiving file 2 (test.pdf) from bob"
             ]
      alice <## "completed receiving file 2 (test.pdf) from bob"

      txtSrc <- B.readFile "./tests/fixtures/test.pdf"
      B.readFile (tmpFile alice "test.pdf") `shouldReturn` txtSrc

      -- quoting (file without text) with file uses file name
      alice ##> ("/_send @2 json [{\"filePath\": \"./tests/fixtures/test.jpg\", \"quotedItemId\": " <> itemId 3 <> ", \"msgContent\": {\"text\":\"\",\"type\":\"image\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\"}}]")
      alice <# "@bob > test.pdf"
      alice <## "      test.jpg"
      alice <# "/f @bob ./tests/fixtures/test.jpg"
      alice <## "use /fc 3 to cancel sending"
      bob <# "alice> > test.pdf"
      bob <## "      test.jpg"
      bob <# "alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
      bob <## "use /fr 3 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 3 (test.jpg) for bob"

      bob ##> ("/fr 3 " <> tmpDir bob)
      bob
        <### [ ConsoleString $ "saving file 3 from alice to " <> tmpFile bob "test_1.jpg",
               "started receiving file 3 (test.jpg) from alice"
             ]
      bob <## "completed receiving file 3 (test.jpg) from alice"

      B.readFile (tmpFile bob "test_1.jpg") `shouldReturn` src

testImageReplyToVoiceMessage :: HasCallStack => TestParams -> IO ()
testImageReplyToVoiceMessage =
  testChat2 aliceProfile bobProfile $
    \alice@TestCC {chatController = cc} bob -> do
      createGroup2 "team" alice bob
      bob ##> ("/_send @2 json " <> voice)
      bob <# "@alice voice message (00:10); hi"
      alice <# "bob> voice message (00:10); hi"
      replyWithImage cc "@2" =<< lastItemId alice
      bob <# "alice> > voice message (00:10); hi"
      bob <## "      reply"
      bob ##> ("/_send #1 json " <> voice)
      bob <# "#team voice message (00:10); hi"
      alice <# "#team bob> voice message (00:10); hi"
      replyWithImage cc "#1" =<< lastItemId alice
      bob <# "#team alice!> > bob voice message (00:10); hi"
      bob <## "      reply"
  where
    voice = "[{\"msgContent\": {\"text\":\"*hi*\",\"type\":\"voice\",\"duration\":10}}]"
    quotedText = "voice message (00:10); *hi*"
    replyWithImage cc chatRef quotedId = do
      r <- sendChatCmdStr cc ("/_send " <> chatRef <> " json [{\"quotedItemId\": " <> quotedId <> ", \"msgContent\": {\"text\":\"reply\",\"type\":\"image\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\"}}]")
      case r of
        Right (CRNewChatItems _ [AChatItem _ _ _ ChatItem {quotedItem = Just CIQuote {content = qmc, formattedText = ft}}]) -> do
          qmc `shouldBe` MCText quotedText
          ft `shouldBe` parseMaybeMarkdownList quotedText
        _ -> fail $ "no quote: " <> show r

testGroupSendImage :: HasCallStack => TestParams -> IO ()
testGroupSendImage =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> withXFTPServer alice $ do
      createGroup3 "team" alice bob cath
      let bobJpg = tmpFile bob "test.jpg"
          cathJpg = tmpFile cath "test_1.jpg"
      threadDelay 1000000
      alice ##> "/_send #1 json [{\"filePath\": \"./tests/fixtures/test.jpg\", \"msgContent\": {\"text\":\"\",\"type\":\"image\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\"}}]"
      alice <# "/f #team ./tests/fixtures/test.jpg"
      alice <## "use /fc 1 to cancel sending"
      concurrentlyN_
        [ do
            bob <# "#team alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
            bob <## "use /fr 1 [<dir>/ | <path>] to receive it",
          do
            cath <# "#team alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
            cath <## "use /fr 1 [<dir>/ | <path>] to receive it"
        ]
      alice <## "completed uploading file 1 (test.jpg) for #team"

      bob ##> ("/fr 1 " <> tmpDir bob)
      bob
        <### [ ConsoleString $ "saving file 1 from alice to " <> bobJpg,
               "started receiving file 1 (test.jpg) from alice"
             ]
      bob <## "completed receiving file 1 (test.jpg) from alice"

      cath ##> ("/fr 1 " <> tmpDir cath)
      cath
        <### [ ConsoleString $ "saving file 1 from alice to " <> cathJpg,
               "started receiving file 1 (test.jpg) from alice"
             ]
      cath <## "completed receiving file 1 (test.jpg) from alice"
      threadDelay 1000000
      bob #> "#team received"
      [alice, cath] *<# "#team bob> received"
      threadDelay 1000000
      cath #> "#team received too"
      [alice, bob] *<# "#team cath> received too"

      src <- B.readFile "./tests/fixtures/test.jpg"
      dest <- B.readFile bobJpg
      dest `shouldBe` src
      dest2 <- B.readFile cathJpg
      dest2 `shouldBe` src

      alice #$> ("/_get chat #1 count=3", chatF, [((1, ""), Just "./tests/fixtures/test.jpg"), ((0, "received"), Nothing), ((0, "received too"), Nothing)])
      alice ##> "/_get content types #1"
      alice <## "Chat content types: image, text"
      alice #$> ("/_get chat #1 content=image count=100", chatF, [((1, ""), Just "./tests/fixtures/test.jpg")])

      bob #$> ("/_get chat #1 count=3", chatF, [((0, ""), Just bobJpg), ((1, "received"), Nothing), ((0, "received too"), Nothing)])
      bob ##> "/_get content types #1"
      bob <## "Chat content types: image, text"
      bob #$> ("/_get chat #1 content=image count=100", chatF, [((0, ""), Just bobJpg)])

      cath #$> ("/_get chat #1 count=3", chatF, [((0, ""), Just cathJpg), ((0, "received"), Nothing), ((1, "received too"), Nothing)])
      cath ##> "/_get content types #1"
      cath <## "Chat content types: image, text"
      cath #$> ("/_get chat #1 content=image count=100", chatF, [((0, ""), Just cathJpg)])

testGroupSendImageWithTextAndQuote :: HasCallStack => TestParams -> IO ()
testGroupSendImageWithTextAndQuote =
  testChat3 aliceProfile bobProfile cathProfile $
    \alice bob cath -> withXFTPServer alice $ do
      createGroup3 "team" alice bob cath
      let bobJpg = tmpFile bob "test.jpg"
          cathJpg = tmpFile cath "test_1.jpg"
      threadDelay 1000000
      bob #> "#team hi team"
      concurrently_
        (alice <# "#team bob> hi team")
        (cath <# "#team bob> hi team")
      threadDelay 1000000
      msgItemId <- lastItemId alice
      alice ##> ("/_send #1 json [{\"filePath\": \"./tests/fixtures/test.jpg\", \"quotedItemId\": " <> msgItemId <> ", \"msgContent\": {\"text\":\"hey bob\",\"type\":\"image\",\"image\":\"data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAIAQMAAAD+wSzIAAAABlBMVEX///+/v7+jQ3Y5AAAADklEQVQI12P4AIX8EAgALgAD/aNpbtEAAAAASUVORK5CYII=\"}}]")
      alice <# "#team > bob hi team"
      alice <## "      hey bob"
      alice <# "/f #team ./tests/fixtures/test.jpg"
      alice <## "use /fc 1 to cancel sending"
      concurrentlyN_
        [ do
            bob <# "#team alice!> > bob hi team"
            bob <## "      hey bob"
            bob <# "#team alice!> sends file test.jpg (136.5 KiB / 139737 bytes)"
            bob <## "use /fr 1 [<dir>/ | <path>] to receive it",
          do
            cath <# "#team alice> > bob hi team"
            cath <## "      hey bob"
            cath <# "#team alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
            cath <## "use /fr 1 [<dir>/ | <path>] to receive it"
        ]
      alice <## "completed uploading file 1 (test.jpg) for #team"

      bob ##> ("/fr 1 " <> tmpDir bob)
      bob
        <### [ ConsoleString $ "saving file 1 from alice to " <> bobJpg,
               "started receiving file 1 (test.jpg) from alice"
             ]
      bob <## "completed receiving file 1 (test.jpg) from alice"

      cath ##> ("/fr 1 " <> tmpDir cath)
      cath
        <### [ ConsoleString $ "saving file 1 from alice to " <> cathJpg,
               "started receiving file 1 (test.jpg) from alice"
             ]
      cath <## "completed receiving file 1 (test.jpg) from alice"

      src <- B.readFile "./tests/fixtures/test.jpg"
      dest <- B.readFile bobJpg
      dest `shouldBe` src
      dest2 <- B.readFile cathJpg
      dest2 `shouldBe` src
      alice #$> ("/_get chat #1 count=2", chat'', [((0, "hi team"), Nothing, Nothing), ((1, "hey bob"), Just (0, "hi team"), Just "./tests/fixtures/test.jpg")])
      alice @@@ [("#team", "hey bob"), ("@bob", "sent invitation to join group team as admin"), ("@cath", "sent invitation to join group team as admin")]
      bob #$> ("/_get chat #1 count=2", chat'', [((1, "hi team"), Nothing, Nothing), ((0, "hey bob"), Just (1, "hi team"), Just bobJpg)])
      bob @@@ [("#team", "hey bob"), ("@alice", "received invitation to join group team as admin")]
      cath #$> ("/_get chat #1 count=2", chat'', [((0, "hi team"), Nothing, Nothing), ((0, "hey bob"), Just (0, "hi team"), Just cathJpg)])
      cath @@@ [("#team", "hey bob"), ("@alice", "received invitation to join group team as admin")]

testSendMultiFilesDirect :: HasCallStack => TestParams -> IO ()
testSendMultiFilesDirect =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    withXFTPServer alice $ do
      connectUsers alice bob

      let aliceFiles = tmpFile alice "alice_app_files"
          bobFiles = tmpFile bob "bob_app_files"
      alice #$> ("/_files_folder " <> aliceFiles, id, "ok")
      copyFile "./tests/fixtures/test.jpg" (aliceFiles </> "test.jpg")
      copyFile "./tests/fixtures/test.pdf" (aliceFiles </> "test.pdf")
      bob #$> ("/_files_folder " <> bobFiles, id, "ok")

      let cm1 = "{\"msgContent\": {\"type\": \"text\", \"text\": \"message without file\"}}"
          cm2 = "{\"filePath\": \"test.jpg\", \"msgContent\": {\"type\": \"text\", \"text\": \"sending file 1\"}}"
          cm3 = "{\"filePath\": \"test.pdf\", \"msgContent\": {\"type\": \"text\", \"text\": \"sending file 2\"}}"
      alice ##> ("/_send @2 json [" <> cm1 <> "," <> cm2 <> "," <> cm3 <> "]")

      alice <# "@bob message without file"

      alice <# "@bob sending file 1"
      alice <# "/f @bob test.jpg"
      alice <## "use /fc 1 to cancel sending"

      alice <# "@bob sending file 2"
      alice <# "/f @bob test.pdf"
      alice <## "use /fc 2 to cancel sending"

      bob <# "alice> message without file"

      bob <# "alice> sending file 1"
      bob <# "alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"

      bob <# "alice> sending file 2"
      bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 2 [<dir>/ | <path>] to receive it"

      alice <## "completed uploading file 1 (test.jpg) for bob"
      alice <## "completed uploading file 2 (test.pdf) for bob"

      bob ##> "/fr 1"
      bob
        <### [ "saving file 1 from alice to test.jpg",
               "started receiving file 1 (test.jpg) from alice"
             ]
      bob <## "completed receiving file 1 (test.jpg) from alice"

      bob ##> "/fr 2"
      bob
        <### [ "saving file 2 from alice to test.pdf",
               "started receiving file 2 (test.pdf) from alice"
             ]
      bob <## "completed receiving file 2 (test.pdf) from alice"

      src1 <- B.readFile (aliceFiles </> "test.jpg")
      dest1 <- B.readFile (bobFiles </> "test.jpg")
      dest1 `shouldBe` src1

      src2 <- B.readFile (aliceFiles </> "test.pdf")
      dest2 <- B.readFile (bobFiles </> "test.pdf")
      dest2 `shouldBe` src2

      alice #$> ("/_get chat @2 count=3", chatF, [((1, "message without file"), Nothing), ((1, "sending file 1"), Just "test.jpg"), ((1, "sending file 2"), Just "test.pdf")])
      bob #$> ("/_get chat @2 count=3", chatF, [((0, "message without file"), Nothing), ((0, "sending file 1"), Just "test.jpg"), ((0, "sending file 2"), Just "test.pdf")])

testSendMultiFilesGroup :: HasCallStack => TestParams -> IO ()
testSendMultiFilesGroup =
  testChat3 aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    withXFTPServer alice $ do
      createGroup3 "team" alice bob cath

      threadDelay 1000000

      let aliceFiles = tmpFile alice "alice_app_files"
          bobFiles = tmpFile bob "bob_app_files"
          cathFiles = tmpFile cath "cath_app_files"
      alice #$> ("/_files_folder " <> aliceFiles, id, "ok")
      copyFile "./tests/fixtures/test.jpg" (aliceFiles </> "test.jpg")
      copyFile "./tests/fixtures/test.pdf" (aliceFiles </> "test.pdf")
      bob #$> ("/_files_folder " <> bobFiles, id, "ok")
      cath #$> ("/_files_folder " <> cathFiles, id, "ok")

      let cm1 = "{\"msgContent\": {\"type\": \"text\", \"text\": \"message without file\"}}"
          cm2 = "{\"filePath\": \"test.jpg\", \"msgContent\": {\"type\": \"text\", \"text\": \"sending file 1\"}}"
          cm3 = "{\"filePath\": \"test.pdf\", \"msgContent\": {\"type\": \"text\", \"text\": \"sending file 2\"}}"
      alice ##> ("/_send #1 json [" <> cm1 <> "," <> cm2 <> "," <> cm3 <> "]")

      alice <# "#team message without file"

      alice <# "#team sending file 1"
      alice <# "/f #team test.jpg"
      alice <## "use /fc 1 to cancel sending"

      alice <# "#team sending file 2"
      alice <# "/f #team test.pdf"
      alice <## "use /fc 2 to cancel sending"

      bob <# "#team alice> message without file"

      bob <# "#team alice> sending file 1"
      bob <# "#team alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"

      bob <# "#team alice> sending file 2"
      bob <# "#team alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 2 [<dir>/ | <path>] to receive it"

      cath <# "#team alice> message without file"

      cath <# "#team alice> sending file 1"
      cath <# "#team alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
      cath <## "use /fr 1 [<dir>/ | <path>] to receive it"

      cath <# "#team alice> sending file 2"
      cath <# "#team alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
      cath <## "use /fr 2 [<dir>/ | <path>] to receive it"

      alice <## "completed uploading file 1 (test.jpg) for #team"
      alice <## "completed uploading file 2 (test.pdf) for #team"

      bob ##> "/fr 1"
      bob
        <### [ "saving file 1 from alice to test.jpg",
               "started receiving file 1 (test.jpg) from alice"
             ]
      bob <## "completed receiving file 1 (test.jpg) from alice"

      bob ##> "/fr 2"
      bob
        <### [ "saving file 2 from alice to test.pdf",
               "started receiving file 2 (test.pdf) from alice"
             ]
      bob <## "completed receiving file 2 (test.pdf) from alice"

      cath ##> "/fr 1"
      cath
        <### [ "saving file 1 from alice to test.jpg",
               "started receiving file 1 (test.jpg) from alice"
             ]
      cath <## "completed receiving file 1 (test.jpg) from alice"

      cath ##> "/fr 2"
      cath
        <### [ "saving file 2 from alice to test.pdf",
               "started receiving file 2 (test.pdf) from alice"
             ]
      cath <## "completed receiving file 2 (test.pdf) from alice"

      src1 <- B.readFile (aliceFiles </> "test.jpg")
      dest1_1 <- B.readFile (bobFiles </> "test.jpg")
      dest1_2 <- B.readFile (cathFiles </> "test.jpg")
      dest1_1 `shouldBe` src1
      dest1_2 `shouldBe` src1

      src2 <- B.readFile (aliceFiles </> "test.pdf")
      dest2_1 <- B.readFile (bobFiles </> "test.pdf")
      dest2_2 <- B.readFile (cathFiles </> "test.pdf")
      dest2_1 `shouldBe` src2
      dest2_2 `shouldBe` src2

      alice #$> ("/_get chat #1 count=3", chatF, [((1, "message without file"), Nothing), ((1, "sending file 1"), Just "test.jpg"), ((1, "sending file 2"), Just "test.pdf")])
      bob #$> ("/_get chat #1 count=3", chatF, [((0, "message without file"), Nothing), ((0, "sending file 1"), Just "test.jpg"), ((0, "sending file 2"), Just "test.pdf")])
      cath #$> ("/_get chat #1 count=3", chatF, [((0, "message without file"), Nothing), ((0, "sending file 1"), Just "test.jpg"), ((0, "sending file 2"), Just "test.pdf")])

testXFTPRoundFDCount :: Expectation
testXFTPRoundFDCount = do
  roundedFDCount (-100) `shouldBe` 4
  roundedFDCount (-1) `shouldBe` 4
  roundedFDCount 0 `shouldBe` 4
  roundedFDCount 1 `shouldBe` 4
  roundedFDCount 2 `shouldBe` 4
  roundedFDCount 4 `shouldBe` 4
  roundedFDCount 5 `shouldBe` 8
  roundedFDCount 20 `shouldBe` 32
  roundedFDCount 128 `shouldBe` 128
  roundedFDCount 500 `shouldBe` 512

testXFTPFileTransfer :: HasCallStack => TestParams -> IO ()
testXFTPFileTransfer =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    withXFTPServer alice $ do
      connectUsers alice bob
      let testPdf = tmpFile bob "test.pdf"

      alice #> "/f @bob ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      bob ##> ("/fr 1 " <> tmpDir bob)
      concurrentlyN_
        [ alice <## "completed uploading file 1 (test.pdf) for bob",
          bob
            <### [ ConsoleString $ "saving file 1 from alice to " <> testPdf,
                   "started receiving file 1 (test.pdf) from alice"
                 ]
        ]
      bob <## "completed receiving file 1 (test.pdf) from alice"

      alice ##> "/fs 1"
      alice <## "sending file 1 (test.pdf) complete"
      bob ##> "/fs 1"
      bob <## ("receiving file 1 (test.pdf) complete, path: " <> testPdf)

      src <- B.readFile "./tests/fixtures/test.pdf"
      dest <- B.readFile testPdf
      dest `shouldBe` src
      checkNoAgentSndFiles alice

testXFTPFileTransferEncrypted :: HasCallStack => TestParams -> IO ()
testXFTPFileTransferEncrypted =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    src <- B.readFile "./tests/fixtures/test.pdf"
    srcLen <- getFileSize "./tests/fixtures/test.pdf"
    let srcPath = tmpFile alice "alice/test.pdf"
        bobDir = tmpFile bob "bob/"
    createDirectoryIfMissing True $ tmpFile alice "alice/"
    createDirectoryIfMissing True bobDir
    WFResult cfArgs <- chatWriteFile (chatController alice) srcPath src
    let fileJSON = LB.unpack $ J.encode $ CryptoFile srcPath $ Just cfArgs
    withXFTPServer alice $ do
      connectUsers alice bob
      alice ##> ("/_send @2 json [{\"msgContent\":{\"type\":\"file\", \"text\":\"\"}, \"fileSource\": " <> fileJSON <> "}]")
      alice <# ("/f @bob " <> srcPath)
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      bob ##> ("/fr 1 encrypt=on " <> bobDir)
      bob
        <### [ ConsoleString $ "saving file 1 from alice to " <> bobDir <> "test.pdf",
               "started receiving file 1 (test.pdf) from alice"
             ]
      alice <## "completed uploading file 1 (test.pdf) for bob"
      bob <## "completed receiving file 1 (test.pdf) from alice"
      Just (CFArgs key nonce) <- J.decode . LB.pack <$> getTermLine bob
      Right dest <- chatReadFile (bobDir <> "test.pdf") (strEncode key) (strEncode nonce)
      LB.length dest `shouldBe` fromIntegral srcLen
      LB.toStrict dest `shouldBe` src

testXFTPAcceptAfterUpload :: HasCallStack => TestParams -> IO ()
testXFTPAcceptAfterUpload =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    withXFTPServer alice $ do
      connectUsers alice bob

      alice #> "/f @bob ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 1 (test.pdf) for bob"

      threadDelay 100000

      bob ##> ("/fr 1 " <> tmpDir bob)
      bob
        <### [ ConsoleString $ "saving file 1 from alice to " <> tmpFile bob "test.pdf",
               "started receiving file 1 (test.pdf) from alice"
             ]
      bob <## "completed receiving file 1 (test.pdf) from alice"

      src <- B.readFile "./tests/fixtures/test.pdf"
      dest <- B.readFile (tmpFile bob "test.pdf")
      dest `shouldBe` src

testXFTPGroupFileTransfer :: HasCallStack => TestParams -> IO ()
testXFTPGroupFileTransfer =
  testChat3 aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    withXFTPServer alice $ do
      createGroup3 "team" alice bob cath

      alice #> "/f #team ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      concurrentlyN_
        [ do
            bob <# "#team alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
            bob <## "use /fr 1 [<dir>/ | <path>] to receive it",
          do
            cath <# "#team alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
            cath <## "use /fr 1 [<dir>/ | <path>] to receive it"
        ]
      alice <## "completed uploading file 1 (test.pdf) for #team"

      bob ##> ("/fr 1 " <> tmpDir bob)
      bob
        <### [ ConsoleString $ "saving file 1 from alice to " <> tmpFile bob "test.pdf",
               "started receiving file 1 (test.pdf) from alice"
             ]
      bob <## "completed receiving file 1 (test.pdf) from alice"

      cath ##> ("/fr 1 " <> tmpDir cath)
      cath
        <### [ ConsoleString $ "saving file 1 from alice to " <> tmpFile cath "test_1.pdf",
               "started receiving file 1 (test.pdf) from alice"
             ]
      cath <## "completed receiving file 1 (test.pdf) from alice"

      src <- B.readFile "./tests/fixtures/test.pdf"
      dest1 <- B.readFile (tmpFile bob "test.pdf")
      dest2 <- B.readFile (tmpFile cath "test_1.pdf")
      dest1 `shouldBe` src
      dest2 `shouldBe` src
      checkNoAgentSndFiles alice

badgeFileCfg :: BBSPublicKey -> ChatConfig
badgeFileCfg pk = badgeFileCfgLimits pk FileSizeLimits {noBadge = 100000, supporter = 300000, legend = 400000}

badgeFileCfgLimits :: BBSPublicKey -> FileSizeLimits -> ChatConfig
badgeFileCfgLimits pk lims = testCfg {badgePublicKeys = testBadgeKeys pk, fileSizeLimits = lims}

testXFTPFileBadgeProof :: HasCallStack => TestParams -> IO ()
testXFTPFileBadgeProof ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (badgeFileCfg pk) aliceProfile bobProfile (test sk) ps
  where
    test sk alice bob = withXFTPServer ps $ do
      connectUsers alice bob
      addTestBadge alice =<< issueTestBadge sk futureDate

      alice #> "/f @bob ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice *> sends file test.pdf (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      bob ##> ("/fr 1 " <> tmpDir ps)
      concurrentlyN_
        [ alice <## "completed uploading file 1 (test.pdf) for bob",
          bob
            <### [ ConsoleString $ "saving file 1 from alice to " <> tmpFile ps "test.pdf",
                   "started receiving file 1 (test.pdf) from alice"
                 ]
        ]
      bob <## "completed receiving file 1 (test.pdf) from alice"

      src <- B.readFile "./tests/fixtures/test.pdf"
      dest <- B.readFile (tmpFile ps "test.pdf")
      dest `shouldBe` src

testXFTPGroupFileBadgeProof :: HasCallStack => TestParams -> IO ()
testXFTPGroupFileBadgeProof ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg3 (badgeFileCfg pk) aliceProfile bobProfile cathProfile (test sk) ps
  where
    test sk alice bob cath = withXFTPServer ps $ do
      createGroup3 "team" alice bob cath
      addTestBadge alice =<< issueTestBadge sk futureDate

      alice #> "/f #team ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      concurrentlyN_
        [ do
            bob <# "#team alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
            bob <## "use /fr 1 [<dir>/ | <path>] to receive it",
          do
            cath <# "#team alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
            cath <## "use /fr 1 [<dir>/ | <path>] to receive it"
        ]
      alice <## "completed uploading file 1 (test.pdf) for #team"

      bob ##> ("/fr 1 " <> tmpDir ps)
      bob
        <### [ ConsoleString $ "saving file 1 from alice to " <> tmpFile ps "test.pdf",
               "started receiving file 1 (test.pdf) from alice"
             ]
      bob <## "completed receiving file 1 (test.pdf) from alice"

      src <- B.readFile "./tests/fixtures/test.pdf"
      dest <- B.readFile (tmpFile ps "test.pdf")
      dest `shouldBe` src

testXFTPFileNoBadgeProof :: HasCallStack => TestParams -> IO ()
testXFTPFileNoBadgeProof ps =
  withNewTestChatCfg ps sndCfg "alice" aliceProfile $ \alice ->
    withNewTestChatCfg ps rcvCfg "bob" bobProfile $ \bob -> withXFTPServer ps $ do
      connectUsers alice bob

      alice #> "/f @bob ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
      bob <## "file is above the limit of 100000 bytes: sender has no badge"
      bob ##> ("/fr 1 " <> tmpDir ps)
      concurrentlyN_
        [ bob <## "file size exceeds the limit: test.pdf",
          alice <## "completed uploading file 1 (test.pdf) for bob"
        ]
  where
    sndCfg = testCfg {fileSizeLimits = defaultFileSizeLimits {noBadge = 1000000}}
    rcvCfg = testCfg {fileSizeLimits = defaultFileSizeLimits {noBadge = 100000}}

testXFTPFileBadgeAboveLimit :: HasCallStack => TestParams -> IO ()
testXFTPFileBadgeAboveLimit ps = do
  Right (pk, sk) <- bbsKeyGen
  withNewTestChatCfg ps (badgeFileCfg pk) "alice" aliceProfile $ \alice ->
    withNewTestChatCfg ps (rcvCfg pk) "bob" bobProfile $ \bob -> withXFTPServer ps $ do
      connectUsers alice bob
      addTestBadge alice =<< issueTestBadge sk futureDate

      alice #> "/f @bob ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice *> sends file test.pdf (266.0 KiB / 272376 bytes)"
      bob <## "file is above the limit of 150000 bytes: above the limit of the sender badge"
      bob ##> ("/fr 1 " <> tmpDir ps)
      concurrentlyN_
        [ bob <## "file size exceeds the limit: test.pdf",
          alice <## "completed uploading file 1 (test.pdf) for bob"
        ]
  where
    rcvCfg pk = badgeFileCfgLimits pk FileSizeLimits {noBadge = 100000, supporter = 150000, legend = 400000}

testXFTPSndFileBadgeLimit :: HasCallStack => TestParams -> IO ()
testXFTPSndFileBadgeLimit ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (cfg pk) aliceProfile bobProfile (test sk) ps
  where
    cfg pk = badgeFileCfgLimits pk FileSizeLimits {noBadge = 100000, supporter = 150000, legend = 300000}
    test sk alice bob = withXFTPServer ps $ do
      connectUsers alice bob

      addTestBadge alice =<< issueTestBadgeType sk BTSupporter futureDate
      alice ##> "/f @bob ./tests/fixtures/test.pdf"
      alice <## "file size exceeds the limit: ./tests/fixtures/test.pdf"

      addTestBadge alice =<< issueTestBadgeType sk BTLegend futureDate
      alice #> "/f @bob ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      concurrentlyN_
        [ alice <## "completed uploading file 1 (test.pdf) for bob",
          do
            bob <# "alice *> sends file test.pdf (266.0 KiB / 272376 bytes)"
            bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
        ]

testXFTPSndFileBadgeGrace :: HasCallStack => TestParams -> IO ()
testXFTPSndFileBadgeGrace ps = do
  Right (pk, sk) <- bbsKeyGen
  testChatCfg2 (badgeFileCfg pk) aliceProfile bobProfile (test sk) ps
  where
    test sk alice bob = withXFTPServer ps $ do
      connectUsers alice bob
      now <- getCurrentTime

      addTestBadge alice =<< issueTestBadge sk (addUTCTime (-3 * nominalDay) now)
      alice ##> "/f @bob ./tests/fixtures/test.pdf"
      alice <## "file size exceeds the limit: ./tests/fixtures/test.pdf"

      addTestBadge alice =<< issueTestBadge sk (addUTCTime (-3600) now)
      alice #> "/f @bob ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      concurrentlyN_
        [ alice <## "completed uploading file 1 (test.pdf) for bob",
          do
            bob <# "alice *> sends file test.pdf (266.0 KiB / 272376 bytes)"
            bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
        ]

testFileBadgeProofStatus :: HasCallStack => TestParams -> IO ()
testFileBadgeProofStatus ps = do
  Right (pk, sk) <- bbsKeyGen
  withNewTestChatCfg ps (badgeFileCfg pk) "alice" aliceProfile $ \alice -> do
    now <- getCurrentTime
    let ph = PHFileInv {chatBinding = "Dalice-binding", fileSize = 272376}
        otherBinding = PHFileInv {chatBinding = "Dbob-binding", fileSize = 272376}
        otherSize = PHFileInv {chatBinding = "Dalice-binding", fileSize = 1}
        proofFor expiry = do
          cred <- issueTestBadge sk expiry
          Right badge <- badgeProof pk cred ph
          pure badge
        statusOf expected badge = do
          Right st <- runExceptT (badgeProofStatus expected badge) `runReaderT` chatController alice
          pure st
    badge <- proofFor futureDate
    statusOf (Just ph) badge `shouldReturn` BSActive
    statusOf (Just otherBinding) badge `shouldReturn` BSFailed
    statusOf (Just otherSize) badge `shouldReturn` BSFailed
    -- the receiver has no binding for the sender, so no header can be expected
    statusOf Nothing badge `shouldReturn` BSFailed
    expired <- proofFor $ addUTCTime (-10 * nominalDay) now
    statusOf (Just ph) expired `shouldReturn` BSExpired

testXFTPDeleteUploadedFile :: HasCallStack => TestParams -> IO ()
testXFTPDeleteUploadedFile =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    withXFTPServer alice $ do
      connectUsers alice bob

      alice #> "/f @bob ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 1 (test.pdf) for bob"

      alice ##> "/fc 1"
      concurrentlyN_
        [ alice <## "cancelled sending file 1 (test.pdf)",
          bob <## "alice cancelled sending file 1 (test.pdf)"
        ]

      bob ##> ("/fr 1 " <> tmpDir bob)
      bob <## "file cancelled: test.pdf"

testXFTPDeleteUploadedFileGroup :: HasCallStack => TestParams -> IO ()
testXFTPDeleteUploadedFileGroup =
  testChat3 aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    withXFTPServer alice $ do
      createGroup3 "team" alice bob cath
      let testPdf = tmpFile bob "test.pdf"

      alice #> "/f #team ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      concurrentlyN_
        [ do
            bob <# "#team alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
            bob <## "use /fr 1 [<dir>/ | <path>] to receive it",
          do
            cath <# "#team alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
            cath <## "use /fr 1 [<dir>/ | <path>] to receive it"
        ]
      alice <## "completed uploading file 1 (test.pdf) for #team"

      bob ##> ("/fr 1 " <> tmpDir bob)
      bob
        <### [ ConsoleString $ "saving file 1 from alice to " <> testPdf,
               "started receiving file 1 (test.pdf) from alice"
             ]
      bob <## "completed receiving file 1 (test.pdf) from alice"

      alice ##> "/fs 1"
      alice <## "sending file 1 (test.pdf) complete"
      bob ##> "/fs 1"
      bob <## ("receiving file 1 (test.pdf) complete, path: " <> testPdf)
      cath ##> "/fs 1"
      cath <## "receiving file 1 (test.pdf) not accepted yet, use /fr 1 to receive file"

      src <- B.readFile "./tests/fixtures/test.pdf"
      dest <- B.readFile testPdf
      dest `shouldBe` src

      alice ##> "/fc 1"
      concurrentlyN_
        [ do
            recipients <- dropStrPrefix "cancelled sending file 1 (test.pdf) to " <$> getTermLine alice
            recipients == "bob, cath" || recipients == "cath, bob" `shouldBe` True,
          cath <## "alice cancelled sending file 1 (test.pdf)"
        ]

      alice ##> "/fs 1"
      alice <## "sending file 1 (test.pdf) cancelled"
      bob ##> "/fs 1"
      bob <## ("receiving file 1 (test.pdf) complete, path: " <> testPdf)
      cath ##> "/fs 1"
      cath <## "receiving file 1 (test.pdf) cancelled"

      cath ##> ("/fr 1 " <> tmpDir cath)
      cath <## "file cancelled: test.pdf"

testXFTPUploadErrorDeletesAgentFile :: HasCallStack => TestParams -> IO ()
testXFTPUploadErrorDeletesAgentFile ps =
  withXFTPServer' (xftpServerConfig ps) {newFileBasicAuth = Just "abcd"} $
    testChat2 aliceProfile bobProfile test ps
  where
    test alice bob = do
      connectUsers alice bob
      alice #> "/f @bob ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "error uploading file 1 (test.pdf) for bob"
      alice <##. "XFTP "
      checkNoAgentSndFiles alice

testXFTPContactDeletedDuringUpload :: HasCallStack => TestParams -> IO ()
testXFTPContactDeletedDuringUpload =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    alice #> "/f @bob ./tests/fixtures/test.pdf"
    alice <## "use /fc 1 to cancel sending"
    bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
    bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
    bob ##> "/_delete @2 full notify=on"
    bob <## "alice: contact is deleted"
    alice <## "bob (Bob) deleted contact with you"
    withXFTPServer alice $ do
      alice <## "bob: not ready"
      checkNoAgentSndFiles alice

testXFTPMarkDeletedDuringUpload :: HasCallStack => TestParams -> IO ()
testXFTPMarkDeletedDuringUpload =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    alice ##> "/_send @2 json [{\"filePath\": \"./tests/fixtures/test_1MB.pdf\", \"msgContent\": {\"type\": \"text\", \"text\": \"hi, sending a file\"}}]"
    alice <# "@bob hi, sending a file"
    alice <# "/f @bob ./tests/fixtures/test_1MB.pdf"
    alice <## "use /fc 1 to cancel sending"
    bob <# "alice> hi, sending a file"
    bob <# "alice> sends file test_1MB.pdf (1017.7 KiB / 1042157 bytes)"
    bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
    alice #$> ("/_delete item @2 " <> itemId 1 <> " broadcast", id, "message marked deleted")
    bob <# "alice> [marked deleted] hi, sending a file"
    (withCCAgentTransaction alice $ \db -> DB.query_ db "SELECT count(1) FROM snd_files" :: IO [[Int]]) `shouldEventuallyReturn` [[0]]

testXFTPMissingUserDuringUpload :: HasCallStack => TestParams -> IO ()
testXFTPMissingUserDuringUpload =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    let srcFile = tmpFile alice "testfile.in"
    xftpCLI ["rand", srcFile, "17mb"] `shouldReturn` ["File created: " <> srcFile]
    alice #> ("/f @bob " <> srcFile)
    alice <## "use /fc 1 to cancel sending"
    bob <# "alice> sends file testfile.in (17.0 MiB / 17825792 bytes)"
    bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
    withCCTransaction alice $ \db -> DB.execute_ db "UPDATE contacts SET contact_profile_id = NULL WHERE contact_id = (SELECT contact_id FROM users WHERE user_id = 1)"
    withXFTPServer alice $
      (withCCAgentTransaction alice $ \db -> DB.query_ db "SELECT deleted FROM snd_files" :: IO [[Int]]) `shouldEventuallyReturn` [[1]]

testXFTPSuspendDuringUpload :: HasCallStack => TestParams -> IO ()
testXFTPSuspendDuringUpload =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    alice #> "/f @bob ./tests/fixtures/test.pdf"
    alice <## "use /fc 1 to cancel sending"
    bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
    bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
    alice ##> "/_app suspend 60000000"
    alice <## "ok"
    withXFTPServer alice $ do
      alice <## "completed uploading file 1 (test.pdf) for bob"
      alice <## "chat suspended"
      checkNoAgentSndFiles alice
      let testPdf = tmpFile bob "test.pdf"
      bob ##> ("/fr 1 " <> tmpDir bob)
      bob
        <### [ ConsoleString $ "saving file 1 from alice to " <> testPdf,
               "started receiving file 1 (test.pdf) from alice"
             ]
      bob <## "completed receiving file 1 (test.pdf) from alice"
      src <- B.readFile "./tests/fixtures/test.pdf"
      B.readFile testPdf `shouldReturn` src

testXFTPRecordSendText :: HasCallStack => TestParams -> IO ()
testXFTPRecordSendText =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    apiFixture "files/send-text" alice [] FixtureRequests {frMarkdown = [], frUris = [], frCommands = ["/_send @2 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"hi\"}}]"]}
    bob <# "alice> hi"

testXFTPRecordSendFile :: HasCallStack => TestParams -> IO ()
testXFTPRecordSendFile =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    apiFixture "files/send-file" alice [] FixtureRequests {frMarkdown = [], frUris = [], frCommands = ["/_send @2 " <> sendFileJSON]}
    bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
    bob <## "use /fr 1 [<dir>/ | <path>] to receive it"

testXFTPRecordSendGroupFile :: HasCallStack => TestParams -> IO ()
testXFTPRecordSendGroupFile =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    createGroup2 "team" alice bob
    apiFixture "files/send-group-file" alice [] FixtureRequests {frMarkdown = [], frUris = [], frCommands = ["/_send #1 " <> sendFileJSON]}
    bob <# "#team alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
    bob <## "use /fr 1 [<dir>/ | <path>] to receive it"

testXFTPRecordUploadComplete :: HasCallStack => TestParams -> IO ()
testXFTPRecordUploadComplete ps =
  withSndFileEvents ps $ \events alice _ ->
    eventsFixture "files/upload-complete" events $
      withXFTPServer ps $ alice <## "completed uploading file 1 (test.pdf) for bob"

testXFTPRecordUploadError :: HasCallStack => TestParams -> IO ()
testXFTPRecordUploadError ps =
  withSndFileEvents ps $ \events alice _ ->
    eventsFixture "files/upload-error" events $
      withXFTPServer' (xftpServerConfig ps) {newFileBasicAuth = Just "abcd"} $ do
        alice <## "error uploading file 1 (test.pdf) for bob"
        alice <##. "XFTP "

testXFTPRecordCancel :: HasCallStack => TestParams -> IO ()
testXFTPRecordCancel ps =
  withSndFileEvents ps $ \_ alice bob -> do
    apiFixture "files/cancel" alice [] FixtureRequests {frMarkdown = [], frUris = [], frCommands = ["/fcancel 1"]}
    bob <## "alice cancelled sending file 1 (test.pdf)"

testXFTPRecordDelete :: HasCallStack => TestParams -> IO ()
testXFTPRecordDelete ps =
  withSndFileEvents ps $ \_ alice _ ->
    apiFixture "files/delete" alice [] FixtureRequests {frMarkdown = [], frUris = [], frCommands = ["/_delete item @2 " <> itemId 1 <> " internal"]}

withSndFileEvents :: HasCallStack => TestParams -> (TVar [J.Value] -> TestCC -> TestCC -> IO ()) -> IO ()
withSndFileEvents ps recordings = do
  events <- newTVarIO []
  withNewTestChatCfg ps testCfg {chatHooks = defaultChatHooks {eventHook = Just $ \_ evt -> evt <$ recordSndFileEvent events evt}} "alice" aliceProfile $ \alice ->
    withNewTestChat ps "bob" bobProfile $ \bob -> do
      connectUsers alice bob
      alice #> "/f @bob ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      (withCCTransaction alice $ \db -> DB.query_ db "SELECT item_status FROM chat_items WHERE chat_item_id IN (SELECT chat_item_id FROM files)" :: IO [[String]]) `shouldEventuallyReturn` [["snd_rcvd ok complete"]]
      recordings events alice bob

sendFileJSON :: String
sendFileJSON = "json [{\"filePath\": \"./tests/fixtures/test.pdf\", \"msgContent\": {\"type\": \"file\", \"text\": \"\"}}]"

testXFTPAgentErrorWithoutFileId :: HasCallStack => TestParams -> IO ()
testXFTPAgentErrorWithoutFileId =
  testChatCfgOpts cfg testOpts aliceProfile $ \alice -> do
    withCCAgentTransaction alice $ \db -> DB.execute_ db "ALTER TABLE snd_files RENAME COLUMN prefix_path TO prefix_path_renamed"
    alice <##. "internal error: "
    alice <##. "internal error: "
    alice <##. "internal error: "
  where
    cfg = testCfg {agentConfig = testAgentCfg {initialCleanupDelay = 2000000, cleanupInterval = 3600000000}}

checkNoAgentSndFiles :: HasCallStack => TestCC -> Expectation
checkNoAgentSndFiles cc =
  (withCCAgentTransaction cc $ \db -> DB.query_ db "SELECT count(1) FROM snd_files WHERE deleted = 0" :: IO [[Int]]) `shouldEventuallyReturn` [[0]]

testXFTPWithRelativePaths :: HasCallStack => TestParams -> IO ()
testXFTPWithRelativePaths =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    withXFTPServer alice $ do
      -- agent is passed xftp work directory only on chat start,
      -- so for test we work around by stopping and starting chat
      setRelativePaths alice "./tests/fixtures" (tmpFile alice "alice_xftp")
      setRelativePaths bob (tmpFile bob "bob_files") (tmpFile bob "bob_xftp")
      connectUsers alice bob

      alice #> "/f @bob test.pdf"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      bob ##> "/fr 1"
      concurrentlyN_
        [ alice <## "completed uploading file 1 (test.pdf) for bob",
          bob
            <### [ "saving file 1 from alice to test.pdf",
                   "started receiving file 1 (test.pdf) from alice"
                 ]
        ]
      bob <## "completed receiving file 1 (test.pdf) from alice"

      src <- B.readFile "./tests/fixtures/test.pdf"
      dest <- B.readFile (tmpFile bob "bob_files/test.pdf")
      dest `shouldBe` src

testXFTPContinueRcv :: HasCallStack => TestParams -> IO ()
testXFTPContinueRcv ps = do
  withXFTPServer ps $ do
    withNewTestChat ps "alice" aliceProfile $ \alice -> do
      withNewTestChat ps "bob" bobProfile $ \bob -> do
        connectUsers alice bob

        alice #> "/f @bob ./tests/fixtures/test.pdf"
        alice <## "use /fc 1 to cancel sending"
        bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
        bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
        alice <## "completed uploading file 1 (test.pdf) for bob"

  -- server is down - file is not received
  withTestChat ps "bob" $ \bob -> do
    bob <## "subscribed 1 connections on server localhost"
    bob ##> ("/fr 1 " <> tmpDir ps)
    bob
      <### [ ConsoleString $ "saving file 1 from alice to " <> tmpFile ps "test.pdf",
             "started receiving file 1 (test.pdf) from alice"
           ]

    bob ##> "/fs 1"
    bob <## "receiving file 1 (test.pdf) progress 0% of 266.0 KiB"

    (bob </)

  withXFTPServer ps $ do
    -- server is up - file reception is continued
    withTestChat ps "bob" $ \bob -> do
      bob <## "subscribed 1 connections on server localhost"
      bob <## "completed receiving file 1 (test.pdf) from alice"
      src <- B.readFile "./tests/fixtures/test.pdf"
      dest <- B.readFile (tmpFile ps "test.pdf")
      dest `shouldBe` src

testXFTPMarkToReceive :: HasCallStack => TestParams -> IO ()
testXFTPMarkToReceive = do
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    withXFTPServer alice $ do
      connectUsers alice bob

      alice #> "/f @bob ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 1 (test.pdf) for bob"
      bob #$> ("/_set_file_to_receive 1", id, "ok")

      threadDelay 100000

      bob ##> "/_stop"
      bob <## "chat stopped"

      bob #$> ("/_files_folder " <> tmpFile bob "bob_files", id, "ok")
      bob #$> ("/_temp_folder " <> tmpFile bob "bob_xftp", id, "ok")

      threadDelay 100000

      bob ##> "/_start"

      bob
        <### [ "chat started",
               "subscribed 1 connections on server localhost",
               "started receiving file 1 (test.pdf) from alice",
               "saving file 1 from alice to test.pdf"
             ]
      bob <## "completed receiving file 1 (test.pdf) from alice"

      src <- B.readFile "./tests/fixtures/test.pdf"
      dest <- B.readFile (tmpFile bob "bob_files/test.pdf")
      dest `shouldBe` src

testXFTPRedeliveredDescription :: HasCallStack => TestParams -> IO ()
testXFTPRedeliveredDescription ps = do
  descrReady <- newEmptyMVar
  let hook _ evt = do
        case evt of
          Right CEvtRcvFileDescrReady {} -> do
            first <- tryPutMVar descrReady ()
            when first $ forever $ threadDelay 1000000
          _ -> pure ()
        pure evt
  withXFTPServer ps $
    withNewTestChat ps "alice" aliceProfile $ \alice ->
      withNewTestChatCfg ps testCfg {chatHooks = defaultChatHooks {eventHook = Just hook}} "bob" bobProfile $ \bob -> do
        connectUsers alice bob
        alice #> "/f @bob ./tests/fixtures/test.pdf"
        alice <## "use /fc 1 to cancel sending"
        bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
        bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
        alice <## "completed uploading file 1 (test.pdf) for bob"
        timeout 10000000 (readMVar descrReady) `shouldReturn` Just ()
        bob ##> "/_stop"
        bob <## "chat stopped"
        bob ##> "/_start"
        bob <### ["chat started", "subscribed 1 connections on server localhost"]
        bob ##> ("/fr 1 " <> tmpDir ps)
        bob
          <### [ ConsoleString $ "saving file 1 from alice to " <> tmpFile ps "test.pdf",
                 "started receiving file 1 (test.pdf) from alice"
               ]
        bob <## "completed receiving file 1 (test.pdf) from alice"

testXFTPRcvError :: HasCallStack => TestParams -> IO ()
testXFTPRcvError ps = do
  withXFTPServer ps $ do
    withNewTestChat ps "alice" aliceProfile $ \alice -> do
      withNewTestChat ps "bob" bobProfile $ \bob -> do
        connectUsers alice bob

        alice #> "/f @bob ./tests/fixtures/test.pdf"
        alice <## "use /fc 1 to cancel sending"
        bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
        bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
        alice <## "completed uploading file 1 (test.pdf) for bob"

  -- server is up w/t store log - file reception should fail
  withXFTPServer' (xftpServerConfig ps) {serverStoreCfg = XSCMemory Nothing, storeLogFile = Nothing} $ do
    withTestChat ps "bob" $ \bob -> do
      bob <## "subscribed 1 connections on server localhost"
      bob ##> ("/fr 1 " <> tmpDir ps)
      bob
        <### [ ConsoleString $ "saving file 1 from alice to " <> tmpFile ps "test.pdf",
               "started receiving file 1 (test.pdf) from alice"
             ]
      bob <## "error receiving file 1 (test.pdf) from alice"
      _ <- getTermLine bob

      bob ##> "/fs 1"
      bob <## "receiving file 1 (test.pdf) error: FileErrAuth"

testXFTPRedeliveredDescriptionAccepted :: HasCallStack => TestParams -> IO ()
testXFTPRedeliveredDescriptionAccepted ps = do
  armed <- newEmptyMVar
  invitationShown <- newEmptyMVar
  accepted <- newEmptyMVar
  descrReady <- newEmptyMVar
  let hook _ evt = do
        case evt of
          Right CEvtNewChatItems {} -> do
            isArmed <- not <$> isEmptyMVar armed
            when isArmed $ do
              void $ tryPutMVar invitationShown ()
              readMVar accepted
          Right CEvtRcvFileDescrReady {} -> do
            first <- tryPutMVar descrReady ()
            when first $ forever $ threadDelay 1000000
          _ -> pure ()
        pure evt
  withXFTPServer ps $
    withNewTestChat ps "alice" aliceProfile $ \alice ->
      withNewTestChatCfg ps testCfg {chatHooks = defaultChatHooks {eventHook = Just hook}} "bob" bobProfile $ \bob -> do
        connectUsers alice bob
        putMVar armed ()
        alice #> "/f @bob ./tests/fixtures/test.pdf"
        alice <## "use /fc 1 to cancel sending"
        timeout 10000000 (readMVar invitationShown) `shouldReturn` Just ()
        bob ##> ("/fr 1 " <> tmpDir ps)
        bob <## ("saving file 1 from alice to " <> tmpFile ps "test.pdf")
        putMVar accepted ()
        bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
        bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
        alice <## "completed uploading file 1 (test.pdf) for bob"
        timeout 10000000 (readMVar descrReady) `shouldReturn` Just ()
        bob ##> "/_stop"
        bob <## "chat stopped"
        bob ##> "/_start"
        bob
          <### [ "chat started",
                 "subscribed 1 connections on server localhost",
                 "started receiving file 1 (test.pdf) from alice"
               ]
        bob <## "completed receiving file 1 (test.pdf) from alice"
        src <- B.readFile "./tests/fixtures/test.pdf"
        dest <- B.readFile (tmpFile ps "test.pdf")
        dest `shouldBe` src

testXFTPCancelRcvRepeat :: HasCallStack => TestParams -> IO ()
testXFTPCancelRcvRepeat =
  testChatCfg2 cfg aliceProfile bobProfile $ \alice bob -> do
    withXFTPServer alice $ do
      let testfile = tmpFile alice "testfile"
          testfile1 = tmpFile bob "testfile_1"
      xftpCLI ["rand", testfile, "17mb"] `shouldReturn` ["File created: " <> testfile]

      connectUsers alice bob

      alice #> ("/f @bob " <> testfile)
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file testfile (17.0 MiB / 17825792 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      bob ##> ("/fr 1 " <> tmpDir bob)
      concurrentlyN_
        [ alice <## "completed uploading file 1 (testfile) for bob",
          bob
            <### [ ConsoleString $ "saving file 1 from alice to " <> testfile1,
                   "started receiving file 1 (testfile) from alice"
                 ]
        ]

      threadDelay 100000

      bob ##> "/fs 1"
      bob <##. "receiving file 1 (testfile) progress"

      bob ##> "/fc 1"
      bob <## "cancelled receiving file 1 (testfile) from alice"

      bob ##> "/fs 1"
      bob <## "receiving file 1 (testfile) not accepted yet, use /fr 1 to receive file"

      bob ##> ("/fr 1 " <> tmpDir bob)
      bob
        <### [ ConsoleString $ "saving file 1 from alice to " <> testfile1,
               "started receiving file 1 (testfile) from alice"
             ]
      bob <## "completed receiving file 1 (testfile) from alice"

      bob ##> "/fs 1"
      bob <## ("receiving file 1 (testfile) complete, path: " <> testfile1)

      src <- B.readFile testfile
      dest <- B.readFile testfile1
      dest `shouldBe` src
  where
    cfg = testCfg {xftpDescrPartSize = 200}

testXFTPCancelNotAccepted :: HasCallStack => TestParams -> IO ()
testXFTPCancelNotAccepted =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    withXFTPServer alice $ do
      connectUsers alice bob
      alice #> "/f @bob ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 1 (test.pdf) for bob"
      alice <##> bob
      apiFixture "files/cancel-not-accepted" bob [] FixtureRequests {frMarkdown = [], frUris = [], frCommands = ["/fcancel 1"]}
      bob ##> "/fs 1"
      bob <## "receiving file 1 (test.pdf) not accepted yet, use /fr 1 to receive file"

testXFTPRcvRelaysNotApproved :: HasCallStack => TestParams -> IO ()
testXFTPRcvRelaysNotApproved ps = do
  descrReady <- newTVarIO False
  updates <- newTVarIO []
  let hook _ evt = do
        case evt of
          Right CEvtRcvFileDescrReady {} -> atomically $ writeTVar descrReady True
          Right (CEvtChatItemUpdated _ (AChatItemUpdate _ _ _ ci prevCi)) -> atomically $ modifyTVar' updates (<> [(fileStatus' ci, fileStatus' prevCi)])
          _ -> pure ()
        pure evt
      fileStatus' :: MsgDirectionI d => ChatItem c d -> Maybe B.ByteString
      fileStatus' ChatItem {file} = (\CIFile {fileStatus} -> strEncode fileStatus) <$> file
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatCfg ps testCfg {chatHooks = defaultChatHooks {eventHook = Just hook}} "bob" bobProfile $ \bob -> withXFTPServer ps $ do
      connectUsers alice bob
      bob #$> ("/xftp xftp://1234-w==@xftp1.example.im", id, "ok")
      alice #> "/f @bob ./tests/fixtures/test.pdf"
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file test.pdf (266.0 KiB / 272376 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      alice <## "completed uploading file 1 (test.pdf) for bob"
      timeout 10000000 (atomically $ readTVar descrReady >>= check) `shouldReturn` Just ()
      bob ##> ("/fr 1 " <> tmpDir ps)
      bob
        <### [ "file 1 aborted, unknwon XFTP servers:",
               StartsWith "ProtocolServer {scheme = SPXFTP, host = THDomainName \"localhost\" :| []",
               WithTime "alice>"
             ]
      readTVarIO updates `shouldReturn` [(Just "rcv_invitation", Just "rcv_accepted")]

testAutoAcceptFile :: HasCallStack => TestParams -> IO ()
testAutoAcceptFile =
  testChatOpts2 opts aliceProfile bobProfile $ \alice bob -> withXFTPServer alice $ do
    connectUsers alice bob
    bob ##> ("/_files_folder " <> tmpFile bob "bob_files")
    bob <## "ok"
    alice #> "/f @bob ./tests/fixtures/test.jpg"
    alice <## "use /fc 1 to cancel sending"
    alice <## "completed uploading file 1 (test.jpg) for bob"
    bob <# "alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
    bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
    bob <## "saving file 1 from alice to test.jpg"
    bob <## "started receiving file 1 (test.jpg) from alice"
    bob <## "completed receiving file 1 (test.jpg) from alice"
    (bob </)
    alice #> "/f @bob ./tests/fixtures/test_1MB.pdf"
    alice <## "use /fc 2 to cancel sending"
    alice <## "completed uploading file 2 (test_1MB.pdf) for bob"
    bob <# "alice> sends file test_1MB.pdf (1017.7 KiB / 1042157 bytes)"
    bob <## "use /fr 2 [<dir>/ | <path>] to receive it"
    -- no auto accept for large files
    (bob </)
  where
    opts = (testOpts :: ChatOpts) {autoAcceptFileSize = 200000}

testProhibitFiles :: HasCallStack => TestParams -> IO ()
testProhibitFiles =
  testChat3 aliceProfile bobProfile cathProfile $ \alice bob cath -> withXFTPServer alice $ do
    createGroup3 "team" alice bob cath
    alice ##> "/set files #team off"
    alice <## "updated group preferences:"
    alice <## "Files and media: off"
    concurrentlyN_
      [ do
          bob <## "alice updated group #team: (signed)"
          bob <## "updated group preferences:"
          bob <## "Files and media: off",
        do
          cath <## "alice updated group #team: (signed)"
          cath <## "updated group preferences:"
          cath <## "Files and media: off"
      ]
    alice ##> "/f #team ./tests/fixtures/test.jpg"
    alice <## "bad chat command: feature not allowed Files and media"
    (bob </)
    (cath </)

testXFTPStandaloneSmall :: HasCallStack => TestParams -> IO ()
testXFTPStandaloneSmall = testChat2 aliceProfile aliceDesktopProfile $ \src dst -> do
  withXFTPServer src $ do
    logNote "sending"
    src ##> "/_upload 1 ./tests/fixtures/logo.jpg"
    src <## "started standalone uploading file 1 (logo.jpg)"
    -- silent progress events
    threadDelay 250000
    src <## "file 1 (logo.jpg) upload complete. download with:"
    -- file description fits, enjoy the direct URIs
    _uri1 <- getTermLine src
    _uri2 <- getTermLine src
    uri3 <- getTermLine src
    _uri4 <- getTermLine src
    checkNoAgentSndFiles src

    logNote "receiving"
    let dstFile = tmpFile dst "logo.jpg"
    dst ##> ("/_download 1 " <> uri3 <> " " <> dstFile)
    dst <## "started standalone receiving file 1 (logo.jpg)"
    -- silent progress events
    threadDelay 250000
    dst <## "completed standalone receiving file 1 (logo.jpg)"
    srcBody <- B.readFile "./tests/fixtures/logo.jpg"
    B.readFile dstFile `shouldReturn` srcBody

testXFTPStandaloneSmallInfo :: HasCallStack => TestParams -> IO ()
testXFTPStandaloneSmallInfo = testChat2 aliceProfile aliceDesktopProfile $ \src dst -> do
  withXFTPServer src $ do
    logNote "sending"
    src ##> "/_upload 1 ./tests/fixtures/logo.jpg"
    src <## "started standalone uploading file 1 (logo.jpg)"
    -- silent progress events
    threadDelay 250000
    src <## "file 1 (logo.jpg) upload complete. download with:"
    -- file description fits, enjoy the direct URIs
    _uri1 <- getTermLine src
    _uri2 <- getTermLine src
    uri3 <- getTermLine src
    _uri4 <- getTermLine src
    let uri = uri3 <> "&data=" <> B.unpack (urlEncode False . LB.toStrict . J.encode $ J.object ["secret" J..= J.String "*********"])

    logNote "info"
    dst ##> ("/_download info " <> uri)
    dst <## "{\"secret\":\"*********\"}"
    let desc = drop (length ("simplex:/file#/?desc=" :: String)) uri3
        onionConfig = "%7B%22networkConfig%22%3A%7B%22hostMode%22%3A%22onion%22%2C%22requiredHostMode%22%3Atrue%7D%7D"
    apiFixture "files/download-info" dst [(desc, "DESCRIPTION")] FixtureRequests {frMarkdown = [], frUris = [], frCommands = ["/_download info simplex:file#/?desc=" <> desc <> "&data=" <> onionConfig]}

    logNote "receiving"
    let dstFile = tmpFile dst "logo.jpg"
    dst ##> ("/_download 1 " <> uri <> " " <> dstFile) -- download sucessfully discarded extra info
    dst <## "started standalone receiving file 1 (logo.jpg)"
    -- silent progress events
    threadDelay 250000
    dst <## "completed standalone receiving file 1 (logo.jpg)"
    srcBody <- B.readFile "./tests/fixtures/logo.jpg"
    B.readFile dstFile `shouldReturn` srcBody

testXFTPStandaloneLarge :: HasCallStack => TestParams -> IO ()
testXFTPStandaloneLarge = testChat2 aliceProfile aliceDesktopProfile $ \src dst -> do
  withXFTPServer src $ do
    let srcFile = tmpFile src "testfile.in"
    xftpCLI ["rand", srcFile, "17mb"] `shouldReturn` ["File created: " <> srcFile]

    logNote "sending"
    src ##> ("/_upload 1 " <> srcFile)
    src <## "started standalone uploading file 1 (testfile.in)"
    -- silent progress events
    threadDelay 250000
    src <## "file 1 (testfile.in) uploaded, preparing redirect file 2"
    src <## "file 1 (testfile.in) upload complete. download with:"
    uri <- getTermLine src
    _uri2 <- getTermLine src
    _uri3 <- getTermLine src
    _uri4 <- getTermLine src
    checkNoAgentSndFiles src

    logNote "receiving"
    let dstFile = tmpFile dst "testfile.out"
    dst ##> ("/_download 1 " <> uri <> " " <> dstFile)
    dst <## "started standalone receiving file 1 (testfile.out)"
    -- silent progress events
    threadDelay 250000
    dst <## "completed standalone receiving file 1 (testfile.out)"
    srcBody <- B.readFile srcFile
    B.readFile dstFile `shouldReturn` srcBody

testXFTPStandaloneLargeInfo :: HasCallStack => TestParams -> IO ()
testXFTPStandaloneLargeInfo = testChat2 aliceProfile aliceDesktopProfile $ \src dst -> do
  withXFTPServer src $ do
    let srcFile = tmpFile src "testfile.in"
    xftpCLI ["rand", srcFile, "17mb"] `shouldReturn` ["File created: " <> srcFile]

    logNote "sending"
    src ##> ("/_upload 1 " <> srcFile)
    src <## "started standalone uploading file 1 (testfile.in)"

    -- silent progress events
    threadDelay 250000
    src <## "file 1 (testfile.in) uploaded, preparing redirect file 2"
    src <## "file 1 (testfile.in) upload complete. download with:"
    uri1 <- getTermLine src
    _uri2 <- getTermLine src
    _uri3 <- getTermLine src
    _uri4 <- getTermLine src
    let uri = uri1 <> "&data=" <> B.unpack (urlEncode False . LB.toStrict . J.encode $ J.object ["secret" J..= J.String "*********"])

    logNote "info"
    dst ##> ("/_download info " <> uri)
    dst <## "{\"secret\":\"*********\"}"

    logNote "receiving"
    let dstFile = tmpFile dst "testfile.out"
    dst ##> ("/_download 1 " <> uri <> " " <> dstFile)
    dst <## "started standalone receiving file 1 (testfile.out)"
    -- silent progress events
    threadDelay 250000
    dst <## "completed standalone receiving file 1 (testfile.out)"
    srcBody <- B.readFile srcFile
    B.readFile dstFile `shouldReturn` srcBody

testXFTPStandaloneCancelSnd :: HasCallStack => TestParams -> IO ()
testXFTPStandaloneCancelSnd = testChat2 aliceProfile aliceDesktopProfile $ \src dst -> do
  withXFTPServer src $ do
    let srcFile = tmpFile src "testfile.in"
    xftpCLI ["rand", srcFile, "17mb"] `shouldReturn` ["File created: " <> srcFile]

    logNote "sending"
    src ##> ("/_upload 1 " <> srcFile)
    src <## "started standalone uploading file 1 (testfile.in)"
    -- silent progress events
    threadDelay 250000
    src <## "file 1 (testfile.in) uploaded, preparing redirect file 2"
    src <## "file 1 (testfile.in) upload complete. download with:"
    uri <- getTermLine src
    _uri2 <- getTermLine src
    _uri3 <- getTermLine src
    _uri4 <- getTermLine src

    logNote "cancelling"
    src ##> "/fc 1"
    src <## "cancelled sending file 1 (testfile.in)"
    threadDelay 1000000

    logNote "trying to receive cancelled"
    dst ##> ("/_download 1 " <> uri <> " " <> tmpFile dst "should.not.extist")
    dst <## "started standalone receiving file 1 (should.not.extist)"
    threadDelay 100000
    dst <## "error standalone receiving file 1 (should.not.extist)"
    dst .<## ", xftpErr = AUTH}"

testXFTPStandaloneRelativePaths :: HasCallStack => TestParams -> IO ()
testXFTPStandaloneRelativePaths = testChat2 aliceProfile aliceDesktopProfile $ \src dst -> do
  withXFTPServer src $ do
    logNote "sending"
    let srcFiles = tmpFile src "src_files"
        dstFiles = tmpFile dst "dst_files"
    src #$> ("/_files_folder " <> srcFiles, id, "ok")
    src #$> ("/_temp_folder " <> tmpFile src "src_xftp_temp", id, "ok")

    xftpCLI ["rand", srcFiles </> "testfile.in", "17mb"] `shouldReturn` ["File created: " <> (srcFiles </> "testfile.in")]

    src ##> "/_upload 1 testfile.in"
    src <## "started standalone uploading file 1 (testfile.in)"
    -- silent progress events
    threadDelay 250000
    src <## "file 1 (testfile.in) uploaded, preparing redirect file 2"
    src <## "file 1 (testfile.in) upload complete. download with:"
    uri <- getTermLine src
    _uri2 <- getTermLine src
    _uri3 <- getTermLine src
    _uri4 <- getTermLine src

    logNote "receiving"
    dst #$> ("/_files_folder " <> dstFiles, id, "ok")
    dst #$> ("/_temp_folder " <> tmpFile dst "dst_xftp_temp", id, "ok")
    dst ##> ("/_download 1 " <> uri <> " testfile.out")
    dst <## "started standalone receiving file 1 (testfile.out)"
    -- silent progress events
    threadDelay 250000
    dst <## "completed standalone receiving file 1 (testfile.out)"
    srcBody <- B.readFile (srcFiles </> "testfile.in")
    B.readFile (dstFiles </> "testfile.out") `shouldReturn` srcBody

testXFTPStandaloneCancelRcv :: HasCallStack => TestParams -> IO ()
testXFTPStandaloneCancelRcv = testChat2 aliceProfile aliceDesktopProfile $ \src dst -> do
  withXFTPServer src $ do
    let srcFile = tmpFile src "testfile.in"
    xftpCLI ["rand", srcFile, "17mb"] `shouldReturn` ["File created: " <> srcFile]

    logNote "sending"
    src ##> ("/_upload 1 " <> srcFile)
    src <## "started standalone uploading file 1 (testfile.in)"
    -- silent progress events
    threadDelay 250000
    src <## "file 1 (testfile.in) uploaded, preparing redirect file 2"
    src <## "file 1 (testfile.in) upload complete. download with:"
    uri <- getTermLine src
    _uri2 <- getTermLine src
    _uri3 <- getTermLine src
    _uri4 <- getTermLine src

    logNote "receiving"
    let dstFile = tmpFile dst "testfile.out"
    dst ##> ("/_download 1 " <> uri <> " " <> dstFile)
    dst <## "started standalone receiving file 1 (testfile.out)"
    threadDelay 25000 -- give workers some time to avoid internal errors from starting tasks
    logNote "cancelling"
    dst ##> "/fc 1"
    dst <## "cancelled receiving file 1 (testfile.out)"
    threadDelay 25000
    doesFileExist dstFile `shouldReturn` False

testCloseFileTimeLimit :: HasCallStack => TestParams -> IO ()
testCloseFileTimeLimit ps =
  withNewTestChat ps "alice" aliceProfile $ \TestCC {chatController = cc} -> do
    Right h <- runReaderT (runExceptT $ getFileHandle 1 (tmpFile ps "test.txt") rcvFiles AppendMode) cc
    r <- holdDuring (withHandle_ "testCloseFileTimeLimit" h . const) (timeout 100000 $ runReaderT (closeFileHandle 1 rcvFiles) cc)
    hClose h
    r `shouldBe` Nothing

testMediaSizes :: HasCallStack => TestParams -> IO ()
testMediaSizes =
  testChat3 aliceProfile bobProfile cathProfile $ \alice bob cath -> withXFTPServer alice $ do
    connectUsers alice bob
    connectUsers bob cath
    mapM_ (measureMedia True) [alice, bob, cath]
    let preview = previewDataUri (16, 9)
        fromPreview = Just $ CIMedia 16 9 CIMSPreview
        fromFile = Just $ CIMedia 1280 720 CIMSFile
    alice ##> ("/_send @2 json [" <> imageJSON "./tests/fixtures/test.jpg" "photo" preview <> "]")
    alice <# "@bob photo"
    alice <# "/f @bob ./tests/fixtures/test.jpg"
    alice <## "use /fc 1 to cancel sending"
    bob <# "alice> photo"
    bob <# "alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
    bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
    alice <## "completed uploading file 1 (test.jpg) for bob"
    lastItemMedia alice 2 `shouldReturn` fromFile
    lastItemMedia bob 2 `shouldReturn` fromPreview
    bob ##> ("/fr 1 " <> tmpDir bob)
    bob
      <### [ ConsoleString $ "saving file 1 from alice to " <> tmpFile bob "test.jpg",
             "started receiving file 1 (test.jpg) from alice"
           ]
    bob <## "completed receiving file 1 (test.jpg) from alice"
    lastItemMedia bob 2 `shouldReturn` fromFile
    bob `send` "@cath <- @alice photo"
    bob <# "@cath <- @alice"
    bob <## "      photo"
    bob <# ("/f @cath " <> tmpFile bob "test.jpg")
    bob <## "use /fc 2 to cancel sending"
    cath <# "bob> -> forwarded"
    cath <## "      photo"
    cath <# "bob> sends file test.jpg (136.5 KiB / 139737 bytes)"
    cath <## "use /fr 1 [<dir>/ | <path>] to receive it"
    bob <## "completed uploading file 2 (test.jpg) for cath"
    lastItemMedia bob 3 `shouldReturn` fromFile
    lastItemMedia cath 2 `shouldReturn` fromPreview
    alice ##> ("/_send @2 json [" <> videoJSON preview <> "]")
    alice <# "@bob video"
    bob <# "alice> video"
    lastItemMedia bob 2 `shouldReturn` fromPreview
    alice ##> ("/_send @2 json [" <> linkJSON preview <> "]")
    alice <# "@bob https://simplex.chat"
    bob <# "alice> https://simplex.chat"
    lastItemMedia bob 2 `shouldReturn` fromPreview

testMediaSizesEncrypted :: HasCallStack => TestParams -> IO ()
testMediaSizesEncrypted =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    mapM_ (measureMedia True) [alice, bob]
    src <- jpegWithExif 6 <$> B.readFile "./tests/fixtures/test.jpg"
    let srcPath = tmpFile alice "alice/photo.jpg"
        bobDir = tmpFile bob "bob/"
        upright = Just $ CIMedia 720 1280 CIMSFile
    createDirectoryIfMissing True $ tmpFile alice "alice/"
    createDirectoryIfMissing True bobDir
    WFResult cfArgs <- chatWriteFile (chatController alice) srcPath src
    let fileJSON = LB.unpack $ J.encode $ CryptoFile srcPath $ Just cfArgs
    withXFTPServer alice $ do
      connectUsers alice bob
      alice ##> ("/_send @2 json [{\"msgContent\": {\"type\": \"image\", \"text\": \"\", \"image\": \"" <> previewDataUri (16, 9) <> "\"}, \"fileSource\": " <> fileJSON <> "}]")
      alice <# ("/f @bob " <> srcPath)
      alice <## "use /fc 1 to cancel sending"
      bob <# "alice> sends file photo.jpg (136.5 KiB / 139773 bytes)"
      bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
      lastItemMedia alice 2 `shouldReturn` upright
      lastItemMedia bob 2 `shouldReturn` Just (CIMedia 16 9 CIMSPreview)
      bob ##> ("/fr 1 encrypt=on " <> bobDir)
      bob
        <### [ ConsoleString $ "saving file 1 from alice to " <> bobDir <> "photo.jpg",
               "started receiving file 1 (photo.jpg) from alice"
             ]
      alice <## "completed uploading file 1 (photo.jpg) for bob"
      bob <## "completed receiving file 1 (photo.jpg) from alice"
      _cfArgs <- getTermLine bob
      lastItemMedia bob 2 `shouldReturn` upright

testMediaSizeSMPFile :: HasCallStack => TestParams -> IO ()
testMediaSizeSMPFile =
  testChatCfg2 cfg aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    measureMedia True bob
    logo <- B.readFile "./tests/fixtures/logo.jpg"
    let image = MCImage "" $ ImageData $ T.pack $ previewDataUri (16, 9)
        fileInv = FileInvitation "logo.jpg" (toInteger $ B.length logo) Nothing Nothing (Just IFMOffer) Nothing Nothing
    sharedMsgId <- sendRawMessage alice 2 $ XMsgNew (mcSimple image :: MsgContainer) {file = Just fileInv}
    bob <# "alice> sends file logo.jpg (31.3 KiB / 32080 bytes)"
    bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
    lastItemMedia bob 2 `shouldReturn` Just (CIMedia 16 9 CIMSPreview)
    bob ##> ("/fr 1 encrypt=on " <> tmpDir bob)
    bob <## ("saving file 1 from alice to " <> tmpFile bob "logo.jpg")
    forM_ (zip [1 ..] $ chunksOf (fromInteger $ fileChunkSize cfg) logo) $ \(chunkNo, chunk) ->
      sendRawMessage alice 2 $ BFileChunk sharedMsgId $ FileChunk chunkNo chunk
    bob <## "started receiving file 1 (logo.jpg) from alice"
    bob <## "completed receiving file 1 (logo.jpg) from alice"
    _cfArgs <- getTermLine bob
    lastItemMedia bob 2 `shouldReturn` Just (CIMedia 200 200 CIMSFile)
  where
    cfg = testCfg {fileChunkSize = 8000}
    chunksOf n bytes
      | B.null bytes = []
      | otherwise = B.take n bytes : chunksOf n (B.drop n bytes)

testMediaSizeKeptOrNone :: HasCallStack => TestParams -> IO ()
testMediaSizeKeptOrNone =
  testChat2 aliceProfile bobProfile $ \alice bob -> withXFTPServer alice $ do
    connectUsers alice bob
    mapM_ (measureMedia True) [alice, bob]
    let fromPreview = Just $ CIMedia 16 9 CIMSPreview
    alice ##> ("/_send @2 json [" <> imageJSON "./tests/fixtures/test.jpg" "" "data:image/png;base64,AAAA" <> "]")
    alice <# "/f @bob ./tests/fixtures/test.jpg"
    alice <## "use /fc 1 to cancel sending"
    bob <# "alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
    bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
    alice <## "completed uploading file 1 (test.jpg) for bob"
    lastItemMedia bob 2 `shouldReturn` Nothing
    bob ##> ("/fr 1 " <> tmpDir bob)
    bob
      <### [ ConsoleString $ "saving file 1 from alice to " <> tmpFile bob "test.jpg",
             "started receiving file 1 (test.jpg) from alice"
           ]
    bob <## "completed receiving file 1 (test.jpg) from alice"
    lastItemMedia bob 2 `shouldReturn` Just (CIMedia 1280 720 CIMSFile)
    let commented = tmpFile alice "alice/commented.jpg"
    createDirectoryIfMissing True $ tmpFile alice "alice/"
    B.writeFile commented . jpegWithComment 20000 =<< B.readFile "./tests/fixtures/logo.jpg"
    alice ##> ("/_send @2 json [" <> imageJSON commented "" (previewDataUri (16, 9)) <> "]")
    alice <# ("/f @bob " <> commented)
    alice <## "use /fc 2 to cancel sending"
    bob <# "alice> sends file commented.jpg (50.9 KiB / 52084 bytes)"
    bob <## "use /fr 2 [<dir>/ | <path>] to receive it"
    alice <## "completed uploading file 2 (commented.jpg) for bob"
    lastItemMedia alice 2 `shouldReturn` fromPreview
    lastItemMedia bob 2 `shouldReturn` fromPreview
    bob ##> ("/fr 2 " <> tmpDir bob)
    bob
      <### [ ConsoleString $ "saving file 2 from alice to " <> tmpFile bob "commented.jpg",
             "started receiving file 2 (commented.jpg) from alice"
           ]
    bob <## "completed receiving file 2 (commented.jpg) from alice"
    lastItemMedia bob 2 `shouldReturn` fromPreview
    alice ##> ("/_send @2 json [" <> linkJSON ("data:image/jpg;base64," <> B.unpack (B64.encode $ previewPng (16, 9))) <> "]")
    alice <# "@bob https://simplex.chat"
    bob <# "alice> https://simplex.chat"
    lastItemMedia alice 2 `shouldReturn` Nothing
    lastItemMedia bob 2 `shouldReturn` Nothing
  where
    jpegWithComment size jpeg = B.take 2 jpeg <> "\xFF\xFE" <> be 2 (size + 2) <> B.replicate size ' ' <> B.drop 2 jpeg

testMediaSizeWebP :: HasCallStack => TestParams -> IO ()
testMediaSizeWebP =
  testChat2 aliceProfile bobProfile $ \alice bob -> withXFTPServer alice $ do
    connectUsers alice bob
    measureMedia True alice
    let webp = "./cbits/media-sandbox/libwebp/webp_js/test_webp_wasm.webp"
    alice ##> ("/_send @2 json [" <> imageJSON webp "" (previewDataUri (16, 3)) <> "]")
    alice <# ("/f @bob " <> webp)
    alice <## "use /fc 1 to cancel sending"
    bob <# "alice> sends file test_webp_wasm.webp (1.3 MiB / 1321542 bytes)"
    bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
    alice <## "completed uploading file 1 (test_webp_wasm.webp) for bob"
    lastItemMedia alice 2 `shouldReturn` Just (CIMedia 2048 396 CIMSFile)

testMediaSizeEdited :: HasCallStack => TestParams -> IO ()
testMediaSizeEdited =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    connectUsers alice bob
    mapM_ (measureMedia True) [alice, bob]
    alice ##> ("/_send @2 json [" <> linkJSON (previewDataUri (16, 9)) <> "]")
    alice <# "@bob https://simplex.chat"
    bob <# "alice> https://simplex.chat"
    linkItemId <- lastItemId alice
    alice ##> ("/_update item @2 " <> linkItemId <> " json {\"msgContent\": " <> linkContentJSON (previewDataUri (9, 16)) <> ", \"mentions\": {}}")
    alice <# "@bob [edited] https://simplex.chat"
    bob <# "alice> [edited] https://simplex.chat"
    lastItemMedia alice 2 `shouldReturn` Just (CIMedia 9 16 CIMSPreview)
    lastItemMedia bob 2 `shouldReturn` Just (CIMedia 9 16 CIMSPreview)
    mapM_ (measureMedia False) [alice, bob]
    alice ##> ("/_update item @2 " <> linkItemId <> " json {\"msgContent\": " <> linkContentJSON (previewDataUri (9, 16)) <> ", \"mentions\": {}, \"priority\": -1}")
    alice <# "@bob [edited] https://simplex.chat"
    bob <# "alice> [edited] https://simplex.chat"
    lastItemMedia alice 2 `shouldReturn` Just (CIMedia 9 16 CIMSPreview)
    lastItemMedia bob 2 `shouldReturn` Just (CIMedia 9 16 CIMSPreview)

testMediaSizeGroupEdited :: HasCallStack => TestParams -> IO ()
testMediaSizeGroupEdited =
  testChat3 aliceProfile bobProfile cathProfile $ \alice bob cath -> do
    createGroup3 "team" alice bob cath
    threadDelay 1000000
    mapM_ (measureMedia True) [alice, bob, cath]
    alice ##> ("/_send #1 json [" <> linkJSON (previewDataUri (16, 9)) <> "]")
    alice <# "#team https://simplex.chat"
    concurrently_
      (bob <# "#team alice> https://simplex.chat")
      (cath <# "#team alice> https://simplex.chat")
    linkItemId <- lastItemId alice
    alice ##> ("/_update item #1 " <> linkItemId <> " json {\"msgContent\": " <> linkContentJSON (previewDataUri (9, 16)) <> ", \"mentions\": {}}")
    alice <# "#team [edited] https://simplex.chat"
    concurrently_
      (bob <# "#team alice> [edited] https://simplex.chat")
      (cath <# "#team alice> [edited] https://simplex.chat")
    forM_ [alice, bob, cath] $ \cc -> chatLastItemMedia cc (ChatRef CTGroup 1 Nothing) `shouldReturn` Just (CIMedia 9 16 CIMSPreview)
    mapM_ (measureMedia False) [alice, bob, cath]
    alice ##> ("/_update item #1 " <> linkItemId <> " json {\"msgContent\": " <> linkContentJSON (previewDataUri (9, 16)) <> ", \"mentions\": {}, \"priority\": -1}")
    alice <# "#team [edited] https://simplex.chat"
    concurrently_
      (bob <# "#team alice> [edited] https://simplex.chat")
      (cath <# "#team alice> [edited] https://simplex.chat")
    forM_ [alice, bob, cath] $ \cc -> chatLastItemMedia cc (ChatRef CTGroup 1 Nothing) `shouldReturn` Just (CIMedia 9 16 CIMSPreview)
    alice ##> ("/_update item #1 " <> linkItemId <> " json {\"msgContent\": " <> linkContentJSON' "SimpleX Chat" (previewDataUri (9, 16)) <> ", \"mentions\": {}}")
    alice <# "#team [edited] SimpleX Chat"
    concurrently_
      (bob <# "#team alice> [edited] SimpleX Chat")
      (cath <# "#team alice> [edited] SimpleX Chat")
    forM_ [alice, bob, cath] $ \cc -> chatLastItemMedia cc (ChatRef CTGroup 1 Nothing) `shouldReturn` Just (CIMedia 9 16 CIMSPreview)

testMediaSizeCaptionEdited :: HasCallStack => TestParams -> IO ()
testMediaSizeCaptionEdited =
  testChat2 aliceProfile bobProfile $ \alice bob -> withXFTPServer alice $ do
    connectUsers alice bob
    mapM_ (measureMedia True) [alice, bob]
    let sent = tmpFile alice "alice/photo.jpg"
        received = tmpFile bob "photo.jpg"
        preview = previewDataUri (16, 9)
        fromFile = Just $ CIMedia 1280 720 CIMSFile
    createDirectoryIfMissing True $ tmpFile alice "alice/"
    copyFile "./tests/fixtures/test.jpg" sent
    alice ##> ("/_send @2 json [" <> imageJSON sent "photo" preview <> "]")
    alice <# "@bob photo"
    alice <# ("/f @bob " <> sent)
    alice <## "use /fc 1 to cancel sending"
    bob <# "alice> photo"
    bob <# "alice> sends file photo.jpg (136.5 KiB / 139737 bytes)"
    bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
    alice <## "completed uploading file 1 (photo.jpg) for bob"
    bob ##> ("/fr 1 " <> tmpDir bob)
    bob
      <### [ ConsoleString $ "saving file 1 from alice to " <> received,
             "started receiving file 1 (photo.jpg) from alice"
           ]
    bob <## "completed receiving file 1 (photo.jpg) from alice"
    imageItemId <- lastItemId alice
    forM_ [sent, received] $ copyFile "./tests/fixtures/logo.jpg"
    let edit text image = do
          alice ##> ("/_update item @2 " <> imageItemId <> " json {\"msgContent\": {\"type\": \"image\", \"text\": \"" <> text <> "\", \"image\": \"" <> image <> "\"}, \"mentions\": {}}")
          alice <# ("@bob [edited] " <> text)
          bob <# ("alice> [edited] " <> text)
    edit "caption" preview
    forM_ [alice, bob] $ \cc -> lastItemMedia cc 2 `shouldReturn` fromFile
    mapM_ (measureMedia False) [alice, bob]
    edit "another caption" preview
    forM_ [alice, bob] $ \cc -> lastItemMedia cc 2 `shouldReturn` fromFile
    mapM_ (measureMedia True) [alice, bob]
    edit "another caption" (previewDataUri (9, 16))
    forM_ [alice, bob] $ \cc -> lastItemMedia cc 2 `shouldReturn` fromFile
    mapM_ (measureMedia False) [alice, bob]
    edit "another caption" preview
    forM_ [alice, bob] $ \cc -> lastItemMedia cc 2 `shouldReturn` fromFile
    alice ##> ("/_update item @2 " <> imageItemId <> " json {\"msgContent\": {\"type\": \"text\", \"text\": \"text\"}, \"mentions\": {}}")
    alice <# "@bob [edited] text"
    bob <# "alice> [edited] text"
    forM_ [alice, bob] $ \cc -> lastItemMedia cc 2 `shouldReturn` Nothing

testMediaSizeRequestUpdated :: HasCallStack => TestParams -> IO ()
testMediaSizeRequestUpdated =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    alice ##> "/ad"
    (sLink, _) <- getContactLinks alice True
    measureMedia True alice
    let sendRequest text previewSize = do
          mc <- either fail pure $ J.eitherDecode $ LB.pack $ linkContentJSON' text $ previewDataUri previewSize
          sendAddressRequest bob sLink $ encodeConnInfo $ XContact bobProfile Nothing (Just $ XContactId "media-request") Nothing (Just (SharedMsgId "media-request-msg", mc))
        receiveRequest = do
          alice <## "bob (Bob) wants to connect to you!"
          alice <## "to accept: /ac bob"
          alice <## "to reject: /rc bob (the sender will NOT be notified)"
    sendRequest "https://simplex.chat" (16, 9)
    alice <# "bob> https://simplex.chat"
    receiveRequest
    lastItemMedia alice 2 `shouldReturn` Just (CIMedia 16 9 CIMSPreview)
    sendRequest "https://simplex.chat" (9, 16)
    alice <# "bob> [edited] https://simplex.chat"
    receiveRequest
    lastItemMedia alice 2 `shouldReturn` Just (CIMedia 9 16 CIMSPreview)
    measureMedia False alice
    sendRequest "SimpleX Chat" (9, 16)
    alice <# "bob> [edited] SimpleX Chat"
    receiveRequest
    lastItemMedia alice 2 `shouldReturn` Just (CIMedia 9 16 CIMSPreview)

testMediaSizeWelcome :: HasCallStack => TestParams -> IO ()
testMediaSizeWelcome =
  testChat2 aliceProfile bobProfile $ \alice bob -> do
    measureMedia True bob
    alice ##> "/ad"
    (shortLink, fullLink) <- getContactLinks alice True
    alice ##> ("/auto_accept on json " <> linkContentJSON (previewDataUri (16, 9)))
    alice <## "auto_accept on"
    alice <## "auto reply:"
    alice <## "https://simplex.chat"
    bob ##> ("/_connect plan 1 " <> shortLink)
    bob <## "contact address: ok to connect"
    contactSLinkData <- getTermLine bob
    bob ##> ("/_prepare contact 1 " <> fullLink <> " " <> shortLink <> " " <> contactSLinkData)
    bob <## "alice: contact is prepared"
    lastItemMedia bob 2 `shouldReturn` Just (CIMedia 16 9 CIMSPreview)

testMediaSizesNotes :: HasCallStack => TestParams -> IO ()
testMediaSizesNotes ps =
  withNewTestChat ps "alice" aliceProfile $ \alice -> do
    createCCNoteFolder alice
    let files = tmpFile ps "app_files"
        noteMedia = chatLastItemMedia alice $ ChatRef CTLocal 1 Nothing
    alice ##> ("/_files_folder " <> files)
    alice <## "ok"
    measureMedia True alice
    copyFile "./tests/fixtures/test.jpg" (files </> "test.jpg")
    alice ##> ("/_create *1 json [" <> imageJSON "test.jpg" "" (previewDataUri (16, 9)) <> "]")
    alice <# "* file 1 (test.jpg)"
    noteMedia `shouldReturn` Just (CIMedia 1280 720 CIMSFile)
    alice ##> ("/_create *1 json [" <> linkJSON (previewDataUri (16, 9)) <> "]")
    alice <# "* https://simplex.chat"
    noteMedia `shouldReturn` Just (CIMedia 16 9 CIMSPreview)
    linkItemId <- lastItemId alice
    let update content = do
          r <- sendChatCmdStr (chatController alice) ("/_update item *1 " <> linkItemId <> " json {\"msgContent\": " <> content <> ", \"mentions\": {}}")
          case r of
            Right CRChatItemUpdated {} -> pure ()
            _ -> fail $ "not updated: " <> show r
    update $ linkContentJSON (previewDataUri (9, 16))
    noteMedia `shouldReturn` Just (CIMedia 9 16 CIMSPreview)
    measureMedia False alice
    update $ linkContentJSON' "SimpleX Chat" (previewDataUri (9, 16))
    noteMedia `shouldReturn` Just (CIMedia 9 16 CIMSPreview)

testMediaSizesOff :: HasCallStack => TestParams -> IO ()
testMediaSizesOff =
  testChat2 aliceProfile bobProfile $ \alice bob -> withXFTPServer alice $ do
    connectUsers alice bob
    alice ##> ("/_send @2 json [" <> imageJSON "./tests/fixtures/test.jpg" "" (previewDataUri (16, 9)) <> "]")
    alice <# "/f @bob ./tests/fixtures/test.jpg"
    alice <## "use /fc 1 to cancel sending"
    bob <# "alice> sends file test.jpg (136.5 KiB / 139737 bytes)"
    bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
    alice <## "completed uploading file 1 (test.jpg) for bob"
    bob ##> ("/fr 1 " <> tmpDir bob)
    bob
      <### [ ConsoleString $ "saving file 1 from alice to " <> tmpFile bob "test.jpg",
             "started receiving file 1 (test.jpg) from alice"
           ]
    bob <## "completed receiving file 1 (test.jpg) from alice"
    lastItemMedia alice 2 `shouldReturn` Nothing
    lastItemMedia bob 2 `shouldReturn` Nothing
    mapM_ (measureMedia True) [alice, bob]
    lastItemMedia alice 2 `shouldReturn` Nothing
    lastItemMedia bob 2 `shouldReturn` Nothing

testMediaSizesOptIn :: HasCallStack => TestParams -> IO ()
testMediaSizesOptIn ps =
  withNewTestChatOpts ps testOpts {coreOptions = testCoreOpts {maintenance = True}} "alice" aliceProfile $ \alice@TestCC {chatController = cc} -> do
    alice ##> "/_start main=on media_sizes=on"
    alice <## "chat started"
    readTVarIO (measureMediaSizes cc) `shouldReturn` True
    alice ##> "/_stop"
    alice <## "chat stopped"
    alice ##> "/_start main=on"
    alice <## "chat started"
    readTVarIO (measureMediaSizes cc) `shouldReturn` False

testMediaSizeTimeLimits :: IO ()
testMediaSizeTimeLimits = do
  let png = previewPng (16, 9)
      slow delay = readerInput png $ \offset p n -> threadDelay delay >> bytesReader png offset p n
  (previewMediaTimeoutMs defaultChatConfig, fileMediaTimeoutMs defaultChatConfig) `shouldBe` (5, 20)
  pictureMedia (mediaLimits $ previewMediaTimeoutMs testCfg) CIMSPreview (slow 20000) `shouldReturn` Just (CIMedia 16 9 CIMSPreview)
  pictureMedia (mediaLimits $ fileMediaTimeoutMs testCfg) CIMSFile (slow 50000) `shouldReturn` Just (CIMedia 16 9 CIMSFile)
  pictureMedia (mediaLimits $ previewMediaTimeoutMs defaultChatConfig) CIMSPreview (slow 20000) `shouldReturn` Nothing
  pictureMedia (mediaLimits $ fileMediaTimeoutMs defaultChatConfig) CIMSFile (slow 50000) `shouldReturn` Nothing

testMediaSizesFixtures :: HasCallStack => TestParams -> IO ()
testMediaSizesFixtures ps = do
  events <- newTVarIO []
  withNewTestChat ps "alice" aliceProfile $ \alice ->
    withNewTestChatCfg ps testCfg {chatHooks = defaultChatHooks {eventHook = Just $ \_ evt -> evt <$ recordMediaEvent events evt}} "bob" bobProfile $ \bob -> withXFTPServer ps $ do
      setRelativePaths alice (tmpFile alice "alice_files") (tmpFile alice "alice_xftp")
      setRelativePaths bob (tmpFile bob "bob_files") (tmpFile bob "bob_xftp")
      connectUsers alice bob
      mapM_ (measureMedia True) [alice, bob]
      B.writeFile (tmpFile alice "alice_files" </> "photo.jpg") . jpegWithExif 6 =<< B.readFile "./tests/fixtures/test.jpg"
      let preview = previewDataUri (40, 30)
      eventsFixture "media/receive" events $ do
        apiFixture "media/send" alice [] FixtureRequests {frMarkdown = [], frUris = [], frCommands = map (\json -> "/_send @2 json [" <> json <> "]") [imageJSON "photo.jpg" "photo" preview, videoJSON preview, linkJSON preview]}
        bob <# "alice> photo"
        bob <# "alice> sends file photo.jpg (136.5 KiB / 139773 bytes)"
        bob <## "use /fr 1 [<dir>/ | <path>] to receive it"
        bob <# "alice> video"
        bob <# "alice> https://simplex.chat"
        alice <## "completed uploading file 1 (photo.jpg) for bob"
        bob ##> "/fr 1"
        bob
          <### [ "saving file 1 from alice to photo.jpg",
                 "started receiving file 1 (photo.jpg) from alice"
               ]
        bob <## "completed receiving file 1 (photo.jpg) from alice"
      lastItemMedia bob 2 `shouldReturn` Just (CIMedia 40 30 CIMSPreview)
  where
    recordMediaEvent events evt = case evt of
      Right CEvtNewChatItems {} -> recordEvent events evt
      Right CEvtRcvFileComplete {} -> recordEvent events evt
      _ -> pure ()

measureMedia :: Bool -> TestCC -> IO ()
measureMedia measuring TestCC {chatController = cc} = atomically $ writeTVar (measureMediaSizes cc) measuring

lastItemMedia :: TestCC -> ContactId -> IO (Maybe CIMedia)
lastItemMedia cc contactId = chatLastItemMedia cc $ ChatRef CTDirect contactId Nothing

chatLastItemMedia :: TestCC -> ChatRef -> IO (Maybe CIMedia)
chatLastItemMedia TestCC {chatController = cc} chatRef = do
  r <- execChatCommand' (APIGetChat chatRef Nothing (CPLast 1) Nothing) 0 `runReaderT` cc
  case r of
    Right (CRApiChat _ (AChat _ Chat {chatItems = [CChatItem _ ChatItem {media}]}) _) -> pure media
    _ -> fail $ "no item: " <> show r

previewPng :: (Int, Int) -> B.ByteString
previewPng = LB.toStrict . encodePng . gradient

previewDataUri :: (Int, Int) -> String
previewDataUri size = "data:image/png;base64," <> B.unpack (B64.encode $ previewPng size)

imageJSON :: FilePath -> String -> String -> String
imageJSON path text preview = "{\"filePath\": \"" <> path <> "\", \"msgContent\": {\"type\": \"image\", \"text\": \"" <> text <> "\", \"image\": \"" <> preview <> "\"}}"

videoJSON :: String -> String
videoJSON preview = "{\"msgContent\": {\"type\": \"video\", \"text\": \"video\", \"image\": \"" <> preview <> "\", \"duration\": 3}}"

linkJSON :: String -> String
linkJSON preview = "{\"msgContent\": " <> linkContentJSON preview <> "}"

linkContentJSON :: String -> String
linkContentJSON = linkContentJSON' "https://simplex.chat"

linkContentJSON' :: String -> String -> String
linkContentJSON' text preview = "{\"type\": \"link\", \"text\": \"" <> text <> "\", \"preview\": {\"uri\": \"https://simplex.chat\", \"title\": \"SimpleX Chat\", \"description\": \"SimpleX Chat\", \"image\": \"" <> preview <> "\"}}"

sendRawMessage :: MsgEncodingI e => TestCC -> ContactId -> ChatMsgEvent e -> IO SharedMsgId
sendRawMessage cc contactId event = withCCUser cc $ \user -> do
  ct <- getTestCCContact cc contactId
  runExceptT (sendDirectContactMessage user ct event) `runReaderT` chatController cc
    >>= either (fail . show) (\(SndMessage {sharedMsgId}, _) -> pure sharedMsgId)
