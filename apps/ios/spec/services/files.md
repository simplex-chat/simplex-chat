# SimpleX Chat iOS -- File Transfer Service

> Technical specification for file transfer: inline/XFTP protocols, auto-receive thresholds, CryptoFile encryption, and file constants.
>
> Related specs: [Compose Module](../client/compose.md) | [Chat View](../client/chat-view.md) | [API Reference](../api.md) | [Database](../database.md) | [README](../README.md)
> Related product: [Product Overview](../../product/README.md)

**Source:** [`FileUtils.swift`](../../SimpleXChat/FileUtils.swift) | [`CryptoFile.swift`](../../SimpleXChat/CryptoFile.swift) | [`ChatTypes.swift`](../../SimpleXChat/ChatTypes.swift) | [`AppAPITypes.swift`](../../Shared/Model/AppAPITypes.swift) | [`SimpleXAPI.swift`](../../Shared/Model/SimpleXAPI.swift)

---

## Table of Contents

1. [Overview](#1-overview)
2. [Transfer Methods](#2-transfer-methods)
3. [Auto-Receive Thresholds](#3-auto-receive-thresholds)
4. [File Size Constants](#4-file-size-constants)
5. [Image Handling](#5-image-handling)
6. [Voice Messages](#6-voice-messages)
7. [CryptoFile -- At-Rest Encryption](#7-cryptofile)
8. [File Storage Paths](#8-file-storage-paths)
9. [File Lifecycle](#9-file-lifecycle)
10. [API Commands](#10-api-commands)

---

## 1. Overview

SimpleX Chat supports two file transfer methods depending on file size:

```
File ≤ 255KB (inline)
├── Base64 encoded directly in SMP message
├── Single message delivery
└── No extra server infrastructure needed

File > 255KB up to 1GB (XFTP)
├── Encrypted and chunked
├── Uploaded to XFTP relay servers
├── Recipient downloads chunks from relays
└── Files auto-deleted from relays after download or expiry
```

All files are end-to-end encrypted. The XFTP protocol adds a second encryption layer on top of the SMP channel encryption.

---

## 2. Transfer Methods

### Inline Transfer

- Files up to [`MAX_IMAGE_SIZE`](../../SimpleXChat/FileUtils.swift#L18) (255KB) are base64-encoded and embedded directly in the SMP message body
- No additional protocol or server needed
- Delivered with the same reliability guarantees as regular messages
- Used primarily for compressed images

### XFTP Transfer

For files exceeding the inline threshold (up to [`MAX_FILE_SIZE_XFTP`](../../SimpleXChat/FileUtils.swift#L32) = 1GB):

1. **Sender side**:
   - File is AES-encrypted with a random key
   - Encrypted file is split into chunks
   - Chunks are uploaded to one or more XFTP relay servers
   - File metadata (key, chunk locations) sent to recipient via SMP message

2. **Recipient side**:
   - Receives file metadata via SMP
   - Downloads chunks from XFTP relays
   - Reassembles and decrypts the file

3. **Cleanup**:
   - XFTP relays delete chunks after download or after expiry period
   - No persistent storage on relays

### SMP Transfer (legacy)

[`MAX_FILE_SIZE_SMP`](../../SimpleXChat/FileUtils.swift#L43) (8MB) exists as a constant for larger inline transfers through SMP, used in specific scenarios.

---

## 3. Auto-Receive Thresholds

Files below certain size thresholds are automatically accepted and downloaded without user confirmation:

| Media Type | Auto-Receive Threshold | Constant | Line |
|------------|----------------------|----------|------|
| Images | 510 KB | [`MAX_IMAGE_SIZE_AUTO_RCV`](../../SimpleXChat/FileUtils.swift#L23) | [L23](../../SimpleXChat/FileUtils.swift#L23) |
| Voice messages | 510 KB | [`MAX_VOICE_SIZE_AUTO_RCV`](../../SimpleXChat/FileUtils.swift#L26) | [L26](../../SimpleXChat/FileUtils.swift#L26) |
| Video | 1023 KB | [`MAX_VIDEO_SIZE_AUTO_RCV`](../../SimpleXChat/FileUtils.swift#L29) | [L29](../../SimpleXChat/FileUtils.swift#L29) |
| Other files | Not auto-received | Requires manual acceptance | -- |

### Behavior

- When a message with a file attachment arrives:
  1. Check if file size is below the auto-receive threshold for its type
  2. If below: automatically call [`setFileToReceive(fileId:, userApprovedRelays:, encrypted:)`](../../Shared/Model/AppAPITypes.swift#L168) followed by download
  3. If above: show download button in chat item, wait for user action
  4. User manually triggers download via [`receiveFile(fileId:, userApprovedRelays:, encrypted:, inline:)`](../../Shared/Model/AppAPITypes.swift#L167)

### Relay Approval

`userApprovedRelays` parameter: when the file is hosted on relays not in the user's configured server list, the user is asked for confirmation before connecting to unknown relays.

---

## [4. File Size Constants](../../SimpleXChat/FileUtils.swift#L18)

Defined in [`SimpleXChat/FileUtils.swift`](../../SimpleXChat/FileUtils.swift):

| Constant | Value | Line |
|----------|-------|------|
| `MAX_IMAGE_SIZE` | 261,120 (255 KB) | [L18](../../SimpleXChat/FileUtils.swift#L18) |
| `MAX_IMAGE_SIZE_AUTO_RCV` | 522,240 (510 KB) | [L23](../../SimpleXChat/FileUtils.swift#L23) |
| `MAX_VOICE_SIZE_AUTO_RCV` | 522,240 (510 KB) | [L26](../../SimpleXChat/FileUtils.swift#L26) |
| `MAX_VIDEO_SIZE_AUTO_RCV` | 1,047,552 (1023 KB) | [L29](../../SimpleXChat/FileUtils.swift#L29) |
| `MAX_FILE_SIZE_XFTP` | 1,073,741,824 (1 GB) | [L32](../../SimpleXChat/FileUtils.swift#L32) |
| `MAX_FILE_SIZE_LOCAL` | Int64.max (no limit) | [L41](../../SimpleXChat/FileUtils.swift#L41) |
| `MAX_FILE_SIZE_SMP` | 8,000,000 (~7.6 MB) | [L43](../../SimpleXChat/FileUtils.swift#L43) |
| `MAX_VOICE_MESSAGE_LENGTH` | 300 s (5 min) | [L45](../../SimpleXChat/FileUtils.swift#L45) |

```swift
// Image compression target for inline transfer
public let MAX_IMAGE_SIZE: Int64 = 261_120           // 255 KB

// Auto-receive thresholds
public let MAX_IMAGE_SIZE_AUTO_RCV: Int64 = 522_240  // 510 KB (2 * MAX_IMAGE_SIZE)
public let MAX_VOICE_SIZE_AUTO_RCV: Int64 = 522_240  // 510 KB (2 * MAX_IMAGE_SIZE)
public let MAX_VIDEO_SIZE_AUTO_RCV: Int64 = 1_047_552 // 1023 KB

// Transfer method limits
public let MAX_FILE_SIZE_XFTP: Int64 = 1_073_741_824 // 1 GB
public let MAX_FILE_SIZE_SMP: Int64 = 8_000_000       // ~7.6 MB
public let MAX_FILE_SIZE_LOCAL: Int64 = Int64.max      // No limit (local notes)

// Voice message constraints
public let MAX_VOICE_MESSAGE_LENGTH = TimeInterval(300) // 5 minutes (300 seconds)
```

---

## 5. Image Handling

### Compression Pipeline

1. User selects image (camera or photo library)
   - a picked, pasted or dropped file is prepared in the core's picture sandbox by one `chat_prepare_image` call
     (`preparePicture` of SimpleXChat/ImageUtils.swift), which returns the picture to send and its preview;
     an animation is sent as its file, and one beyond the limits of pictures from others as a file attachment;
     HEIC/HEIF and camera RAW, which the sandbox does not decode, are decoded by UIImage and resized as below,
     and any other format the sandbox does not recognise is refused with the alert
     "This picture format can't be added" / "Save the picture as a file and attach it." (ep, 25 Dec, S61 b),
     and as a profile picture or a wallpaper with the alert "This picture format can't be used" /
     "Choose a picture in another format." (ep, 25 Dec, S73 c);
     in the share extension, the picture is prepared within the memory the extension has left (`shareMemoryMB`),
     a picture beyond it is offered to send as a file, and a picture in a format the sandbox does not recognise
     shows the alert "This picture format can't be added" (ep, 25 Dec, S76 b)
2. Image is compressed to fit within [`MAX_IMAGE_SIZE`](../../SimpleXChat/FileUtils.swift#L18) (255KB):
   - Progressive JPEG compression with decreasing quality
   - Resize if dimensions are too large
3. Compressed image is base64-encoded into the message content
4. For larger images that cannot compress to 255KB: sent via XFTP

### Display

- Received pictures and data URIs are decoded in the core's picture sandbox through `chat_image_open`: views show them
  with `PictureView` (SimpleXChat/ImageUtils.swift), which reads the cache on the main thread and on a miss decodes
  the picture off it (`loadPicture`); a picture the sandbox refuses is not decoded again in the `PictureScope` of its
  screen: a chat's is new when the chat opens and the chat list's when the profile changes (`PictureScopes`), each
  presented screen, and the alert that opens a chat from a link each time it is shown (`showOpenChatAlert`), has its
  own (`NewPictureScope`), and every scope forgets its refusals when the app returns to the
  foreground (`clearRefusedPictures` on `UIApplication.willEnterForegroundNotification`, in AppDelegate.swift), not
  when it only becomes active again
- The website picture of a link preview is written to a temporary file and prepared in the sandbox as a picture from
  others, its preview only (`getLinkPreview`); a wallpaper file is decoded in the sandbox as a picked picture
  (`WallpaperType.uiImage`)
- `CIImageView` renders images in chat bubbles with aspect-fit sizing, decoded for the pixels of the bubble's width
  (`pictureBox`), or of the square of the chat list, with the aspect ratio of `mediaSize` (ep, 25 Dec): the stored
  media size when it is the file's, else the size in the received file's first 16 KB, when the file exists, read off
  the main thread when the bubble appears (`loadedPictureSize`), the bubble laid out from the next size until the read returns and again when it gives
  another shape, else the stored media size, else the preview's; a video's and a link preview's without the file's
  size; fitted to them, a bubble's height within the device's largest 2D texture side (`MAX_TEXTURE_SIDE`),
  16384 pixels on the Apple3 GPU family and later, 8192 on the A8 GPUs of iPad mini 4 and iPad Air 2, which run the app
  on iPadOS 15; the preview of a
  picture is opened for its size only (`previewSize`), and its frame is decoded only while the picture is not shown
- Tapping opens `FullScreenMediaView` with zoom/pan/share capabilities, with the picture decoded for the pixels of the
  screen unless the frame shown from the file covers the screen or is the whole picture (`fills`), again for a screen
  it does not cover, as after a rotation, and decoded whole, within that texture side
  (`wholePictureRequest`), once a zoom shows more than one screen pixel per pixel of that frame
  (`loadWholeWhenZoomedPast`); after a swipe, the widest cached frame of the next picture's file, such as its
  bubble's, is shown in place of its preview, and a narrower frame decoded later, such as the chat list's square,
  does not replace it (`largestCachedPicture`), while a preview wider than that frame, by its header's width
  (`previewSize`), is shown in place of the frame, and the frame is kept when that preview does not decode
  (`swipeTarget`); a played animation is shown from its file frame without either decode; only a frame
  decoded from the file stops either decode (`fileFrame`), a preview is shown still, never played, an item whose file
  does not decode shows the widest cached frame of its file in place of its preview, and one without such a frame is
  skipped in the swipe's direction, or full screen closes when none remains (`skipUndecodable`), a
  decode ended by its task's cancellation counting as no failure, and a preview is
  shown only until the file's frame, and neither decode is made for a file frame decoded for the whole-picture box
  (`decodedWhole`) or at the file's size (`filePictureSize`: the item's `media` with `sizeFrom` `file`; for an item
  without `media`, the size in the file's first 16 KB, read on each visit to the item, none when it lies past them);
  Share, Copy and Save decode it at its own size
- Previews are decoded in the box their view shows them in (`previewRequest` with a box): a profile picture, a quote
  (68 pt), a chat list's square, a reaction menu's avatar and a share extension chat's avatar in the box that covers
  their side (`previewCoverBox`), a square in the shape that `mediaSize` gives its item, compose previews within 80 × 60 pt, also in the share extension, whose picture
  preview is decoded within 60 pt of height and 4320 pixels of width, so that the extension creates no Metal device; a
  bubble and the full screen decode them whole
- Decoded pictures are cached by file and box in at most 128 MiB, previews by data URI and box in at most 64 MiB; for
  a new box, `PictureView` keeps showing the frame of the same picture, without a decode when it covers that box or is
  the whole picture (`LoadedPicture.whole`: it does not cover the box it was decoded for), and after that box's decode
  fails
- Thumbnail is displayed immediately; full-size loaded on demand for XFTP images

### Animated Images

- GIF and WebP animations are played by `AnimatedImageView` from the sandbox's frames, at most five at once
- Displayed inline with animation support

---

## 6. Voice Messages

### Recording

1. `ComposeVoiceView` manages the recording UI
2. `AudioRecPlay` handles `AVAudioRecorder` lifecycle
3. Recorded in compressed audio format
4. Maximum duration: [`MAX_VOICE_MESSAGE_LENGTH`](../../SimpleXChat/FileUtils.swift#L45) = 300 seconds (5 minutes)
5. Waveform data extracted for visualization

### Transfer

- Voice files up to [`MAX_VOICE_SIZE_AUTO_RCV`](../../SimpleXChat/FileUtils.swift#L26) (510KB) are auto-received
- Larger voice files follow standard file transfer flow
- Voice messages include waveform metadata for UI rendering

### Playback

- `CIVoiceView` / `FramedCIVoiceView` render voice messages
- Shows waveform visualization and play/pause control
- `ChatModel.stopPreviousRecPlay` ensures only one audio source plays at a time
- Playback position and progress tracked
- While a message plays or is paused mid-way, `CIVoiceView` shows `PlaybackSpeedButton` on the line of the message time:
  8 pt after the time in received bubbles, 7 pt before the status and time in sent bubbles,
  so that both visible gaps are equal; in the flat layout in the time's own box,
  after the status, edited mark and timer of `CIMetaView(timestampReplaced: true)`: the box is as wide as the time,
  the speed starts where the time started, and a wider speed extends past the box into the padding after the meta,
  so that the status and the slider keep their places; with the time hidden, one caption space before the status,
  edited mark and timer, at the end of a box as wide as the widest speed, so that they keep their places.
  A framed voice message without text (a reply or a forwarded message) shows it in the meta of `FramedItemView`,
  which holds the playback state of its `FramedCIVoiceView`: in a bubble 7 pt before the meta,
  which then leaves out its invisible status spacer (`CIMetaView` `statusSpacer`);
  in the flat layout as a voice message without a frame (`TerminalVoiceMeta`),
  and with the time hidden the meta keeps the speed's box while stopped too (`keepsWidth`),
  so that the quote and the header keep their width when playback starts.
  The chat list, framed voice messages with text and the recording preview show none.
  A tap sets 1× → 1.4× → 0.7× → 1×;
  a long press opens 0.5×, 0.7×, 1×, 1.4×, 2× and "More…"
  with the nine speeds of `PlaybackSpeed`, 2^(k/4) for k = -4...4.
  The speed holds for one playback and is set back to 1× when playback stops
- `AudioPlayer` sets `enableRate` before `prepareToPlay()` and plays at `PlaybackSpeed.rate`, which keeps the pitch

---

## [7. CryptoFile -- At-Rest Encryption](../../SimpleXChat/ChatTypes.swift#L4243)

When [`apiSetEncryptLocalFiles(enable: true)`](../../Shared/Model/SimpleXAPI.swift#L384) is configured, files stored on the device are AES-encrypted.

### [`CryptoFile`](../../SimpleXChat/ChatTypes.swift#L4243) Type

```swift
struct CryptoFile {
    var filePath: String
    var cryptoArgs: CryptoFileArgs?   // nil = unencrypted
}

struct CryptoFileArgs {
    var fileKey: String       // AES encryption key
    var fileNonce: String     // AES nonce/IV
}
```

> Defined in [`ChatTypes.swift` L4243](../../SimpleXChat/ChatTypes.swift#L4243) (`CryptoFile`) and [L4291](../../SimpleXChat/ChatTypes.swift#L4291) (`CryptoFileArgs`).

### Encryption Operations (C FFI)

Implemented in [`CryptoFile.swift`](../../SimpleXChat/CryptoFile.swift):

| Function | Purpose | Line |
|----------|---------|------|
| [`writeCryptoFile`](../../SimpleXChat/CryptoFile.swift#L18) | Write encrypted file, returns `CryptoFileArgs` | [L18](../../SimpleXChat/CryptoFile.swift#L18) |
| [`readCryptoFile`](../../SimpleXChat/CryptoFile.swift#L31) | Read and decrypt file, returns `Data` | [L31](../../SimpleXChat/CryptoFile.swift#L31) |
| [`encryptCryptoFile`](../../SimpleXChat/CryptoFile.swift#L54) | Encrypt existing file to new path | [L54](../../SimpleXChat/CryptoFile.swift#L54) |
| [`decryptCryptoFile`](../../SimpleXChat/CryptoFile.swift#L66) | Decrypt file to new path | [L66](../../SimpleXChat/CryptoFile.swift#L66) |

### Storage

- Encrypted files stored alongside unencrypted files in `Documents/files/`
- The `CryptoFileArgs` (key + nonce) are stored in the Haskell database, not on the filesystem
- Toggle via privacy settings: [`apiSetEncryptLocalFiles(enable:)`](../../Shared/Model/SimpleXAPI.swift#L384)

---

## [8. File Storage Paths](../../SimpleXChat/FileUtils.swift#L201)

### Directory Structure

| Function | Path | Line |
|----------|------|------|
| [`getAppFilesDirectory()`](../../SimpleXChat/FileUtils.swift#L210) | `Documents/files/` | [L210](../../SimpleXChat/FileUtils.swift#L210) |
| [`getTempFilesDirectory()`](../../SimpleXChat/FileUtils.swift#L201) | `Documents/temp_files/` | [L201](../../SimpleXChat/FileUtils.swift#L201) |
| [`getWallpaperDirectory()`](../../SimpleXChat/FileUtils.swift#L219) | `Documents/wallpapers/` | [L219](../../SimpleXChat/FileUtils.swift#L219) |
| [`getAppFilePath(_:)`](../../SimpleXChat/FileUtils.swift#L214) | `Documents/files/{filename}` | [L214](../../SimpleXChat/FileUtils.swift#L214) |
| [`getWallpaperFilePath(_:)`](../../SimpleXChat/FileUtils.swift#L223) | `Documents/wallpapers/{filename}` | [L223](../../SimpleXChat/FileUtils.swift#L223) |

```swift
func getAppFilesDirectory() -> URL    // Documents/files/
func getTempFilesDirectory() -> URL   // Documents/temp_files/
func getWallpaperDirectory() -> URL   // Documents/wallpapers/
```

### Path Management

- Downloaded files: `Documents/files/{filename}`
- Temporary files during transfer: `Documents/temp_files/`
- Wallpaper images: `Documents/wallpapers/`
- File paths are set via [`apiSetAppFilePaths(filesFolder:, tempFolder:, assetsFolder:)`](../../Shared/Model/SimpleXAPI.swift#L377) at startup

---

## 9. File Lifecycle

### Sending

```
1. User selects file/image/video in compose
2. ComposeView creates ComposedMessage with file reference
3. apiSendMessages() → Haskell core processes:
   a. File ≤ inline threshold: base64 encode into message
   b. File > inline threshold: start XFTP upload
4. Upload events:
   - ChatEvent.sndFileStart
   - ChatEvent.sndFileProgressXFTP (periodic progress)
   - ChatEvent.sndFileCompleteXFTP (upload done)
   - ChatEvent.sndFileError (on failure)
```

Each XFTP file of a sent item has a background task from the response to the send until `sndFileCompleteXFTP`, `sndFileError`, the cancellation of the file, the deletion of its item, or the task's expiration ([`beginFileUploadTasks`](../../Shared/Model/SimpleXAPI.swift#L606-L615), [`endFileUploadTask`](../../Shared/Model/SimpleXAPI.swift#L617-L620)). For a direct chat, the core sends `sndFileCompleteXFTP` after the file description is sent; for a group, after the file descriptions are queued.

While the chat is suspending, the agent continues the XFTP uploads started in foreground by this app process. The chat deletes the agent file of each upload after handling its completion or error, queueing the file descriptions of a completed upload first. The core sends `chatSuspended` after these deletions and the delivery of the queued messages, or at the suspend timeout. Uploads started while suspending or resumed from an earlier process are not awaited.

### Receiving

```
1. Message with file attachment arrives
2. Auto-receive check:
   a. Below threshold: automatic download starts
   b. Above threshold: user sees download button
3. User triggers download (or auto-triggered):
   - receiveFile(fileId:, userApprovedRelays:, encrypted:, inline:)
4. Download events:
   - ChatEvent.rcvFileStart
   - ChatEvent.rcvFileProgressXFTP (periodic progress)
   - ChatEvent.rcvFileComplete (download done)
   - ChatEvent.rcvFileError (on failure)
   - ChatEvent.rcvFileSndCancelled (sender cancelled)
```

### Cancellation

```swift
ChatCommand.cancelFile(fileId: Int64)
```

Cancels an in-progress upload or download. For XFTP transfers, also requests chunk deletion from relays.

### Cleanup

| Function | Purpose | Line |
|----------|---------|------|
| [`cleanupFile(_:)`](../../SimpleXChat/FileUtils.swift#L269) | Remove file associated with a chat item | [L269](../../SimpleXChat/FileUtils.swift#L269) |
| [`cleanupDirectFile(_:)`](../../SimpleXChat/FileUtils.swift#L262) | Remove file only for direct chats | [L262](../../SimpleXChat/FileUtils.swift#L262) |
| [`removeFile(_:)`](../../SimpleXChat/FileUtils.swift#L245) | Delete file at URL | [L245](../../SimpleXChat/FileUtils.swift#L245) |
| [`removeFile(_:)`](../../SimpleXChat/FileUtils.swift#L253) | Delete file by name | [L253](../../SimpleXChat/FileUtils.swift#L253) |
| [`deleteAppFiles()`](../../SimpleXChat/FileUtils.swift#L110) | Remove all app files (preserving databases) | [L110](../../SimpleXChat/FileUtils.swift#L110) |
| [`deleteAppDatabaseAndFiles()`](../../SimpleXChat/FileUtils.swift#L88) | Remove everything | [L88](../../SimpleXChat/FileUtils.swift#L88) |

- When a `ChatItem` is deleted, its associated file is deleted from disk
- When a timed message expires, its file is deleted
- `ChatModel.filesToDelete` queues files for deferred deletion
- [`deleteAppFiles()`](../../SimpleXChat/FileUtils.swift#L110) removes all files (preserving databases)
- [`deleteAppDatabaseAndFiles()`](../../SimpleXChat/FileUtils.swift#L88) removes everything

---

## [10. API Commands](../../Shared/Model/AppAPITypes.swift#L167)

| Command | Parameters | Description | Line |
|---------|-----------|-------------|------|
| [`receiveFile`](../../Shared/Model/AppAPITypes.swift#L167) | `fileId, userApprovedRelays, encrypted, inline` | Accept and start downloading a file | [L167](../../Shared/Model/AppAPITypes.swift#L167) |
| [`setFileToReceive`](../../Shared/Model/AppAPITypes.swift#L168) | `fileId, userApprovedRelays, encrypted` | Mark file for auto-receive (no immediate download) | [L168](../../Shared/Model/AppAPITypes.swift#L168) |
| [`cancelFile`](../../Shared/Model/AppAPITypes.swift#L169) | `fileId` | Cancel in-progress transfer | [L169](../../Shared/Model/AppAPITypes.swift#L169) |
| [`apiUploadStandaloneFile`](../../Shared/Model/AppAPITypes.swift#L179) | `userId, file: CryptoFile` | Upload file to XFTP without a chat context | [L179](../../Shared/Model/AppAPITypes.swift#L179) |
| [`apiDownloadStandaloneFile`](../../Shared/Model/AppAPITypes.swift#L180) | `userId, url, file: CryptoFile` | Download from XFTP URL | [L180](../../Shared/Model/AppAPITypes.swift#L180) |
| [`apiStandaloneFileInfo`](../../Shared/Model/AppAPITypes.swift#L181) | `url` | Get metadata for an XFTP URL | [L181](../../Shared/Model/AppAPITypes.swift#L181) |

### File Transfer Events

| Event | Description | Line |
|-------|-------------|------|
| [`rcvFileAccepted`](../../Shared/Model/AppAPITypes.swift#L1095) | Download request accepted | [L1095](../../Shared/Model/AppAPITypes.swift#L1095) |
| [`rcvFileStart`](../../Shared/Model/AppAPITypes.swift#L1097) | Download started | [L1097](../../Shared/Model/AppAPITypes.swift#L1097) |
| [`rcvFileProgressXFTP`](../../Shared/Model/AppAPITypes.swift#L1098) | Download progress (receivedSize, totalSize) | [L1098](../../Shared/Model/AppAPITypes.swift#L1098) |
| [`rcvFileComplete`](../../Shared/Model/AppAPITypes.swift#L1099) | Download complete | [L1099](../../Shared/Model/AppAPITypes.swift#L1099) |
| [`rcvFileSndCancelled`](../../Shared/Model/AppAPITypes.swift#L1101) | Sender cancelled the transfer | [L1101](../../Shared/Model/AppAPITypes.swift#L1101) |
| [`rcvFileError`](../../Shared/Model/AppAPITypes.swift#L1102) | Download failed | [L1102](../../Shared/Model/AppAPITypes.swift#L1102) |
| [`rcvFileWarning`](../../Shared/Model/AppAPITypes.swift#L1103) | Download warning (non-fatal) | [L1103](../../Shared/Model/AppAPITypes.swift#L1103) |
| [`sndFileStart`](../../Shared/Model/AppAPITypes.swift#L1105) | Upload started | [L1105](../../Shared/Model/AppAPITypes.swift#L1105) |
| [`sndFileComplete`](../../Shared/Model/AppAPITypes.swift#L1106) | Inline upload complete | [L1106](../../Shared/Model/AppAPITypes.swift#L1106) |
| [`sndFileProgressXFTP`](../../Shared/Model/AppAPITypes.swift#L1108) | XFTP upload progress (sentSize, totalSize) | [L1108](../../Shared/Model/AppAPITypes.swift#L1108) |
| [`sndFileCompleteXFTP`](../../Shared/Model/AppAPITypes.swift#L1110) | XFTP upload complete | [L1110](../../Shared/Model/AppAPITypes.swift#L1110) |
| [`sndFileRcvCancelled`](../../Shared/Model/AppAPITypes.swift#L1107) | Receiver cancelled | [L1107](../../Shared/Model/AppAPITypes.swift#L1107) |
| [`sndFileError`](../../Shared/Model/AppAPITypes.swift#L1112) | Upload failed | [L1112](../../Shared/Model/AppAPITypes.swift#L1112) |
| [`sndFileWarning`](../../Shared/Model/AppAPITypes.swift#L1113) | Upload warning (non-fatal) | [L1113](../../Shared/Model/AppAPITypes.swift#L1113) |

---

## Source Files

| File | Path | Key Definitions |
|------|------|-----------------|
| File utilities & constants | [`SimpleXChat/FileUtils.swift`](../../SimpleXChat/FileUtils.swift) | `MAX_IMAGE_SIZE`, `saveFile`, `removeFile`, `getMaxFileSize` |
| CryptoFile FFI operations | [`SimpleXChat/CryptoFile.swift`](../../SimpleXChat/CryptoFile.swift) | `writeCryptoFile`, `readCryptoFile`, `encryptCryptoFile`, `decryptCryptoFile` |
| CryptoFile / CryptoFileArgs types | [`SimpleXChat/ChatTypes.swift`](../../SimpleXChat/ChatTypes.swift) | `CryptoFile` (L4241), `CryptoFileArgs` (L4289) |
| API command definitions | [`Shared/Model/AppAPITypes.swift`](../../Shared/Model/AppAPITypes.swift) | `receiveFile`, `cancelFile`, `ChatEvent` file events |
| API implementations | [`Shared/Model/SimpleXAPI.swift`](../../Shared/Model/SimpleXAPI.swift) | `receiveFile` (L1471), `cancelFile` (L1590) |
| File view (chat item) | [`Shared/Views/Chat/ChatItem/CIFileView.swift`](../../Shared/Views/Chat/ChatItem/CIFileView.swift) | |
| Image view (chat item) | [`Shared/Views/Chat/ChatItem/CIImageView.swift`](../../Shared/Views/Chat/ChatItem/CIImageView.swift) | |
| Video view (chat item) | [`Shared/Views/Chat/ChatItem/CIVideoView.swift`](../../Shared/Views/Chat/ChatItem/CIVideoView.swift) | |
| Voice view (chat item) | [`Shared/Views/Chat/ChatItem/CIVoiceView.swift`](../../Shared/Views/Chat/ChatItem/CIVoiceView.swift) | |
| Compose file preview | [`Shared/Views/Chat/ComposeMessage/ComposeFileView.swift`](../../Shared/Views/Chat/ComposeMessage/ComposeFileView.swift) | |
| Compose image preview | [`Shared/Views/Chat/ComposeMessage/ComposeImageView.swift`](../../Shared/Views/Chat/ComposeMessage/ComposeImageView.swift) | |
| Compose voice preview | [`Shared/Views/Chat/ComposeMessage/ComposeVoiceView.swift`](../../Shared/Views/Chat/ComposeMessage/ComposeVoiceView.swift) | |
| C FFI (file encryption) | [`SimpleXChat/SimpleX.h`](../../SimpleXChat/SimpleX.h) | `chat_write_file`, `chat_read_file`, `chat_encrypt_file`, `chat_decrypt_file` |
| Haskell file logic | `../../src/Simplex/Chat/Files.hs` | -- |
| Haskell file store | `../../src/Simplex/Chat/Store/Files.hs` | -- |
