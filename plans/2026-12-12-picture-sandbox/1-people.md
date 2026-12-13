# Pictures decoded in a sandbox

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions:
[questions.md](questions.md).

## 1. Problem

Users receive pictures from people they do not control and attach picture files that other apps made. The app must show
and send these pictures as it does today, while their bytes are parsed only inside an isolated module.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A user who receives a picture in a chat | Sees its preview at once and the picture after download, as today |
| U2 | A user who sees contacts' and groups' pictures, and link previews | Sees them as today |
| U3 | A user who receives a GIF or WebP animation | Sees it play as today, with at most five playing at once |
| U4 | A user who sends a picture picked from the gallery or files, pasted, dropped or taken with the camera | Recipients get the picture and the preview that the app sends today |
| U5 | An iPhone user who shares a picture from another app into SimpleX | It is sent from the share sheet; a picture too large to prepare there is offered to send as a file |
| U6 | A user who receives a picture that cannot be decoded within its limits | Sees the app's error placeholder; the app stays responsive and does not decode the picture again each time it is shown |
| U7 | A desktop user who pastes or drops a picture, TIFF from macOS included | Sends it as a picture |

## 3. Product surface

| Where | What |
|---|---|
| Chats, chat list, profiles, link previews, full screen, gallery | unchanged |
| A picture refused by its limits | the existing error placeholder |
| The iOS share sheet, a picture too large to prepare there | an alert: "Picture is too large" / "It is too large to prepare here. You can send it as a picture from SimpleX." / Send as file, Cancel |

## 4. Flows

Showing a picture from others:

```mermaid
sequenceDiagram
  participant V as App view
  participant F as App funnel
  participant C as Core
  participant S as Sandbox
  V->>F: picture (data URI or received file)
  F->>F: cached bitmap or refusal?
  F->>C: decode within the view's size
  C->>S: one call: decode
  S-->>C: pixels, or refused
  C-->>F: pixels, or refused
  F-->>V: bitmap, or the error placeholder
```

Sending a picture:

```mermaid
sequenceDiagram
  participant A as App entry point
  participant C as Core
  participant S as Sandbox
  A->>C: the picked file
  C->>S: one call: decode, resize, sharpen, search size and quality, encode
  S-->>C: sent file and preview, or refused
  C-->>A: sent file and preview
  A->>A: compose shows the preview
```

An animation:

```mermaid
sequenceDiagram
  participant V as Animation view
  participant C as Core
  participant S as Sandbox
  V->>C: open (at most five open)
  C->>S: open the animation
  loop each frame
    V->>C: next frame
    C->>S: next frame
    S-->>V: pixels and delay
  end
  V->>C: close
```

## 5. Principles and rules

| | Rule |
|---|---|
| R1 (U1–U7) | The bytes of a picture that the app did not make are parsed only inside the sandbox. |
| R2 (U1, U2, U3, U6) | The apps draw these pictures from the pixels and frames that the core returns. |
| R3 (U4, U5, U7) | A sent picture and its preview are the bytes that master's pipeline produces, from one sandbox call that decodes, resizes, sharpens, searches the size and quality, and encodes. |
| R4 (U5) | The share extension passes the memory it has left; a picture that does not fit is refused, and the extension offers to send it as a file. |
| R5 (U6) | Each sandbox call has a memory limit and a deadline in proportion to the picture's pixels; a call over either is refused. |
| R6 (U6) | A refused picture is not decoded again in the same session at the same size. |
| R7 (U3) | At most five animations play at once. |
| R8 (U1–U7) | Pictures are prepared and shown at least as fast as before this change, and the app uses less memory than master to prepare them. |
| R9 | The change is the smallest that meets these rules: no duplication, master's code and APIs kept wherever they serve, code changed where it is. |
| R10 | Third-party code is included only as git submodules, and our changes to it as patch files; nothing generated is stored in git. |

## 6. System design

```mermaid
flowchart LR
  subgraph Apps
    FN["Display funnels<br>iOS imageFromBase64, getLoadedImage<br>Kotlin base64ToBitmap, getLoadedImage"]
    AV["Animation views"]
    EP["Sending entry points<br>pick, paste, drop, camera"]
    SE["iOS share extension"]
  end
  subgraph Core
    EX["C exports<br>chat_resize_image* (master's)<br>chat_resize_image_share<br>chat_image_decode<br>chat_image_frames_*"]
    IM["Image.hs, Mobile/File.hs"]
  end
  subgraph Package["packages/simplex-media-sandbox"]
    API["Haskell API"]
    H["Host: instance, input callback,<br>output checks, guard pages,<br>watchdog, call threads"]
    M["Module, generated during the build:<br>decoders, master's pipeline in C,<br>frames"]
  end
  FN --> EX
  AV --> EX
  EP --> EX
  SE --> EX
  EX --> IM --> API --> H --> M
```

The module is the only place where the bytes of pictures from others or from other apps are parsed. What leaves it is
data that the host checks: pixels and frames with their sizes, and the encoded sent picture and preview.

A sandbox call:

```mermaid
stateDiagram-v2
  [*] --> Running: call on a host thread, with limits
  Running --> Done: outputs within their sizes
  Running --> Refused: memory limit reached
  Running --> Refused: deadline reached
  Running --> Refused: the module traps
  Running --> Refused: unsupported or invalid picture
  Done --> [*]
  Refused --> [*]
```

## 7. Core types

```haskell
data Input = InputHandle Handle | InputFd Fd | InputBytes ByteString

data Limits = Limits {memoryMB :: Int, deadlineMs :: Int}

data Box = Box {maxWidth :: Int, maxHeight :: Int}

data Output = OutputFile {maxBytes :: Int, format :: OutputFormat} | OutputDataUri {maxChars :: Int}

data Picture = Picture {width :: Int, height :: Int, rgba :: ByteString}

data Frame = Frame {picture :: Picture, delayMs :: Int}

data Refusal = RefusedMemory | RefusedDeadline | RefusedTrap | RefusedFormat String
```

```c
// master's exports, kept: one sandbox call
char *chat_resize_image_file(char *path, int maxSize, int png);
char *chat_resize_image_file_uri(char *path, int maxSize);
char *chat_resize_image_fd(int fd, int maxSize, int png);
char *chat_resize_image_fd_uri(int fd, int maxSize);
// new
char *chat_resize_image_share(char *path, int maxSize, int maxPreviewSize, int memoryMB);
char *chat_image_decode(char *source, char *cryptoArgs, int maxSide, int received);
char *chat_image_frames_open(char *path, char *cryptoArgs, int maxSide);
char *chat_image_frames_next(char *handle);
void chat_image_frames_close(char *handle);
```
