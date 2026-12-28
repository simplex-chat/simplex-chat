# Voice message of a saved draft

## Problem

The recording of a voice message is a temporary file in `ChatModel.filesToDelete` (`onAudioAdded`, ComposeView.kt).
Leaving the chat saves the voice message as the draft.
A move between two other chats with empty composes runs `deleteUnusedFiles`, which keeps only the files of shared content,
so the recording is deleted.
On return, the draft shows the voice message, and sending it fails on the missing file.

## Change

- `deleteUnusedFiles` keeps the file of the draft's voice message, beside the files of shared content.
- Sending the draft stores the recording in the app files, as before.
- Once the draft is cleared or replaced, the next run of `deleteUnusedFiles` deletes the recording, as before.

```mermaid
sequenceDiagram
  participant U as User
  participant C as ComposeView
  participant F as filesToDelete
  U->>C: records a voice message in chat A
  C->>F: adds the recording
  U->>C: opens chat B
  C->>C: saves the voice message as the draft of A
  U->>C: opens chat C
  C->>F: deleteUnusedFiles keeps the draft's recording
  U->>C: opens chat A and sends
  C->>C: stores the recording in the app files and sends it
```

## Tests

- Desktop: a voice message in a draft is still on disk after two other chats are opened, and is sent as a voice message with its file.
