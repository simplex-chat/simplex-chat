# A text too large to send, offered as a file

The decisions of `plans/2026-12-13-long-messages/` (#8555) about a text over the limit, built apart from long messages.

## Problem

A message too large for one block is refused, and the text is lost to the recipient:
- Android and desktop: "Message is too large!";
- iOS: "Error sending message".

## Decisions

- When the core refuses a new message as too large, the apps offer to send its text as a file (D12, D15).
  - Android and desktop send each attachment on its own: the images before the last are sent, as on master,
    and the last attachment stays in the compose field with the text.
  - iOS sends the attachments together, so the offer comes when the message with the text is the only one;
    a video is excluded, as its failed send removes the file it moved.
  - Edits, forwards, live messages, voice messages and chat links keep the alert of master.
- The alert is the same in both apps (D16):
  - title: "Message is too large!";
  - text: "Send the text as a file?";
  - while "Encrypt local files" is off, a second line (D30):
    "It will be saved unencrypted: Encrypt local files is off.";
  - Cancel keeps the composed message; Send as file is the default action.
- Send as file sends the attachment without its text, then the text file (D15).
- The file is named `message_<yyyyMMdd_HHmmss>.md`, with the time of sending in UTC (D29).
- The link preview of the composed message is not sent (D39).
- On a linked desktop, the second line follows the phone's setting (D30).
- A linked desktop never writes the text to disk in plain (D36):
  - it writes the text file encrypted, and `/store remote file` takes its key and nonce;
  - a phone that encrypts files stores it encrypted, and the desktop keeps its encrypted copy;
  - a phone that does not stores it plain, decrypted as it is uploaded, and the desktop keeps no copy.
- The commands that take a file read `key=<key> nonce=<nonce> <path>` with one parser (D46):
  `/file`, `/image`, `/_upload`, `/_download` and `/store remote file`.
  It fixes `/file` and `/image` from a linked desktop to a phone that encrypts files.

```mermaid
sequenceDiagram
  participant A as App
  participant C as Core
  A->>C: /_send with the text
  C-->>A: too large, nothing sent
  A->>A: the alert; Cancel keeps the message
  A->>A: Send as file: the text saved as message_<time>.md
  A->>C: /_send the attachment without its text, then the file
```

## Tests

- Core, `RemoteTests`:
  - "stores a locally encrypted file without a plain copy on the desktop";
  - "should send files from CLI to a host that encrypts files".
- Core, `Files.hs`: "record upload: send large text" records the refusal, fixture `files/send-large-text`.
- Kotlin `SendTextAsFileTest`, on the recorded refusal: the alert, its second line, a linked phone's setting,
  Send as file of an image and of a link, Cancel.
- iOS `SendTextAsFileTests`: the alert and its second line.
