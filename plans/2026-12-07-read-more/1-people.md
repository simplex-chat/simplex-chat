# Read more for long messages

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

A rule with a question in its source is a proposal until that question is answered: it states the recommended option.

Paths: Kotlin `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`, iOS `apps/ios/`.

## 1. Problem

The apps draw every message whole. A message is limited to about 15,000 characters (`src/Simplex/Chat/Protocol.hs:999-1000`); on a phone, that is about 470 lines, or 15 screens to scroll past. With the plan of long messages, the limit becomes about 120 KB, and texts of that length can be used to flood a chat (D1).

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | Anyone, in a chat with a long log or answer | Skims it: at most about one screen of it is shown |
| U2 | Anyone who wants all of a folded message | Taps "▼ More" and reads it whole in the chat; folds it again with "▲ Less"; copies it with Copy in the message menu |
| U3 | The owner, in a Claude Code session, shown in the terminal layout | Reads answers of up to 500 lines whole; a longer answer is folded at 400 lines |
| U4 | Anyone in a chat with a live message | The message is folded while it is updated |
| U5 | Anyone who meets a long message in the chat list, a reply, the compose box or a notification | Sees its beginning, as now |
| U6 | Anyone with a large message, or one in Markdown | Taps "↕ View" and reads it on a screen of its own; copies it with Copy there |

## 3. Product surface

| Where | Today | After |
|---|---|---|
| Chat, classic layout | Every message drawn whole (Kotlin `views/chat/item/FramedItemView.kt:488-532`, iOS `Shared/Views/Chat/ChatItem/FramedItemView.swift:422-458`) | Over 24 lines: the first 16 lines, "…" when the cut falls inside a line, and on a line of its own "▼ More" and "↕ View" (D2, D3, D5; controls: Q5) |
| Chat, terminal layout | As above; Claude Code session groups are created with this layout (`packages/simplex-chat-mcp/src/hub.ts:1739`) | Over 500 lines: the first 400 lines, with the mark and the controls as above (D2, D3, D5; controls: Q5) |
| Live message | Drawn whole while it is updated | Folded while it is updated (D2) |
| "▼ More" | Messages are never folded. "Read more" is drawn only after a profile description; a tap on it shows the whole description on a screen of its own, without Copy (Kotlin `views/chat/ChatInfoView.kt:780-815`, `views/chat/item/TextItemView.kt:75-96`; iOS `Shared/Views/Chat/ChatItem/MsgContentView.swift:428-482, 513-549`) | The whole message in place in the chat (D4); at its end "▲ Less", which folds it again, and "↕ View" (Q5) |
| "↕ View" | A Markdown file is shown on a screen of its own, with a copy button in its bar (Kotlin `views/chat/item/MarkdownFileView.kt:85-111, 163-194`; iOS `Shared/Views/Chat/ChatItem/MarkdownFileView.swift:199-249`) | The whole message on a screen of its own, with Copy (D6; control: Q5); on desktop over the chat (Q6) |
| Chat list, quotes, compose context, notifications | The whole text, drawn in 1 to 3 lines; a notification contains the whole text (Kotlin `views/chatlist/ChatPreviewView.kt:280-308`, `views/chat/item/FramedItemView.kt:68-113`, `views/chat/ContextItemView.kt:58-73`, `platform/NtfManager.kt:134-155`; iOS `Shared/Views/ChatList/ChatPreviewView.swift:205-225, 305-321`, `Shared/Views/Chat/ChatItem/FramedItemView.swift:359-384`, `Shared/Views/Chat/ComposeMessage/ContextItemView.swift:67-77`, `SimpleXChat/Notifications.swift:200-223`) | The first 1,000 characters, drawn in the same lines (D2) |

A received message of a CI log, folded, at the real size of a phone, drawn with "Read more" as decided in D3; the controls on that line are asked in Q5:

![The fold in both apps](images/1-01-fold.svg)

The end of the fold, by the options of Q1; A is decided (D3):

![The options of the fold](images/1-02-fold-options.svg)

A cut inside a long line, by the options of Q3; A is decided (D5):

![The mark of the cut](images/1-06-cut-mark.svg)

The fold in the terminal layout, in a Claude Code session:

![The fold in the terminal layout](images/1-03-terminal.svg)

The controls of a folded message, by the options of Q5:

![The controls of a folded message](images/1-08-controls.svg)

After a tap on "▼ More", by option A of Q5, at full size:

![The whole message in place](images/1-07-in-place.svg)

The full-screen view after a tap on "↕ View", on phones, and on desktop by the options of Q6:

![The full-screen view on phones](images/1-04-viewer.svg)

![The full-screen view on desktop](images/1-05-viewer-desktop.svg)

Unchanged: Copy, Share, Edit and Forward in the message menu are applied to the whole message (Kotlin `views/chat/item/ChatItemView.kt:432-484`; iOS `Shared/Views/Chat/ChatView.swift:2671-2684`), and on desktop each message inside a drag selection is copied whole (Kotlin `views/chat/TextSelection.kt:215-258`).

## 4. Flows

```mermaid
flowchart LR
  M["A message in the chat"] --> L{"Over 24 lines; in the terminal layout over 500"}
  L -->|"no"| W["Drawn whole"]
  L -->|"yes"| F["The first 16 lines, in the terminal layout 400; '…' when the cut falls inside a line; ▼ More, ↕ View"]
  F -->|"▼ More"| E["The whole message in place; ▲ Less, ↕ View at its end"]
  E -->|"▲ Less"| F
  F -->|"↕ View"| V["Full-screen view: the whole message, Copy"]
  E -->|"↕ View"| V
  V -->|"back"| M
```

## 5. Principles and rules

| | Principle | Source |
|---|---|---|
| P1 | Long messages are folded in the chat, against abuse; the whole message is one tap away, in place or full screen. | D1, D2, D4, D6 |
| P2 | The numbers are tuned in use. | D2 |

| | Rule | Source |
|---|---|---|
| R1 (U1) | In the classic layout, a message over 24 lines is shown as its first 16 lines; a line is 32 characters on phones and 80 on desktop. When the cut falls inside a line, the 16th line ends with "…". Below it, on a line of its own, in the style of links, with the time on that line: "▼ More" and "↕ View". | D1, D2, D3, D5; controls: Q5 |
| R2 (U3) | In the terminal layout, a message over 500 lines is shown as its first 400 lines, with the mark and the controls as in R1. | D1, D2, D3, D5; controls: Q5 |
| R3 (U2) | After a tap on "▼ More", the whole message is shown in place in the chat, with "▲ Less" and "↕ View" on a line of its own at its end; after a tap on "▲ Less", the message is folded again. | D4; controls: Q5 |
| R4 (U4) | A live message is folded while it is updated. | D2 |
| R5 (U5) | In chat previews, quotes, the compose context and notifications, the first 1,000 characters of a message are used. | D2 |
| R6 (U6) | After a tap on "↕ View", the whole message is shown on a screen of its own, drawn as in the chat, with Copy: on Android full screen, on iOS a sheet, on desktop over the chat. | D6; control: Q5; desktop: Q6 |

## 6. System design

The change is in the apps only: the Android and desktop app, and the iOS app. The core and the protocol are unchanged.

```mermaid
flowchart LR
  I["Chat item: its text, its formatted text"] --> FD["Item view: the fold, the mark, ▼ More, ↕ View"]
  FD -->|"▼ More"| WH["Item view: the whole text, ▲ Less, ↕ View"]
  WH -->|"▲ Less"| FD
  FD -->|"↕ View"| FS["Full-screen view: the whole text, Copy"]
  WH -->|"↕ View"| FS
  I --> PF["The first 1,000 characters"]
  PF --> PV["Chat list, quote, compose context, notification"]
```
