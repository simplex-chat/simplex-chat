# Read more for long messages

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

A rule with a question in its source is a proposal until that question is answered: it states the recommended option.

Paths: Kotlin `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`, iOS `apps/ios/`.

## 1. Problem

The apps draw every message whole. A message is limited to about 15,000 characters (`src/Simplex/Chat/Protocol.hs:999-1000`); on a phone, that is about 470 lines, or 15 screens to scroll past. With the plan of long messages, the limit becomes about 120 KB; the owner: "120k text is a recipe for abuse" (D1).

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | Anyone, in a chat with a long message | Scrolls past it: at most about one screen of it is shown |
| U2 | Anyone who wants the whole of a folded message | Taps "Read more" and reads it whole in the chat; copies it with Copy in the message menu |
| U3 | The owner, in a Claude Code session, shown in the terminal layout | Reads answers of up to 500 lines whole; a longer answer is folded at 400 lines |
| U4 | Anyone in a chat with a live message | The message is folded while it is updated |
| U5 | Anyone who meets a long message in the chat list, a reply, the compose box or a notification | Sees its beginning, as now |

## 3. Product surface

| Where | Today | After |
|---|---|---|
| Chat, classic layout | Every message drawn whole (Kotlin `views/chat/item/FramedItemView.kt:488-532`, iOS `Shared/Views/Chat/ChatItem/FramedItemView.swift:422-458`) | Over 24 lines: the first 16 lines, "…" when the cut falls inside a line, and "Read more" on a line of its own (D2, D3; mark: Q3) |
| Chat, terminal layout | As above; Claude Code session groups are created with this layout (`packages/simplex-chat-mcp/src/hub.ts:1739`) | Over 500 lines: the first 400 lines, with the mark and "Read more" as above (D2, D3; mark: Q3) |
| Live message | Drawn whole while it is updated | Folded while it is updated (D2) |
| A tap on "Read more" | Messages are never folded. "Read more" is drawn only after a profile description; a tap on it shows the whole description on a screen of its own, without Copy (Kotlin `views/chat/ChatInfoView.kt:780-815`, `views/chat/item/TextItemView.kt:75-96`; iOS `Shared/Views/Chat/ChatItem/MsgContentView.swift:428-482, 513-549`) | The whole message in place in the chat, until the chat is closed (D2; tap: Q4) |
| Chat list, quotes, compose context, notifications | The whole text, drawn in 1 to 3 lines; a notification contains the whole text (Kotlin `views/chatlist/ChatPreviewView.kt:280-308`, `views/chat/item/FramedItemView.kt:68-113`, `views/chat/ContextItemView.kt:58-73`, `platform/NtfManager.kt:134-155`; iOS `Shared/Views/ChatList/ChatPreviewView.swift:205-225, 305-321`, `Shared/Views/Chat/ChatItem/FramedItemView.swift:359-384`, `Shared/Views/Chat/ComposeMessage/ContextItemView.swift:67-77`, `SimpleXChat/Notifications.swift:200-223`) | The first 1,000 characters, drawn in the same lines (D2) |

A received message of a CI log, folded, at the real size of a phone (D3):

![The fold in both apps](images/1-01-fold.svg)

The end of the fold, by the options of Q1; A is decided (D3):

![The options of the fold](images/1-02-fold-options.svg)

A cut inside a long line, by the options of Q3:

![The mark of the cut](images/1-06-cut-mark.svg)

The fold in the terminal layout, in a Claude Code session:

![The fold in the terminal layout](images/1-03-terminal.svg)

After a tap on "Read more", by the options A and B of Q4:

![The whole message in place](images/1-07-in-place.svg)

The viewer of option C of Q4, on phones and on desktop:

![The viewer on phones](images/1-04-viewer.svg)

![The viewer on desktop](images/1-05-viewer-desktop.svg)

Unchanged: Copy, Share, Edit and Forward in the message menu are applied to the whole message (Kotlin `views/chat/item/ChatItemView.kt:432-484`; iOS `Shared/Views/Chat/ChatView.swift:2671-2684`), and on desktop each message inside a drag selection is copied whole (Kotlin `views/chat/TextSelection.kt:215-258`).

## 4. Flows

```mermaid
flowchart LR
  M["A message in the chat"] --> L{"Over 24 lines; in the terminal layout over 500"}
  L -->|"no"| W["Drawn whole"]
  L -->|"yes"| F["The first 16 lines, in the terminal layout 400; '…' when the cut falls inside a line; Read more"]
  F -->|"tap on Read more"| E["The whole message in place"]
  E -->|"the chat is closed and opened again"| F
```

## 5. Principles and rules

| | Principle | Source |
|---|---|---|
| P1 | Long messages are folded in the chat, against abuse; the whole message is one tap away. | D1, D2 |
| P2 | The numbers are tuned in use. | D2 |

| | Rule | Source |
|---|---|---|
| R1 (U1) | In the classic layout, a message over 24 lines is shown as its first 16 lines and "Read more"; a line is 32 characters on phones and 80 on desktop. "Read more" is drawn on a line of its own, in the style of links, with the time on that line. When the cut falls inside a line, the 16th line ends with "…". | D1, D2, D3; mark: Q3 |
| R2 (U3) | In the terminal layout, a message over 500 lines is shown as its first 400 lines, with the mark and "Read more" as in R1. | D1, D2, D3; mark: Q3 |
| R3 (U2) | After a tap on "Read more", the whole message is shown in place in the chat until the chat is closed. | D2; tap: Q4 |
| R4 (U4) | A live message is folded while it is updated. | D2 |
| R5 (U5) | In chat previews, quotes, the compose context and notifications, the first 1,000 characters of a message are used. | D2 |

## 6. System design

The change is in the apps only: the Android and desktop app, and the iOS app. The core and the protocol are unchanged.

```mermaid
flowchart LR
  I["Chat item: its text, its formatted text"] --> FD["Item view: the fold, the mark and Read more"]
  FD -->|"tap"| WH["Item view: the whole text, until the chat is closed"]
  I --> PF["The first 1,000 characters"]
  PF --> PV["Chat list, quote, compose context, notification"]
```
