# Read more for long messages

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md). Specification: [3-spec.md](3-spec.md).

Paths: Kotlin `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`, iOS `apps/ios/`.

## 1. Problem

The apps draw every message whole. A message is limited to about 15,000 characters (`src/Simplex/Chat/Protocol.hs:999-1000`); on a phone, that is about 470 lines, or 15 screens to scroll past. With the plan of long messages, the limit becomes about 120 KB, and texts of that length can be used to flood a chat (D1).

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | Anyone, in a chat with a long log or answer | Skims it: at most about one screen of it is shown |
| U2 | Anyone who wants all of a folded message | Taps "Read more" and reads it whole in the chat; copies it with Copy in the message menu |
| U3 | The owner, in a Claude Code session, shown in the terminal layout | Reads answers of up to 500 lines whole; a longer answer is folded at 400 lines |
| U4 | Anyone in a chat with a live message | The message is folded while it is updated |
| U5 | Anyone who meets a long message in the chat list, a reply, the compose box or a notification | Sees its beginning, as now |
| U6 | Anyone with a large message, or one in Markdown | Taps the expand icon beside the time and reads it on a screen of its own; copies it with Copy there |

## 3. Product surface

| Where | Today | After |
|---|---|---|
| Chat, classic layout | Every message drawn whole (Kotlin `views/chat/item/FramedItemView.kt:488-532`, iOS `Shared/Views/Chat/ChatItem/FramedItemView.swift:422-458`) | Over 24 lines: the first 16 lines, "…" when the cut falls inside a line, "Read more" on a line of its own, and the expand icon beside the time (D2, D3, D5, D7) |
| Chat, terminal layout | As above; Claude Code session groups are created with this layout (`packages/simplex-chat-mcp/src/hub.ts:1778`) | Over 500 lines: the first 400 lines, with the mark, "Read more" and the icon as above (D2, D3, D5, D7) |
| Live message | Drawn whole while it is updated | Folded while it is updated (D2) |
| "Read more" | Messages are never folded. "Read more" is drawn only after a profile description; a tap on it shows the whole description on a screen of its own, without Copy (Kotlin `views/chat/ChatInfoView.kt:780-815`, `views/chat/item/TextItemView.kt:75-96`; iOS `Shared/Views/Chat/ChatItem/MsgContentView.swift:428-482, 513-549`) | The whole message in place in the chat, with the expand icon beside the time, until the chat is opened again (D4, D7) |
| The expand icon | None. A Markdown file is shown on a screen of its own, with a copy button in its bar; on desktop over the chat (Kotlin `views/chat/item/MarkdownFileView.kt:85-111, 163-194`; iOS `Shared/Views/Chat/ChatItem/MarkdownFileView.swift:199-249`) | The whole message on a screen of its own, with Copy; on desktop over the chat (D6, D7, D8) |
| Chat list, quotes, compose context, notifications | The whole text, drawn in 1 to 3 lines; a notification contains the whole text (Kotlin `views/chatlist/ChatPreviewView.kt:280-308`, `views/chat/item/FramedItemView.kt:68-113`, `views/chat/ContextItemView.kt:58-73`, `platform/NtfManager.kt:134-155`; iOS `Shared/Views/ChatList/ChatPreviewView.swift:205-225, 305-321`, `Shared/Views/Chat/ChatItem/FramedItemView.swift:359-384`, `Shared/Views/Chat/ComposeMessage/ContextItemView.swift:67-77`, `SimpleXChat/Notifications.swift:200-223`) | The first 1,000 characters, drawn in the same lines (D2) |

A received message of a CI log, folded, at the real size of a phone:

![The fold in both apps](images/1-01-fold.svg)

A cut inside a long line:

![The mark of the cut](images/1-06-cut-mark.svg)

The fold in the terminal layout, in a Claude Code session:

![The fold in the terminal layout](images/1-03-terminal.svg)

After a tap on "Read more", at full size:

![The whole message in place](images/1-07-in-place.svg)

The full-screen view after a tap on the expand icon, on phones and on desktop:

![The full-screen view on phones](images/1-04-viewer.svg)

![The full-screen view on desktop](images/1-05-viewer-desktop.svg)

Unchanged: Copy, Share, Edit and Forward in the message menu are applied to the whole message (Kotlin `views/chat/item/ChatItemView.kt:432-484`; iOS `Shared/Views/Chat/ChatView.swift:2666-2678`), and item info shows every version whole.

On desktop, a drag selection copies a folded message as it is shown, up to "…" (Kotlin `views/chat/TextSelection.kt:215-258`). Search results are folded as other messages, so a match below the fold is shown after "Read more". The full-screen view of an image, video, file or link preview shows its caption.

The plan of long messages places its signs, the dots of parts on their way and a lost part, after "Read more" in a folded message (its D29 and D33, `plans/2026-12-05-message-parts/` on `ep/message-parts`); the time stays at the end of the message's last line.

## 4. Flows

```mermaid
flowchart LR
  M["A message in the chat"] --> L{"Over 24 lines; in the terminal layout over 500"}
  L -->|"no"| W["Drawn whole"]
  L -->|"yes"| F["The first 16 lines, in the terminal layout 400; '…' when the cut falls inside a line; Read more; the expand icon beside the time"]
  F -->|"Read more"| E["The whole message in place; the expand icon beside the time"]
  E -->|"the chat is opened again"| F
  F -->|"expand icon"| V["Full-screen view: the whole message, Copy"]
  E -->|"expand icon"| V
  V -->|"back"| M
```

## 5. Principles and rules

| | Principle | Source |
|---|---|---|
| P1 | Long messages are folded in the chat, against abuse; the whole message is one tap away, in place or full screen. | D1, D2, D4, D6 |
| P2 | The numbers are tuned in use. | D2 |

| | Rule | Source |
|---|---|---|
| R1 (U1) | In the classic layout, a message over 24 lines is shown as its first 16 lines. Lines are counted as drawn: text wraps at 32 characters a line on phones and 80 on desktop, and a line of a code block or a table row is drawn unwrapped and counts as one. When the cut falls inside a line, the 16th line ends with "…". Below it, on a line of its own, in the style of links: "Read more", with the time on that line and a diagonal expand icon beside the time. | D1, D2, D3, D5, D7 |
| R2 (U3) | In the terminal layout, a message over 500 lines is shown as its first 400 lines, with the mark, "Read more" and the icon as in R1. | D1, D2, D3, D5, D7 |
| R3 (U2) | After a tap on "Read more", the whole message is shown in place in the chat: the part on the screen stays where it is, and the rest appears below it. The expand icon stays beside its time, until the chat is opened again. | D4, D7 |
| R4 (U4) | A live message is folded while it is updated. | D2 |
| R5 (U5) | In chat previews, quotes, the compose context and notifications, the first 1,000 characters of a message are used. | D2 |
| R6 (U6) | After a tap on the expand icon, the whole message is shown on a screen of its own, drawn as in the chat, with Copy: on Android full screen, on iOS a sheet, on desktop over the chat. | D6, D7, D8 |

## 6. System design

The change is in the apps only: the Android and desktop app, and the iOS app. The core and the protocol are unchanged.

```mermaid
flowchart LR
  I["Chat item: its text, its formatted text"] --> FD["Item view: the fold, the mark, Read more, the expand icon"]
  FD -->|"Read more"| WH["Item view: the whole text, the expand icon"]
  WH -->|"the chat is opened again"| FD
  FD -->|"expand icon"| FS["Full-screen view: the whole text, Copy"]
  WH -->|"expand icon"| FS
  I --> PF["The first 1,000 characters"]
  PF --> PV["Chat list, quote, compose context, notification"]
```
