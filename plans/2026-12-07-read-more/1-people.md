# Read more for long messages

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md). Specification: [3-spec.md](3-spec.md).

Paths: Kotlin `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`, iOS `apps/ios/`.

## 1. Problem

The apps draw every message whole. A message is limited to about 15,000 characters (`src/Simplex/Chat/Protocol.hs:999-1000`); on a phone, that is about 470 lines, or 15 screens to scroll past (D1). In Claude Code sessions, agents' messages are long: a median of 62 lines on phones in the session hub's messages of 2026-12-08 to 12, and each is drawn whole.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | Anyone, in a chat with a long log or answer | Skims it: at most about one screen of it is shown |
| U2 | Anyone who wants all of a folded message | Taps "Read more" and reads it whole in the chat; copies it with Copy in the message menu |
| U3 | The owner, in a Claude Code session, shown in the terminal layout | Sees a long answer folded as in the classic layout, and reads it whole with "Read more" or full screen |
| U4 | Anyone in a chat with a live message | The message is folded while it is updated |
| U5 | Anyone who meets a long message in the chat list, a reply, the compose box or a notification | Sees its beginning, as now |
| U6 | Anyone with a large message, or one in Markdown | Taps the expand icon to the right of the message's time and reads it on a screen of its own; copies it with Copy there |
| U7 | The owner, in a Claude Code session with agents | Sees each agent's message folded to a few lines, and reads it whole with "Read more" or full screen |
| U8 | Anyone who opens the info of an edited long message | Sees each version folded, with "Read more" |

## 3. Product surface

| Where | Today | After |
|---|---|---|
| Chat, classic layout | Every message drawn whole (Kotlin `views/chat/item/FramedItemView.kt:506-550`, iOS `Shared/Views/Chat/ChatItem/FramedItemView.swift:435-471`) | Over 24 lines: the first 16 lines, "…" when the cut falls inside a line, "Read more" on a line of its own with the time, and the expand icon to the right of the time (D2, D3, D5, D7, D9, D16) |
| Chat, terminal layout | As above; Claude Code session groups are created with this layout (`packages/simplex-chat-mcp/src/hub.ts:2075`) | As in the classic layout (D12) |
| Silent message, such as an agent's message in a Claude Code session (`hub.ts:678`) | Drawn whole | Over 8 lines: the first 4, with "…", "Read more" and the expand icon as above (D10) |
| Live message | Drawn whole while it is updated | Folded while it is updated (D2), its typing dots at the end of the last shown line, before "Read more" (D19); after a code block, table or rule, the dots follow "Read more", on the line below the card, where an unfolded message draws them |
| "Read more" | Messages are never folded. "Read more" is drawn only after a profile description; a tap on it shows the whole description on a screen of its own, without Copy (Kotlin `views/chat/ChatInfoView.kt:780-815`, `views/chat/item/TextItemView.kt:69-96`; iOS `Shared/Views/Chat/ChatItem/MsgContentView.swift:426-482, 511-549`) | The whole message in place in the chat, with the expand icon to the right of the time, until the chat is opened again (D4, D7, D9) |
| The expand icon | None. A Markdown file is shown on a screen of its own, with a copy button in its bar; on desktop over the chat (Kotlin `views/chat/item/MarkdownFileView.kt:86-112, 164-195`; iOS `Shared/Views/Chat/ChatItem/MarkdownFileView.swift:190-250`) | In the meta, to the right of the time, at the message's bottom right corner; the same icon in both apps; it opens the whole message on a screen of its own, with Copy; on desktop over the chat (D6, D7, D8, D9, D16) |
| Item info | Every version whole, with Copy and Share in its menu (Kotlin `views/chat/ChatItemInfoView.kt:78-128`, iOS `Shared/Views/Chat/ChatItemInfoView.swift:277-339`) | Each version folded as in the chat, with "Read more", which shows that version whole in place; Copy and Share get the whole version (D11) |

A received message of a CI log, folded, at the real size of a phone:

![The fold in both apps](images/1-01-fold.svg)

A cut inside a long line:

![The mark of the cut](images/1-06-cut-mark.svg)

The fold in the terminal layout, in a Claude Code session:

![The fold in the terminal layout](images/1-03-terminal.svg)

An agent's message, sent silent, folded to 4 lines:

![A silent message folded](images/1-08-silent.svg)

After a tap on "Read more", at full size:

![The whole message in place](images/1-07-in-place.svg)

The full-screen view after a tap on the expand icon, on phones and on desktop:

![The full-screen view on phones](images/1-04-viewer.svg)

![The full-screen view on desktop](images/1-05-viewer-desktop.svg)

Item info of an edited long message:

![Item info](images/1-09-item-info.svg)

Unchanged: Copy, Share, Edit and Forward in the message menu are applied to the whole message (Kotlin `views/chat/item/ChatItemView.kt:432-485`; iOS `Shared/Views/Chat/ChatView.swift:2651-2729`). The chat list, quotes, the compose context and notifications show the beginning of a message, as now (D15; Kotlin `views/chatlist/ChatPreviewView.kt`, `views/chat/item/FramedItemView.kt:69-114`, `views/chat/ContextItemView.kt`, `platform/NtfManager.kt`; iOS `Shared/Views/ChatList/ChatPreviewView.swift`, `Shared/Views/Chat/ChatItem/FramedItemView.swift:364-397`, `Shared/Views/Chat/ComposeMessage/ContextItemView.swift`, `SimpleXChat/Notifications.swift`).

On desktop, a drag selection copies a folded message as it is shown, up to "…" (Kotlin `views/chat/TextSelection.kt:215-306`; D15). Search results are folded as other messages, so a match below the fold is shown after "Read more". The full-screen view of an image, video, file or link preview shows its caption's text.

## 4. Flows

```mermaid
flowchart LR
  M["A message in the chat, in any layout"] --> L{"Over 24 lines; a silent one over 8"}
  L -->|"no"| W["Drawn whole"]
  L -->|"yes"| F["The first 16 lines, of a silent one 4; '…' when the cut falls inside a line; Read more, the time, the expand icon"]
  F -->|"Read more"| E["The whole message in place; the time, the expand icon"]
  E -->|"the chat is opened again"| F
  F -->|"expand icon"| V["Full-screen view: the whole message, Copy"]
  E -->|"expand icon"| V
  V -->|"back"| M
  I["Item info: each version"] --> IL{"Over the limits of its message"}
  IL -->|"yes"| IF["Folded, Read more"]
  IF -->|"Read more"| IW["The version whole, until item info is closed"]
```

## 5. Principles and rules

| | Principle | Source |
|---|---|---|
| P1 | Long messages are folded in the chat, against abuse; the whole message is one tap away, in place or full screen. | D1, D2, D4, D6 |
| P2 | The numbers are tuned in use. | D2 |

| | Rule | Source |
|---|---|---|
| R1 (U1) | A message over 24 lines is shown as its first 16 lines. Lines are counted as drawn: text wraps at 32 characters a line on phones and 80 on desktop, a link counts as the text drawn for it, and a line of a code block or a table row is drawn unwrapped and counts as one. When the cut falls inside a line, the 16th line ends with "…". Below it, on a line of its own, in the style of links: "Read more", with the time on that line. A diagonal expand icon, in the link colour, is in the meta, to the right of the time; both apps draw the same icon, its arrows pointing up-right and down-left. | D1, D2, D3, D5, D7, D9, D15, D16 |
| R2 (U3) | In the terminal layout, a message is folded as in R1, at the same numbers. | D12 |
| R3 (U2) | After a tap on "Read more", the whole message is shown in place in the chat: the part on the screen stays where it is, and the rest appears below it; on Android and desktop, in a chat shorter than the window, the part may move up. The expand icon stays to the right of the time, until the chat is opened again. | D4, D7, D9, D14, D18 |
| R4 (U4) | A live message is folded while it is updated. | D2 |
| R6 (U6) | After a tap on the expand icon, the whole message is shown on a screen of its own, drawn as in the chat, with Copy: on Android full screen, on iOS a sheet, on desktop over the chat. | D6, D7, D8, D9 |
| R7 (U7) | A message sent without notification, silent, is shown as its first 4 lines when it has over 8, with "…", "Read more" and the expand icon as in R1. A message is silent by the priority its sender set, which every item has; agents' messages in Claude Code sessions are sent silent. Other messages, high priority included, fold as in R1. | D10 |
| R8 (U8) | Item info shows each version folded as its message is in the chat, with "Read more", which shows that version whole in place until item info is closed; it has no expand icon. Copy and Share of a version get its whole text. | D11, D15 |

R5, the first 1,000 characters in previews, quotes, the compose context and notifications, is removed (D15).

## 6. System design

The change is in the apps only: the Android and desktop app, and the iOS app. The core and the protocol are unchanged (D13).

```mermaid
flowchart LR
  I["Chat item: its text, its formatted text, its priority"] --> FD["Item view: the fold, the mark, Read more, the expand icon"]
  FD -->|"Read more"| WH["Item view: the whole text, the expand icon"]
  WH -->|"the chat is opened again"| FD
  FD -->|"expand icon"| FS["Full-screen view: the whole text, Copy"]
  WH -->|"expand icon"| FS
  V["Item info: the versions of the item"] --> VF["Each version folded with the limits of its item; Read more shows it whole"]
```
