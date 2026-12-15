# Read more for long messages

Part 1 of the plan, for people.
- Decisions: [2-decisions.md](2-decisions.md).
- Open questions: [questions.md](questions.md).
- Specification: [3-spec.md](3-spec.md).

Paths:
- Kotlin `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`;
- iOS `apps/ios/`.

## 1. Problem

The apps draw every message whole.
A message is limited to about 15,000 characters (`src/Simplex/Chat/Protocol.hs:999-1000`).
On a phone, that is about 470 lines, or 15 screens to scroll past (D1).

In Claude Code sessions, agents' messages are long, and each is drawn whole.
In the session hub's messages of 2026-12-08 to 12, the median was 62 lines on phones.

## 2. User stories

- U1. Anyone, in a chat with a long log or answer.
  Skims it: at most about one screen of it is shown.
- U2. Anyone who wants all of a folded message.
  Taps "Read more" and reads it whole in the chat; copies it with Copy in the message menu.
- U3. The owner, in a Claude Code session, shown in the terminal layout.
  Sees a long answer folded as in the classic layout, and reads it whole with "Read more" or full screen.
- U4. Anyone in a chat with a live message.
  The message is folded while it is updated.
- U5. Anyone who meets a long message in one of these places:
  - the chat list;
  - a reply;
  - the compose box;
  - a notification.

  Sees its beginning, as now.
- U6. Anyone with a large message, or one in Markdown.
  Chooses "Full screen" in the message's menu and reads it on a screen of its own.
  Copies it with Copy there.
- U7. The owner, in a Claude Code session with agents.
  Sees each agent's message folded to a few lines, and reads it whole with "Read more" or full screen.
- U8. Anyone who opens the info of an edited long message.
  Sees each version folded, with "Read more".

## 3. Product surface

### Chat, classic layout
- Today: every message is drawn whole:
  - Kotlin `views/chat/item/FramedItemView.kt:506-550`;
  - iOS `Shared/Views/Chat/ChatItem/FramedItemView.swift:435-471`.
- After, over 24 lines as drawn (D2, D3, D7, D22, D23):
  - the first 16 lines, the last one fading out;
  - "Read more" on a line of its own, with the time.

### Chat, terminal layout
- Today: as above.
  Claude Code session groups are created with this layout (`packages/simplex-chat-mcp/src/hub.ts:2075`).
- After: as in the classic layout (D12).

### Silent message
Such as an agent's message in a Claude Code session (`hub.ts:678`).
- Today: drawn whole.
- After, over 8 lines: the first 4, folded as above (D10).

### Live message
- Today: drawn whole while it is updated.
- After: folded while it is updated (D2).
  - Its typing dots follow "Read more" (D23).

### "Read more"
- Today: messages are never folded.
  - "Read more" is drawn only after a profile description.
  - A tap on it shows the whole description on a screen of its own, without Copy.
  - Kotlin `views/chat/ChatInfoView.kt:780-815` and `views/chat/item/TextItemView.kt:69-96`.
  - iOS `Shared/Views/Chat/ChatItem/MsgContentView.swift:426-482, 511-549`.
- After: the whole message in place in the chat, until the chat is opened again (D4, D7).

### "Full screen" in the message menu
- Today: none.
  - A Markdown file is shown on a screen of its own, with a copy button in its bar.
  - On desktop it is shown over the chat.
  - Kotlin `views/chat/item/MarkdownFileView.kt:86-112, 164-195`.
  - iOS `Shared/Views/Chat/ChatItem/MarkdownFileView.swift:190-250`.
- After (D6, D8, D21, D22):
  - the menu of a folded message has "Full screen", also after "Read more";
  - the menu opens with a long press on phones and a right click on desktop;
  - "Full screen" opens the whole message on a screen of its own, with Copy;
  - on desktop the screen is shown over the chat;
  - the meta has no icon.

### Item info
- Today: every version whole, with Copy and Share in its menu:
  - Kotlin `views/chat/ChatItemInfoView.kt:78-128`;
  - iOS `Shared/Views/Chat/ChatItemInfoView.swift:277-339`.
- After (D11):
  - each version folded as in the chat, with "Read more", which shows that version whole in place;
  - Copy and Share get the whole version.

### Mockups

A received message of a CI log, folded, at the real size of a phone:

![The fold in both apps](images/1-01-fold.svg)

The fold in the terminal layout, in a Claude Code session:

![The fold in the terminal layout](images/1-03-terminal.svg)

An agent's message, sent silent, folded to 4 lines:

![A silent message folded](images/1-08-silent.svg)

After a tap on "Read more", at full size:

![The whole message in place](images/1-07-in-place.svg)

The full-screen view after "Full screen" in the message menu, on phones and on desktop:

![The full-screen view on phones](images/1-04-viewer.svg)

![The full-screen view on desktop](images/1-05-viewer-desktop.svg)

Item info of an edited long message:

![Item info](images/1-09-item-info.svg)

### Unchanged

Copy, Share, Edit and Forward in the message menu are applied to the whole message:
- Kotlin `views/chat/item/ChatItemView.kt:432-485`;
- iOS `Shared/Views/Chat/ChatView.swift:2651-2729`.

These places show the beginning of a message, as now (D15):
- the chat list:
  - Kotlin `views/chatlist/ChatPreviewView.kt`;
  - iOS `Shared/Views/ChatList/ChatPreviewView.swift`;
- quotes:
  - Kotlin `views/chat/item/FramedItemView.kt:69-114`;
  - iOS `Shared/Views/Chat/ChatItem/FramedItemView.swift:364-397`;
- the compose context:
  - Kotlin `views/chat/ContextItemView.kt`;
  - iOS `Shared/Views/Chat/ComposeMessage/ContextItemView.swift`;
- notifications:
  - Kotlin `platform/NtfManager.kt`;
  - iOS `SimpleXChat/Notifications.swift`.

On desktop, a drag selection copies the whole text of a folded message, its hidden part too (D23).
See Kotlin `views/chat/TextSelection.kt:215-306`.

Search results are folded as other messages, so a match below the fold is shown after "Read more".

The full-screen view of a captioned image, video, file or link preview shows its caption's text.

## 4. Flows

```mermaid
flowchart LR
  M["A message in the chat, in any layout"] --> L{"Over 24 lines as drawn; a silent one over 8"}
  L -->|"no"| W["Drawn whole"]
  F["The first 16 lines, of a silent one 4<br/>the last one fading out<br/>Read more and the time"]
  L -->|"yes"| F
  F -->|"Read more"| E["The whole message in place"]
  E -->|"the chat is opened again"| F
  F -->|"menu: Full screen"| V["Full-screen view: the whole message, Copy"]
  E -->|"menu: Full screen"| V
  V -->|"back"| M
  I["Item info: each version"] --> IL{"Over the limits of its message"}
  IL -->|"yes"| IF["Folded, Read more"]
  IF -->|"Read more"| IW["The version whole, until item info is closed"]
```

## 5. Principles and rules

Principles:
- P1. Long messages are folded in the chat, against abuse.
  The whole message is one tap away in place, and in the message menu on a screen of its own.
  Source: D1, D2, D4, D6.
- P2. The numbers are tuned in use.
  Source: D2.

Rules:
- R1 (U1). A message over 24 lines is shown as its first 16 lines.
  Source: D1, D2, D3, D7, D22, D23, D24, D25.
  - Lines are the lines drawn: the text is laid out whole, and its height is measured in lines of its text.
  - Only a message whose line breaks plus characters / 16 are over 24 can be folded (D25).
    A message drawn over 24 lines with fewer, such as a paragraph in a narrow bubble, is shown whole,
    without "Read more" and "Full screen".
  - The height of the first 16 lines is shown, and the last of them fades out.
    A taller heading or a code block can be cut across its middle.
  - Below it, on a line of its own, in the style of links: "Read more", with the time on that line.
  - The meta has no icon.
  - Screen readers read the whole message of a folded item; "Read more" is read only on a folded one.
  - On iOS 15 the height is estimated before drawing (D24): a message is folded over about 28 lines,
    and one of 24 to 28 lines stays whole.
- R2 (U3). In the terminal layout, a message is folded as in R1, at the same numbers.
  Source: D12.
- R3 (U2). After a tap on "Read more", the whole message is shown in place in the chat.
  Source: D4, D7, D14, D18.
  - The part on the screen stays where it is, and the rest appears below it.
  - On Android and desktop, in a chat shorter than the window, the part may move up.
  - The message stays whole until the chat is opened again.
- R4 (U4). A live message is folded while it is updated. Its typing dots follow "Read more".
  Source: D2, D23.
- R6 (U6). The menu of a folded message has "Full screen", also after "Read more".
  It shows the whole message on a screen of its own, drawn as in the chat, with Copy.
  Source: D6, D8, D21, D24.
  - The menu opens with a long press on phones and a right click on desktop.
  - On Android the screen is full screen.
  - On iOS it is a sheet.
  - On desktop it is over the chat.
  - On iOS 15 the menu of a fold candidate over 24 drawn lines has it also when it is not folded (D24, D25).
- R7 (U7). A silent message, sent without notification, is shown as its first 4 lines when it has over 8.
  It fades and has "Read more" as in R1, with 8 in place of 24 in the count of D25. Source: D10, D23, D25.
  - A message is silent by the priority its sender set, which every item has.
  - Agents' messages in Claude Code sessions are sent silent.
  - Other messages, high priority included, fold as in R1.
- R8 (U8). Item info shows each version folded as its message is in the chat, with "Read more".
  Source: D11, D15.
  - "Read more" shows that version whole in place until item info is closed.
  - Item info has no "Full screen".
  - Copy and Share of a version get its whole text.

R5 is removed (D15). It cut the places of U5 to the first 1,000 characters of a message.

## 6. System design

The change is in the apps only: the Android and desktop app, and the iOS app.
The core and the protocol are unchanged (D13).

```mermaid
flowchart LR
  I["Chat item: its text, its formatted text, its priority"]
  FD["Item view<br/>the whole text laid out, clipped and faded<br/>Read more"]
  I --> FD
  FD -->|"Read more"| WH["Item view: the whole text"]
  WH -->|"the chat is opened again"| FD
  MN["Message menu: Full screen, when the text is over the limit"]
  FD --> MN
  WH --> MN
  MN --> FS["Full-screen view: the whole text, Copy"]
  V["Item info: the versions of the item"]
  VF["Each version folded with the limits of its item<br/>Read more shows it whole"]
  V --> VF
```
