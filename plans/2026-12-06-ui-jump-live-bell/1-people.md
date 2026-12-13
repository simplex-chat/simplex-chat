# The chat stays in place, LIVE beside the time, the bell for unread

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Questions: [questions.md](questions.md). Specification: [3-spec.md](3-spec.md).

## 1. Problem

When a message below the screen arrives, grows or moves down, the messages on the screen move, and the text being read or selected moves away. In the session groups of the Claude Code plugin, answers and steps are live messages that grow, and the cards of subagents are live messages that move down when they are updated; in its main group, the session board moves down (packages/simplex-chat-mcp/src/hub.ts:433, :450, main-group.ts:236-238; #8314, #8458). In the flat layout a live message has a LIVE line above its text, removed when the message ends; a bell is drawn beside the time of an important message, also after it is read, and beside the unread circle while it is unread.

Corrected premises. The bell was taken as the mark of an important message, sent or received, read or unread, from plans/2026-10-13-message-priority.md:51 ("chat view: bell in the meta of the item, sent and received, in both layouts") and its build in #8314 (iOS CIMetaView.swift:135-137, Kotlin CIMetaView.kt:98-100); in the owner's meaning, the bell is the unread circle of an important message (D3). LIVE was placed right of the time from the words of item 37863; the owner places it left of the time (D2). The member's own message was treated as a new case of the chat position (Q6); sending stays as it is (D5). Following at the bottom was offered for removal (Q1 C) and for a stop during a selection without resuming; the request is only about scrolling while the newest message is out of view or not close to it (D4).

What the apps do today, on master of 2026-12-06 (c82a25413):

| # | Event | iOS | Android and desktop |
|---|---|---|---|
| 1 | A message arrives while scrolled up | the chat scrolls 34 pt, animated, once for the messages of each 0.2 s: ChatView.swift:992-998, EndlessScrollView.swift:619-621, ChatModel.swift:103-106 | the chat scrolls 39 dp, animated on Android, when one or two rows are added in a frame; after more rows in a frame, the chat is not scrolled: ChatView.kt:2566-2588 |
| 2 | A message arrives at the bottom | the chat scrolls to it when the newest message was the lowest on the screen, also partly below it: ChatView.swift:994-995 | the same, by the first visible index 0 or 1 after the insertion: ChatView.kt:2584-2585 |
| 3 | The newest message grows while it is the lowest message on the screen | it grows upward and the messages above it move up: EndlessScrollView.swift:347-352 | the same: the key and offset of the lowest visible item of the reversed list are kept, ChatView.kt:2425-2438, 3720 |
| 4 | A message on the screen grows | the messages above it move up: EndlessScrollView.swift:403-409; the lowest message on the screen grows downward, unless it is the newest: :347-353 | the messages above it move up; the lower edge of the lowest message on the screen is kept, and it grows upward, as in row 3 |
| 5 | A message moves down ("updated as new") | it is removed and inserted as the newest item, and the chat scrolls as in rows 1 and 2: ChatModel.swift:851-856, 880-882; when it was the lowest message on the screen, the messages above it are replaced by the newest ones: EndlessScrollView.swift:333, 339-403 | it is removed and added in one step: ChatModel.kt:762-764; the count of rows is unchanged and is not emitted (`distinctUntilChanged`, ChatView.kt:2572-2574), so the chat is not scrolled to it at the bottom; when it was the lowest message on the screen, the list moves with it to the bottom (key anchor, ChatView.kt:3720) |
| 6 | A live message ends | the LIVE line is removed and the row shrinks: FramedItemView.swift:75-77; at the bottom the messages move down: EndlessScrollView.swift:299, 630-637 | the LIVE line is removed: FramedItemView.kt:320-322; the row gaps change with it: TerminalItemView.kt:138-139, 150-151, 163-167 |
| 7 | An important message is shown | the bell is drawn before the other icons, read or unread, sent or received: CIMetaView.swift:135-137; the unread circle is drawn beside it: CIMetaView.swift:153-161, ChatTypes.swift:4719 | the same: CIMetaView.kt:98-100, 115-128, ChatModel.kt:4377 |
| 8 | The chat list shows an important message | only while it is unread: the bell is drawn in place of the "@" sign, inside the badge for one unread message, beside the count badge for more (ChatPreviewView.swift:227-253), and in place of the unread "●" of a tag (ChatListView.swift:1060-1062); the core counts an important message as a mention (Internal.hs:3124) | the same: ChatPreviewView.kt:469-506, ChatListView.kt:1388-1427 |
| 9 | Flat rows without the time | the unread circle is hidden with the time; the bell is drawn: TerminalItemView.swift:216-221, CIMetaView.swift:72-74 | the same: TerminalItemView.kt:156-161, CIMetaView.kt:284-286 |
| 10 | The member sends a message | as rows 1 and 2: the sent message is added as a new item, ComposeView.swift:1802-1806 | as rows 1 and 2: ChatModel.kt:595-646 |

Text in messages is selected only on desktop (ChatView.kt:167, TextSelection.kt); a received message is marked read 0.6 s after it is shown (ChatView.swift:1930-1941, ChatView.kt:3145-3150).

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A member reading earlier messages, while messages arrive, grow or move down below the screen | The text on the screen stays where it is |
| U2 | A member at the bottom of a chat, while a live answer is written | Sees the answer as it is written, as today |
| U3 | A desktop member selecting text above a live answer at the bottom | The text stays still while it is being selected; when the selection stops, the chat scrolls to the answer and follows it again |
| U4 | A member reading a flat chat with a live message | LIVE is on the line of the time, beside it |
| U5 | A member looking for what needs attention | An unread important message has a blue bell in place of the unread circle; once it is read, the bell is gray in the same place |
| U6 | A member who sends a message | The chat scrolls as today, which shows that the message was sent |

## 3. Product surface

The position of the chat, today and proposed:

![The position of the chat](images/1-03-scroll.svg)

LIVE in the flat layout:

![LIVE left of the time](images/1-01-flat-live.svg)

The bell of important messages:

![The bell in the circle's place](images/1-02-bell-unread.svg)

## 4. Flows

The position of the chat at each change of its messages:

```mermaid
flowchart TD
  C["a message arrives, grows, shrinks,<br>is edited or moves down"] --> O{"is it a new message<br>the member sends?"}
  O -- yes --> T0["as today (D5)"]
  O -- no --> B{"at the bottom? the newest or the second newest<br>message is the lowest one visible (D4, D6)"}
  B -- yes --> S{"is the mouse dragged<br>to select text? desktop (D9)"}
  S -- no --> T1["the chat follows<br>the newest message (D4, D7)"]
  S -- yes --> K
  S -- "yes, when the drag ends" --> T2["the chat scrolls<br>to the newest message (D8)"]
  B -- no --> K["the top message on the screen stays in place;<br>only the messages below a changed one move (D1)"]
```

## 5. Principles and rules

| | Rule |
|---|---|
| R1 (U1) | When the chat is not at the bottom, every message on the screen stays in place after a change below the screen; after a change of a message on the screen, only the messages below it move (D1, D4). |
| R2 (U2, U3) | At the bottom (the newest or the second newest message is the lowest one visible), the chat follows the newest message: each new message (D4), also several at once and each message moved down (D7), and its growth, as today, also of a newest message taller than the screen (D6). While the mouse is dragged to select text on desktop, R1 applies; when the drag ends, the chat scrolls to the newest message once if it was at the bottom as the first message arrived during the drag and was not scrolled up meanwhile, and follows it again; text that stays selected moves with the chat (D4, D8, D9). |
| R4 (U4) | In the flat layout, LIVE is drawn left of the time, in the size and colour of the time, and the LIVE line above the text is removed; bubbles are unchanged (D2). |
| R5 (U5) | The bell is drawn in the place of the unread circle of a received important message: blue while unread, gray once read. The circle of a received normal message is drawn while it is unread, and nothing once it is read, as today. The delivery ticks of a sent message are drawn there, without the bell. The bell beside the time is removed (D3). |
| R6 (U5) | In flat rows without the time, the bell is hidden with the time, as the circle (D3). |
| R8 (U4) | In flat rows without the time, LIVE is drawn alone at the row end of a live message (D2). |
| R10 (U6) | When the member sends a message, the chat scrolls as today (D5). |

## 6. System design

```mermaid
flowchart LR
  E["core events:<br>newChatItems,<br>chatItemUpdated;<br>sent items"] --> M["ChatModel:<br>items added, replaced,<br>moved to the end"]
  M --> P{"position rule<br>(section 4)"}
  P -- "at the bottom" --> S["follow<br>the newest"]
  P -- "not at the bottom,<br>or text being selected" --> T["keep the top message<br>on the screen in place"]
  M --> V["item views:<br>the time with LIVE in flat rows,<br>the bell in the circle's place"]
```

The position rule is applied on iOS in the chat view and its scroll view (ChatView, EndlessScrollView), and on Android and desktop in the chat view around its reversed list (ChatView.kt). The core and the protocol are unchanged.
