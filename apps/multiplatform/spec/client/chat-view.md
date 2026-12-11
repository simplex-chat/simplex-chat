# Chat View Specification

Source: `common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatView.kt`

---

## Table of Contents

1. [Overview](#1-overview)
2. [ChatView Composable](#2-chatview-composable)
3. [Message List](#3-message-list)
4. [ChatItemView](#4-chatitemview)
5. [Message Types](#5-message-types)
6. [Context Menu Actions](#6-context-menu-actions)
7. [ChatInfoView](#7-chatinfoview)
8. [GroupChatInfoView](#8-groupchatinfoview)
9. [Source Files](#9-source-files)
10. [Terminal Layout](#10-terminal-layout)

---

## Executive Summary

The Chat View is the primary message display and interaction surface in SimpleX Chat. It is built around the [`ChatView`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatView.kt#L99) composable, which orchestrates a `ChatLayout` containing a reverse-scrolling `LazyColumn` of `ChatItemView` items and a `ComposeView` for message input. The view supports direct chats, group chats, local notes, and contact connections, with per-chat theming, search/filter, multi-select, and side-panel info modals. Message rendering is delegated to type-specific composables in the `views/chat/item/` package.

---

## 1. Overview

```
ChatView
|-- ChatLayout
|   |-- ChatInfoToolbar            (top/bottom app bar with back, title, call, search, menu)
|   |-- SupportChatsCountToolbar   (reports/support banner, group only)
|   |-- ChatItemsList              (LazyColumnWithScrollBar, reverse layout)
|   |   |-- ChatViewListItem
|   |   |   |-- DateSeparator
|   |   |   |-- MemberNameAndRole  (group received messages)
|   |   |   |-- MemberImage        (group received messages)
|   |   |   |-- ChatItemView       (message type routing)
|   |   |   +-- TerminalChatItemRow (terminal layout, replaces the three lines above)
|   |   |       |-- sender row, avatar in groups
|   |   |       +-- ChatItemView
|   |   |-- ChatBannerView         (first item: chat profile banner)
|   |   +-- FloatingButtons        (scroll-to-bottom, unread counter)
|   |-- ComposeView               (message composition area)
|   |   |-- ContextItemView        (reply/edit/forward/report indicator)
|   |   |-- previewView            (link/media/voice/file preview)
|   |   +-- SendMsgView            (text input + send/voice/timed buttons)
|   |-- GroupMentions              (mention autocomplete popup)
|   |-- CommandsMenuView           (bot commands popup)
|   +-- ChooseAttachmentView       (bottom sheet for attachment type)
|-- ChatInfoView                   (contact info, end modal)
+-- GroupChatInfoView              (group management, end modal)
```

---

<a id="ChatView"></a>

## 2. ChatView Composable

**Location:** [`ChatView.kt#L98`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatView.kt#L98)

```kotlin
fun ChatView(
  chatsCtx: ChatModel.ChatsContext,
  staleChatId: State<String?>,
  scrollToItemId: MutableState<Long?>,
  onComposed: suspend (chatId: String) -> Unit
)
```

### State Management

| State Variable | Type | Purpose |
|---|---|---|
| `showSearch` | `MutableState<Boolean>` | Controls search bar visibility |
| `searchText` | `MutableState<String>` | Current search query text |
| `composeState` | `MutableState<ComposeState>` | Full compose area state (message, preview, context, mentions) |
| `attachmentOption` | `MutableState<AttachmentOption?>` | Selected attachment type from bottom sheet |
| `selectedChatItems` | `MutableState<Set<Long>?>` | Multi-select mode item IDs; `null` = selection off |
| `showCommandsMenu` | `MutableState<Boolean>` | Bot commands menu visibility |
| `contentFilter` | `MutableState<ContentFilter?>` | Active content type filter (images, videos, etc.) |
| `availableContent` | `MutableState<List<ContentFilter>>` | Content types available in this chat |
| `activeChat` | `State<Chat?>` | Derived from `chatModel.chats` matching `staleChatId` |
| `unreadCount` | `State<Int>` | Unread message count derived from chat stats |

### Chat Loading

On chat ID change (via [`snapshotFlow` on `chatModel.chatId.value`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatView.kt#L180)):

1. Marks unread chat as read (`markUnreadChatAsRead`)
2. Clears group members state
3. Resets search, content filter, and selection
4. Fetches available content types (`updateAvailableContent`)
5. For direct chats, loads contact info and connection stats
6. For groups with pending membership, opens member support chat

### Chat Type Routing

The outer [`when (chatInfo)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatView.kt#L275) branches:

| ChatInfo Type | Behavior |
|---|---|
| `ChatInfo.Direct`, `ChatInfo.Group`, `ChatInfo.Local` | Full `ChatLayout` with compose, search, reactions, per-chat theme |
| `ChatInfo.ContactConnection` | `ModalView` wrapping `ContactConnectionInfoView` |
| `ChatInfo.InvalidJSON` | `ModalView` with raw JSON display and share button |

---

## 3. Message List

**Location:** [`ChatView.kt#L1768`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatView.kt#L1768) (`ChatItemsList` composable)

The message list is a `LazyColumnWithScrollBar` with `reverseLayout = true`, meaning index 0 is the newest message at the bottom of the screen.

### Key Behaviors

- **Merged Items:** Messages are grouped via [`MergedItems.create()`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatView.kt#L1832), which collapses consecutive similar system events into expandable groups. Revealed state is tracked in `revealedItems`; `MergedItem.revealed` is true for a single item and for a revealed group row. The newer and older neighbours of a list item (`ListItem.prevItem`, `nextItem`) are the nearest shown items ([`shownNeighbour`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatItemsMerger.kt#L121-L125)); the grouping by `mergeCategory` uses the adjacent items. Sender rows, row gaps and the time grouping read these neighbours, so a hidden item between two messages of one sender leaves one sender row. `ChatItemsList` creates the merged items again when the developer tools setting changes.
- **Hidden Items:** an integrity error that is not marked deleted is hidden while developer tools are off ([`ChatItem.hiddenInChat(developerTools)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatItemsMerger.kt#L118-L119)). Its row draws nothing in both layouts; as the oldest loaded row, it draws only the date separator at its top, with the date of the nearest shown newer item. The shown rows around it draw the date separator between them. With developer tools the error is drawn by `IntegrityErrorItemView`; a marked deleted error is shown as other marked deleted items, also without developer tools.
- **Pagination:** `PreloadItems` triggers `loadMessages` with `ChatPagination.Before` (older) or `ChatPagination.Last` (newer) when the user scrolls near list boundaries.
- **Scroll To Item:** `scrollToItem` lambda supports animated scrolling to a specific item ID, used by search result taps and quoted message navigation.
- **Position on changes:** [`KeepChatPosition`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatView.kt#L2569) applies each change of the merged items, before the measure that shows it. At the bottom (`firstVisibleItemIndex == 0` before the change), the list follows new messages, messages moved down and the growth of the newest message (`scrollToItem(0)`, animated on Android). Otherwise, and at the bottom while text is being selected on desktop, the top message on the screen stays in place ([`keepTopRowInPlace`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatView.kt#L2611), `requestScrollToItem`): a change of a message moves only the messages below it; a removed or moved top message gives its upper edge to the next message. When the selection stops, the list scrolls to the newest message if it was at the bottom when the selection changed and was not scrolled up. A new sent message scrolls the list by 39dp when it is not at the bottom. During a scroll, the top message is not kept: changes are applied by the list's key of the first visible item. After a page or a received message below a split at the newest message, the list is not scrolled to the newest message; a message the member sends is scrolled to as above.
- **Unread Marking:** `MarkItemsReadAfterDelay` composable marks newly visible received items as read after a brief delay.
- **Date Separators:** `DateSeparator` composable renders between messages when the date changes (via `ItemSeparation.date`).
- **Swipe to Reply:** `SwipeToDismiss` modifier on each item (EndToStart direction, 30dp threshold) sets `ComposeContextItem.QuotedItem`.
- **Selection Mode:** When `selectedChatItems` is non-null, a checkbox overlay appears on each item; a full-width clickable overlay toggles selection.

### Item Layout (ChatViewListItem)

- **Group received messages** with `showAvatar = true`: Column layout with `MemberNameAndRole` header, `MemberImage` (clickable to `showMemberInfo`), and message bubble. Avatars in chats take clicks through `AvatarClickArea` over the image: its hover and press indication is clipped to the avatar's shape (`profileImageShape`): a circle for placeholders, the photo's rounded square with the corner radius setting for photos (user); Flat senders use it too. The name starts at the bubble edge, 4dp after the avatar, as the bubble (user, as iOS).
- **Group received without avatar:** Indented to align with avatar-bearing messages.
- **Sent messages (group or direct):** Right-aligned with larger start padding.
- **Direct messages:** Symmetric padding (76dp opposite side).
- **Terminal layout:** When `LocalChatLayout.current` is `ChatLayoutMode.Terminal`, all chat types render through `TerminalChatItemRow`, which wraps `ChatItemView`, instead of the branches above (see section 10). The selection offset applies to sent items too.

---

<a id="ChatItemView"></a>

## 4. ChatItemView

**Location:** [`item/ChatItemView.kt#L71`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/ChatItemView.kt#L71)

```kotlin
fun ChatItemView(
  chatsCtx, rhId, chat, cItem, composeState, imageProvider,
  useLinkPreviews, linkMode, revealed, highlighted, hoveredItemId,
  range, selectedChatItems, searchIsNotBlank, fillMaxWidth,
  selectChatItem, deleteMessage, deleteMessages, archiveReports,
  receiveFile, cancelFile, joinGroup, acceptCall, acceptFeature,
  openDirectChat, forwardItem, scrollToItem, scrollToItemId,
  scrollToQuotedItemFromItem, setReaction, showItemDetails,
  reveal, showMemberInfo, showChatInfo, showViaProxy,
  showTimestamp, itemSeparation, ...
)
```

The composable routes based on `cItem.content` and `cItem.meta.itemDeleted`:

- **Deleted items** -> `DeletedItemView` or `MarkedDeletedItemView`
- **Message content** (`SndMsgContent`, `RcvMsgContent`) -> `FramedItemView` or specialized views depending on `msgContent` type
- **Call items** -> `CICallItemView`
- **Integrity/decryption errors** -> `IntegrityErrorItemView`, `CIRcvDecryptionError`; the row of a hidden integrity error draws nothing (section 3)
- **Group invitations** -> `CIGroupInvitationView`
- **Events** (group/direct/connection events) -> `CIEventView`
- **Feature changes** -> `CIChatFeatureView`, `CIFeaturePreferenceView`
- **E2EE info** -> `CIEventView`
- **Chat banner** -> handled at list level, not in `ChatItemView`
- **Invalid JSON** -> `CIInvalidJSONView`

### Reactions

`ChatItemReactions` row renders below each message bubble, showing emoji reaction counts. Tapping own reactions removes them; tapping others' opens a member list dropdown.

### Context Menu

Long-press or right-click opens a dropdown menu with context-sensitive actions (see section 6).

### Terminal Layout Adjustments

When `LocalChatLayout.current` is `ChatLayoutMode.Terminal` (each view compares the layout where it uses it), `ChatItemView` and the item views it calls keep their content and start at one text edge, `CHAT_ITEM_TEXT_PADDING` (12dp) inside the item; messages are drawn without the bubble fill and tail:

- Items are start-aligned for both directions ([`alignEnd`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/ChatItemView.kt#L125)). The item click has no indication; the row draws it (section 10). `GoToItemButton` is placed as described in section 10 ([L345](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/ChatItemView.kt#L345), [L817](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/ChatItemView.kt#L817)). Voice items use the arrangement of received items for both directions.
- [`chatItemTailEnabled()`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/ChatItemView.kt#L1220) returns false, so `shapeStyle` draws no tail.
- `FramedItemView` has a transparent background. Headers (report, moderated, blocked, deleted, forwarded) and the quote have no background and start at the text edge; the live header is drawn in bubbles only, and LIVE is drawn with the time (below). The quote has the bar of Markdown quotes ([`Modifier.quoteBar`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/MarkdownBlocks.kt#L166)), its text in `onSurface` at 70%, 15sp. The quote is a card (cards, below), [`terminalQuoteTop(item)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L150-L151) below the part above it: `TERMINAL_PARAGRAPH_GAP` below a report or deletion header, otherwise 0. The bar spans the whole quote row, including an image or video thumbnail; the thumbnail has the message corner clip of media (`thumbnailClip`, `clipChatItem`, rounded by the `chatItemRoundness` preference, square at 0) and stands 12dp after the quote text, or 12dp after the bar when the quote has no text and no sender (`QuotedMsgOrGap`, `QUOTE_BAR_GAP`); the file, voice and chat link icons of the quote have no top padding. Headers: `TERMINAL_HEADER_TOP_GAP` (2.5sp) above, `TERMINAL_HEADER_BOTTOM_GAP` (1.5sp) below; the header text uses `chatTextStyle` at its size in `secondary`, and the icon is centred on it and takes no height (`Modifier.inlineIcon()`).
- Images, videos, link previews and chat link cards are cards (below), start at the text edge, [`terminalCardTop(item)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L147-L148) below the part above them (`TERMINAL_PARAGRAPH_GAP` below a header or the quote, otherwise 0), and keep the message corner clip ([`mediaModifier`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/FramedItemView.kt#L57)). Link previews and chat links are cards in the quote colour ([`cardModifier`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/FramedItemView.kt#L59)). An image, a video or the image of a link preview is as wide as `flatMediaWidth` of the width it is given (`Modifier.mediaWidth`, `CIImageView.kt`): that width up to `DEFAULT_MAX_IMAGE_WIDTH` (500dp) when the media is wide, 0.75 of it when it is tall or square (`isTallMedia`: width × 0.97 ≤ height); classic: `fixedMediaWidth`, 0.75 of min(500dp, the window less 100dp) for tall media (`imageViewFullWidth`). The image and the player inside the media box fill it (`Modifier.mediaContentWidth`). The box's layout takes at most `fixedMediaWidth`, or `DEFAULT_MAX_IMAGE_WIDTH` in flat rows, also when an intrinsic measurement gives it an unbounded width. The maximum intrinsic width of the media is `DEFAULT_MAX_IMAGE_WIDTH`, so the `width(IntrinsicSize.Max)` column of a captioned item is the wider of 524dp (the media and its two text edges) and the caption, at most the row, and the media is given the same width as without a caption. The column of an image or video without caption is as wide as the media, so the time is placed beside tall media when it fits. The item itself is not clipped (`clipChatItem` of `FramedItemView` and `ChatItemView` is skipped), so headings and emoji are drawn whole. Captions are selected by the classic conditions.
- Captions (user, D30): the text below an image, video, link preview, chat link card, voice message or file is laid out as the text of a close follow-up message, the time on it only. `PriorityLayout` measures it in the full width of the item (`limitToPriorityWidth = false`; classic: the width of the media) and places the elements at the start edge in both directions (`placeRelative`), the caption of a link preview has no width limit (classic: `DEFAULT_MAX_IMAGE_WIDTH`), and a chat link card keeps its own width (`width(IntrinsicSize.Max)`). Its gap below the media is the gap from the same media without text to a close follow-up message. An image or video without caption keeps the classic limit (`limitToPriorityWidth = true`): a quote or header above it takes the width of the media, so the white time over the media stays on its bottom end corner.
- [`CIMarkdownText`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/FramedItemView.kt#L488): top padding [`terminalTextTop(item)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L141-L145): `TERMINAL_PARAGRAPH_GAP` below a card (the quote, or content other than text: an image, video, voice message, file, link preview or chat link card) and below a header when the text starts with a code block, table or rule; 0 instead when the text starts with empty lines (block Markdown: `leadingEmptyLines`; other text: a line break at its start, except in reports, whose first line holds the reason), which are then the gap (the larger of the two; cards, below); below a header (forwarded, deleted, report; [`hasQuoteOrHeader(ChatLayoutMode.Terminal)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/ChatItemView.kt#L836-L837)) and no quote, `TERMINAL_LEVEL_STEP` when the text starts with a heading; otherwise 0. No bottom padding. Its text style: `body1` in `messageTextColor()`, merged with `chatTextStyle` at the `body1` size. The default style of `MarkdownText` is classic and is used outside the rows (the compose context preview).
- Code block cards, table cards and rules of `MarkdownBlocks` are cards (below) without margins; the gap between a card and the block next to it is the larger of `TERMINAL_PARAGRAPH_GAP` and the empty lines typed between them (bubbles: `TERMINAL_BLOCK_TOP_GAP` (5.75sp) above, `TERMINAL_BLOCK_BOTTOM_GAP` (5sp) below). The last block of a message without a meta line (`marksLastBlock`; a live message has the meta line with the typing indicator) is also marked with `messageLastLine()`: the time moved under it is `TERMINAL_META_GAP` below its edge (section 10). The typing line under a last card is `TERMINAL_PARAGRAPH_GAP` below it. In a message of rules only, the rules are at least as wide as the copy of the time (`ruleMinWidth` of `MarkdownBlocks`, measured by `MarkdownText`; user, D31), as in classic, where the meta line sets the width; the time stays beside them unless a wider quote or header widens the item so that the rule leaves no room for the time.
- Text blocks of [`MarkdownBlocks`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/MarkdownBlocks.kt#L59): a heading that does not start the text adds `TERMINAL_LEVEL_STEP` (4.75sp), also in bubbles (outside chats: no gap); above a heading that starts the text, the gap is the row gap (`terminalRowGap`) or `terminalTextTop`. A block after a heading, other than a heading, has `TERMINAL_HEADING_BOTTOM_GAP` (half of `TERMINAL_LEVEL_STEP`, 2.375sp) above it instead, so a heading is nearer to its own text than to the text above it. Each empty line typed before or between blocks and list entries (`emptyLines`; before the first block `leadingEmptyLines`) adds `emptyLineHeight`: in terminal rows `TERMINAL_PARAGRAPH_GAP`, the gap between messages (user); in bubbles and outside chats one line of the text style, its line height in proportion to the font size in px, as Android sets text line heights above font scale 1.05. The core sends `markdownBlocks` for text with block syntax or an empty line, up to 2000 markup tokens; text without them is one text in all layouts, each of its empty lines one line of the text style. After the last block, in bubbles, the empty lines are the line breaks of the tokens after it (the core removes one final line break of the text), less one when the text does not end with a line break (`trailingEmptyLines`), as in plain text, where the last line holds the time; when there are any, the meta line follows them. Terminal rows draw no empty lines after the last block, so the time is beside the last line when it fits (user). A gap has at most `MAX_EMPTY_LINES` (100) empty lines.
- Text styles: [`chatTextStyle(fontSize, color)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L82-L89) sets the line height to font size × `CHAT_LINE_HEIGHT_RATIO` (22/16) × f(w) and `LineHeightStyle(Proportional, Trim.None)`, in terminal rows and in bubbles (`usesChatTypography()`: `LocalChatLayout` is `ChatLayoutMode.Terminal`, or `LocalBubbleLayout`); outside chats it returns `TextStyle.Default`. Every line takes the full line height, one-line texts included. The space added to a line is split in the ratio of the font's ascent to its descent. On desktop each run of a line is given its own line box; with this alignment, runs of different sizes (the 12sp time in the copy of the meta) are placed on one baseline in a line of the body line height. f(w) = 1 − `CHAT_LINE_HEIGHT_CONTRAST_SLOPE` (0.1515) × (1 − w); w: the L* contrast of the text colour against `MaterialTheme.colors.background`, divided by that of `messageTextColor()`, limited to 0…1, and 1 when the message text has no contrast. Used for message text and captions (the style of `CIMarkdownText`), Markdown quotes (text colour at 70%), code, headings (body line height × scale), quote text and the quote's sender (in `body1`, Inter), the sender name and role, event texts ([`chatEventTextStyle(base)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/CIEventView.kt#L21-L23): 12sp, `secondary`, merged into `base`, by default `LocalTextStyle.current`; in both layouts the text direction is left unspecified, which Compose resolves to the layout direction, so that an event starting with a name in the opposite direction keeps the copy of the time at the end of the row), header texts and the time. For names and the white time over media (`lineHeightColor` of `CIMetaView`), f is computed with the message text colour. Line heights in the light and dark themes: message text 22sp, quote text 19.6sp and 19.9sp, event text and time 15.1sp and 15.4sp.
- Headings: body size × `TERMINAL_HEADING_RATIO` (1.25) to the power 2, 1, 0 for levels 1, 2, 3, 25, 20 and 16sp for 16sp text; levels 4–6 also at the body size; all bold (also in bubbles; Markdown outside chats: 1.5, 1.3, 1.15); line heights scaled the same. `Modifier.headingBox` lays a heading out with the space of a body line above its capitals and below its last baseline (Inter cap height 2048/2816 em). It uses the px ratio of the body and heading font sizes: Android scales font sizes non-linearly from font scale 1.03 and, above 1.05, sets line heights in proportion to the font size in px, so the capitals are placed as body capitals at every font scale (within 1px at 1, 1.15 and 1.3).
- Files and voice messages are cards (below): `terminalCardTop(item)` above them (`terminalTop` of `CIFileView`,
  passed by `FramedItemView`; the top padding of `CIVoiceView`), no padding below, no padding of the file icon.
  Voice messages drawn by `FramedItemView` (with a caption, a quote or a header; `hasText = true`):
  the layout of a voice message drawn alone (its indicator), without its own time; no padding below the item.
  The slider of a voice message follows its time on the line of the controls,
  and goes under them when less than 44dp and its padding remain beside them;
  then a stopped voice message without text keeps the slider's 48sp line too,
  so that it keeps its height when playback starts (`VoiceControlsLayout` `keepsSliderLine`),
  and with its time hidden it decides with the width that the speed's box takes while playing (`metaGrowth`);
  bubbles and voice messages drawn by `FramedItemView` keep none.
  While a voice message without text plays or is paused mid-way (`VoicePlayback.inProgress`),
  `PlaybackSpeedButton` is in its meta in place of the time, on the time's line (`TerminalVoiceMeta`):
  after the status, edited mark and timer of `CIMetaView(timestampReplaced = true)` and the 4dp the time has there,
  at the start of the time's box, as wide as the time (`PlaybackSpeedButton` `reserve`),
  a wider speed extending past the box into the padding after the meta,
  so that the status and the slider keep their places;
  with the time hidden, right before the status, edited mark and timer of `CIMetaView`,
  at the end of a box as wide as the widest speed (`AllSpeeds`), so that they keep their places
  (bubbles: 8dp after the time of received messages, right before the meta of sent ones,
  whose leading padding and status spacer make the same visible gap).
  A voice message drawn by `FramedItemView` without text (a reply or a forwarded message)
  shows the speed in a bubble right before its meta, which then leaves out its invisible status spacer
  (`CIMetaView` `statusSpacer`), at the end of a box as wide as the widest speed (`AllSpeeds`),
  from the playback state that `ChatItemView` passes to `FramedItemView` and `CIVoiceView` (`VoicePlayback`);
  in terminal rows it shows the speed in its meta as a voice message without text drawn alone does
  (`TerminalVoiceMeta`), and with the time hidden that meta keeps the speed's box while stopped too (`keepsWidth`),
  so that the quote and the header keep their width when playback starts;
  with text it shows none, as do the chat list (`smallView`) and the recording preview (`ComposeVoiceView`).
- Emoji-only items, also under a quote or a header, are cards (below): `terminalCardTop(item)` above, no padding below (classic: 8dp; under a quote or header the text paddings of a bubble). Under a quote or a header the emoji is not stretched to the item width, so its reported last line is the emoji itself; `PriorityLayout` places it at the start edge in both directions.
- Item gaps: one gap above each row, [`terminalRowGap(item, older, separated, largeGap, hasSenderRow)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L138-L139), passed by `ChatItemsList` as `topGap` of the row. It is `TERMINAL_PARAGRAPH_GAP` when an older item exists, the rows are not separated and one of these holds: the gap to the older item is large; the row shows a sender row; either item is not one-line ([`isOneLine(ChatLayoutMode.Terminal)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L163-L164): text or unknown content without a file, without quote, header, deletion or report, without block Markdown and without a line break in the text, so that a large emoji is one-line and an event is not; user). Otherwise it is 0, also below a reactions row, so that close one-line messages of one sender have no gap between them when one has reactions (user). `separated` (`terminalRowsSeparated`): a date separator is drawn between the two rows (the older row is revealed, a single item or a revealed group row, and its date differs from that of the oldest item of the row), or the older item is the chat banner. `older` is the nearest shown older item (section 3); for a collapsed group, the nearest shown item older than the group, and `largeGap` is computed against the oldest item of the group. The bottom of a row is `TERMINAL_LEVEL_STEP` when a date separator is drawn below it, 8dp for the newest row, as classic, otherwise 0 (`ChatItemBox(top, bottom)`; classic: half of `BUBBLE_CLOSE_GAP` or `BUBBLE_FAR_GAP` above and below). The sender row has no gap of its own below it, other than the gap above a card (cards, below), and none above it: the avatar reaches into the gap above (section 10, Row Layout). The gaps are constants in sp at the top of `TerminalItemView.kt`, converted to dp with the font scale. The bottom padding of call items (8dp) and the 6dp between the two rows of the forwarded-from header are classic.
- Vertical gaps, between line boxes and block edges, are multiples of the paragraph unit `TERMINAL_PARAGRAPH_GAP` (P: a third of the line height of 16sp text, 7.33sp; user):

```
0       lines of a message; close one-line messages of one sender, also below a reactions row; the sender name and the line under it; reactions under a line of text
n × P   n empty lines typed in a message; headings add TERMINAL_LEVEL_STEP above and TERMINAL_HEADING_BOTTOM_GAP below
P       other messages, also of one sender; a sender change, above the name; above and below an event; next to a card
P + H/2 a sender change in a group, above the avatar (H: TERMINAL_LEVEL_STEP)
```

In chats with avatars the item is in the message column, after the avatar column (section 10, Row Layout).

- Cards: images and videos, link previews, chat link cards, code blocks, tables and rules, files, voice messages, the quote, large emoji, group invitations, and the rounded cards of deleted and error items (`ItemTextCard`, `DecryptionErrorCard`). Each is marked with [`Modifier.messageCard()`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L239); the marks are read in terminal rows only. A card has `TERMINAL_PARAGRAPH_GAP` next to text or another card of its item, as the top padding of the lower part. At the top of an item it has none above it: `TerminalChatItemRow` adds `TERMINAL_PARAGRAPH_GAP` under the sender row when the item reports a card at its top. At the bottom of an item it has none below it: `ItemWithMeta` adds `gapBelowCard` when the content reports a card at its bottom, [`terminalReactionsGap(item)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L153-L154), `TERMINAL_PARAGRAPH_GAP` when reactions follow as a line of text, otherwise 0.
- Event, feature and member-created items use [`chatEventPadding()`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/CIEventView.kt#L25-L28): in terminal rows the text edge at the sides and no padding above and below, so that the row gap, `TERMINAL_PARAGRAPH_GAP`, separates an event from the rows above and below it (classic: 6dp at the sides, above and below). The icons of feature and preference items are centred on the text and take no height (`Modifier.inlineIcon()`); the row of merged feature icons is one event text line high; both also in bubbles. `CIEventView` has no line limit in terminal rows, so the copy of the time stays at the end of the text (user, D23; classic: 4 lines). Voice and call items, reactions and group invitations start at the text edge. The rounded cards of deleted and error items (`ItemTextCard`, `DecryptionErrorCard`) start [`terminalPillStart()`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L456-L457) into the message column: `CHAT_ITEM_TEXT_PADDING` less the gutter of the row, at least 0, read from [`LocalTerminalGutter`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L454), which `TerminalChatItemRow` provides. In groups the card starts at the column and its text, 12dp inside, is on the text edge of the messages, as on master (user); in chats without avatars the card starts at the text edge, 12dp from the screen edge. The voice play button and file status circle are filled with the quote colour (`sentQuote`, `receivedQuote`; classic: `sentMessage`, `receivedMessage`).
- Time and status: placed at the end of the row by [`ItemWithMeta`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L258-L272), the baseline of the time on the last baseline of the content (section 10). Message text ends with [`metaReserveCopy`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/CIMetaView.kt#L226-L272), in both layouts: a transparent copy of the meta with no-break spaces, in `FontWeight.Normal`. The copy starts with a breaking space (`breakBefore`, user) when text precedes it in its paragraph, so the time alone moves to the next line when it does not fit; the copy of the meta line under a last card or rule (`range` empty) and the copy measured for `ruleMinWidth` start with a word joiner (U+2060), which forbids a line break before the copy. The direction mark of its paragraph follows (U+200E left-to-right, U+200F right-to-left), so that the bidirectional algorithm places the copy at the end of the line, also after words in the other direction on a wrapped last line. Its spaces and texts are appended by [`reserveSpaceForMeta`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/CIMetaView.kt#L144-L224), which has the conditions of `CIMetaText`, except that the timer is reserved for every timed message, and returns the classic string unchanged, through span parameters: icon spaces and the spaces between them are no-break spaces at the `body1` size in dp (16dp converted to sp with the density, so that they keep their width at every font scale, as the icons do; also after a heading and in event text), 18dp for each icon, wider than a 12dp icon with its spacer (15dp or 16dp); after the 17dp icons one more space is added (22.5dp against 21dp): the sent and received status icons (`tallStatusIcon`, also used by `CIMetaText`) and the via-proxy icon; the time and the timer text of a disappearing message are at 12sp. The copy includes the file encryption and signature icons (`encrypted` and `signedFileVerified` of `MarkdownText`, passed by `CIMarkdownText` from the item). Text whose paragraph direction (`textLayoutDirection`: right-to-left when the first 50 characters of the message text hold a right-to-left character; all blocks and lines of a message take it) differs from the outer direction (`parentDirection`, passed by the blocks and by the meta line of a live message; otherwise `LocalLayoutDirection`) ends with a line break instead of the copy, so the time is placed on an added empty line. Emoji, and the last code block, table or rule of a message, report their width (`Modifier.messageLastLine()`); the time moves under them when the row leaves no room for it beside them. The meta line with the time is drawn under such a block only for live messages, for the typing indicator. In terminal rows the status of an item being sent (`SndNew`), completely sent (`SndSent`, complete), delivered (`SndRcvd`, receipt ok, complete), unread (`RcvNew`) or read (`RcvRead`) is drawn only with the time ([`terminalShowsStatus(status, showTimestamp)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L156-L161)), as on iOS; the status of a partial delivery, an error or a warning is drawn without the time too. The status of a received important item is the bell ([`CIStatus.statusIcon`](../../common/src/commonMain/kotlin/chat/simplex/common/model/ChatModel.kt#L4356-L4381)), at the size of the unread circle: in `primary` while unread, in the place of the circle, in the meta colour once read. In terminal rows a live item draws LIVE before the time, in the colour, size and style of the time, and alone when the time is hidden; `metaReserveCopy` and the size line of files include it. `CIMetaView`, `metaReserveCopy` and the size line of files (`CIFileView`) apply it through [`shownStatus(showStatus, meta, showTimestamp)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/CIMetaView.kt#L274-L276); in bubbles `showStatus` is unchanged. File text keeps the space reserved for the time at the end of its size line. Images and videos without a caption (`captionlessMedia`) keep the meta in `secondary` beside the media when it fits in the row, otherwise the meta is drawn over the bottom end of the media in white, as in the classic layout (`overlayMeta`). Event items are wrapped in [`ChatEventWithMeta`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/CIEventView.kt#L30-L43), which passes the separator and the end of the event text apart (`separator`, `ts`): in the classic layout two spaces and the time without a style, in the terminal layout three transparent no-break spaces in `chatEventStyle` and the transparent `metaReserveCopy` of the meta without status and edit icons, so the last word of the event text is moved to the next line with the time when they do not fit. Each view puts the separator where the classic layout has two spaces (user, D28): after the event text, or in the "Open" and "Accept" links, so the classic output is unchanged.
- Group invitations, deleted items and error items (`IntegrityErrorItemView`, `CIRcvDecryptionError`) keep their rounded coloured card. Its shape is [`terminalCardShape()`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/ChatItemView.kt#L1262-L1263): 18dp × the `chatItemRoundness` preference, without a tail, as the clip of media (user); square at 0.

### Bubbles

When `LocalBubbleLayout.current` is true (classic chats, provided by `ChatView` with `LocalChatLayout`, the classic theme preview, and the chat item and chat view previews through [`BubblePreview`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/ChatItemView.kt#L1506-L1509)), bubbles follow one inset (plans/2026-10-25-classic-bubbles.md). The previews of deleted and error items clip them as `ChatItemView` does (`clipChatItem`).

- Texts use `chatTextStyle`, as terminal rows: message text, captions, Markdown blocks, quote text and sender (`body1`, Inter), headers, the time, event texts; the texts of `DeletedItemView` and error items through [`bubbleTextStyle(fontSize, color)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L91-L93), `chatTextStyle` in bubbles only, so the cards of terminal rows keep their style (the one-line text of `MarkedDeletedItemView` keeps its style, its line height rounded by `bubbleLineHeight`). Call items are drawn as in master: `ChatItemView` provides `LocalBubbleLayout` false for them. Markdown blocks in bubbles have the heading gaps, heading sizes and `headingBox` of terminal rows; cards and rules have `TERMINAL_BLOCK_TOP_GAP` (5.75sp) above and `TERMINAL_BLOCK_BOTTOM_GAP` (5sp) below, and each empty line typed is one line of the text style.
- On desktop, [`bubbleLineHeight(lineHeight)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L95-L101) rounds a line height in bubbles to whole pixels, with the proportional alignment of `chatTextStyle`: `chatTextStyle` applies it in bubbles, and so do the last text of a group invitation (18sp, or "Tap to join" at the line height of Inter, `INTER_LINE_HEIGHT`), "Fix connection" of decryption errors and the size line of files (the line height of Inter) and the text of `MarkedDeletedItemView` (22sp); on Android the line heights are unchanged. Skia draws the baseline of a line at its top plus the rounded ascent and reports the rounded line height less the descent, which Compose rounds into `FirstBaseline` and `LastBaseline`; both are one pixel row only when ascent and descent add up to whole pixels, so the time, placed by reported baselines, is drawn on the baseline of the text (owner report); with Skia m138 it is drawn 1 px from it at some font scales (`BubbleLayoutTest.timeOffsetFromTextBaseline`).
- `BUBBLE_TEXT_INSET` (11dp, user) is the distance from a bubble or band edge to the capitals of the text under it, and from the last baseline to the edge under it; in dp, so it keeps its size at larger fonts (user). Message text, captions and an emoji under a quote or header have [`bubbleTextBoxPadding()`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/FramedItemView.kt#L575-L582): that inset less the space of 16sp text with the full line height above its capitals (`BUBBLE_LINE_ABOVE_CAPS`, 6sp) and under its last baseline (`BUBBLE_LINE_BELOW_BASELINE`, 4.375sp), at least 0; 5dp and 6.625dp at font scale 1. `BUBBLE_SIDE_INSET` (14dp, user) is the distance from the bubble sides to message text, captions, an emoji under a quote or header and the end of the time. Header bands, the quote band and deleted and error items use [`Modifier.bubbleTextPadding(firstLineFontSize, bottom)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/FramedItemView.kt#L571-L573): `BUBBLE_SIDE_INSET` at the sides and the inset by the first and last baselines; a header followed by a quote or a forwarded header has no inset below. The header starts at `BUBBLE_SIDE_INSET` and its icon takes no height. Deleted and error items are drawn by [`ItemTextCard`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/DeletedItemView.kt#L33-L52) (`DeletedItemView`, `MarkedDeletedItemView`, `CIMsgError`) and the private `DecryptionErrorCard` (the decryption error items), each with one switch between the bubble and the rounded card of terminal rows: in bubbles they fill the shape of `clipChatItem` (`Surface` with its default `RectangleShape`, user). That shape has no tail for items without message content ([`shapeStyleWithTail`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/ChatItemView.kt#L1334-L1386): `msgContent` null; user): deleted, moderated, blocked, error, decryption error and invalid JSON items. [`chatItemTailRendered(chatItem, tailVisible, revealed)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/ChatItemView.kt#L1222-L1224) tells whether the tail is drawn, from the shape style of the item as `clipChatItem` computes it; `FramedItemView`, `chatItemOffset` and the sender rows of `ChatItemsList` use it. The file row ends `BUBBLE_TEXT_INSET` under the baseline of its size line; the ink bottom of the file icon is aligned to that baseline ([`fileIconOnBaseline`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/CIFileView.kt#L258-L262): the icon size × `FILE_ICON_INK_INSET`, the space under the ink of `ic_draft_filled`, rounded down).
- The time: [`Modifier.bubbleMeta()`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/FramedItemView.kt#L584-L588) places the baseline of the time `BUBBLE_TEXT_INSET` above the bubble bottom, on the last baseline of the text; ticks without a time where they stand next to a time (`metaBaseline`, shared with `TerminalMetaLayout`). In deleted and error items the time follows the text on its last baseline (`bubbleMetaOnBaseline`, the text aligned by `LastBaseline`), so a wrapped text keeps the time on its last line; in group invitations [`MetaOnLastBaseline(meta, content)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/FramedItemView.kt#L596-L608) places it at the end of the card on its last baseline (the card bottom without a baseline, in intrinsic measurement; user). Message text, an emoji under a quote or header, decryption errors and group invitations end with `metaReserveCopy`; after text it starts with a breaking space (`breakBefore`), so the time alone moves to the next line, except in group invitations, where the word joiner keeps the time with the last word (user); the size line of a file keeps the string of `reserveSpaceForMeta`.
- Gaps between rows: `BUBBLE_CLOSE_GAP` (2sp) between close messages, `BUBBLE_FAR_GAP` (8sp) at a large gap, half above and half below each row. Event rows (`isEvent`: items without a sender, `hasTerminalSender` false, other than the chat banner: event, feature, preference and end-to-end encryption items, also collapsed) form runs (user): `eventRunLargeGap` makes the gap between two events close and the gap between an event and another row large; `ChatItemsList` applies it to the gap above a row (`eventGapAbove`) and to the separation below it (`eventGapBelow`, a large gap with the time), so a message above an event shows its tail and time. The avatar column of an event has no 8dp top padding.

Both layouts: `MarkdownText` draws message text in [`messageTextColor()`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TextItemView.kt#L54), `onSurface` at 95% in dark themes. A report whose blocks have no text ranges (only rules) is drawn as one text: the reason, then the source text of the rules.

---

## 5. Message Types

| CIContent Variant | MsgContent Type | View Composable | Source File |
|---|---|---|---|
| `SndMsgContent` / `RcvMsgContent` | `MCText` | `FramedItemView` -> `TextItemView` or `EmojiItemView` | `TextItemView.kt`, `EmojiItemView.kt` |
| `SndMsgContent` / `RcvMsgContent` | `MCLink` | `FramedItemView` (with link preview) | `FramedItemView.kt` |
| `SndMsgContent` / `RcvMsgContent` | `MCImage` | `CIImageView` (inside `FramedItemView`) | `CIImageView.kt` |
| `SndMsgContent` / `RcvMsgContent` | `MCVideo` | `CIVideoView` (inside `FramedItemView`) | `CIVideoView.kt` |
| `SndMsgContent` / `RcvMsgContent` | `MCVoice` | `CIVoiceView` | `CIVoiceView.kt` |
| `SndMsgContent` / `RcvMsgContent` | `MCFile` | `CIFileView` | `CIFileView.kt` |
| `SndMsgContent` / `RcvMsgContent` | `MCReport` | `FramedItemView` (with report styling) | `FramedItemView.kt` |
| `SndCall` / `RcvCall` | -- | `CICallItemView` | `CICallItemView.kt` |
| `RcvIntegrityError` | -- | `IntegrityErrorItemView`; hidden without developer tools unless marked deleted (section 3) | `IntegrityErrorItemView.kt` |
| `RcvDecryptionError` | -- | `CIRcvDecryptionError` | `CIRcvDecryptionError.kt` |
| `RcvGroupInvitation` / `SndGroupInvitation` | -- | `CIGroupInvitationView` | `CIGroupInvitationView.kt` |
| `RcvDirectEventContent` | -- | `CIEventView` | `CIEventView.kt` |
| `RcvGroupEventContent` / `SndGroupEventContent` | -- | `CIEventView` | `CIEventView.kt` |
| `RcvConnEventContent` / `SndConnEventContent` | -- | `CIEventView` | `CIEventView.kt` |
| `RcvChatFeature` / `SndChatFeature` | -- | `CIChatFeatureView` | `CIChatFeatureView.kt` |
| `RcvChatPreference` / `SndChatPreference` | -- | `CIFeaturePreferenceView` | `CIFeaturePreferenceView.kt` |
| `RcvGroupFeature` / `SndGroupFeature` | -- | `CIChatFeatureView` | `CIChatFeatureView.kt` |
| `SndModerated` / `RcvModerated` / `RcvBlocked` | -- | `MarkedDeletedItemView` | `MarkedDeletedItemView.kt` |
| `SndDirectE2EEInfo` / `RcvDirectE2EEInfo` | -- | `CIEventView` | `CIEventView.kt` |
| `SndGroupE2EEInfo` / `RcvGroupE2EEInfo` | -- | `CIEventView` | `CIEventView.kt` |
| `RcvChatFeatureRejected` / `RcvGroupFeatureRejected` | -- | `CIChatFeatureView` | `CIChatFeatureView.kt` |
| `ChatBanner` | -- | `ChatBannerView` (inline in `ChatItemsList`) | `ChatView.kt` |
| `InvalidJSON` | -- | `CIInvalidJSONView` | `CIInvalidJSONView.kt` |
| `CIMemberCreatedContact` | -- | `CIMemberCreatedContactView` | `CIMemberCreatedContactView.kt` |

### Animated Images

Pictures of chat items are decoded by the core in its sandbox (`chat_image_open_file`, seam `chatImageOpen` in
`platform/Core.kt`): `getLoadedImage(file, maxSize)` returns the first frame within the size of the bubble
(`chatPictureSize`) or within 4320 × 4320 in full screen (`MAX_PICTURE_SIZE`), there within 1024 × 1024 (`PREVIEW_PICTURE_SIZE`)
when the core refuses the picture at full size, or the picture's refusal: a picture refused by the
core or in a format it does not decode is shown as the sender's preview with the mark of a failed file, and a tap shows
that it cannot be shown. The core writes the pixels in sRGB or in Display P3, converting the colours of a picture with
another ICC profile into Display P3 when the picture's gamut is wider than sRGB and into sRGB otherwise, and the bitmaps
of every picture it decodes are tagged with the space it reports: Display P3 when the core reports that profile, sRGB
otherwise
(`OpenedPicture.frame`, the one bitmap that the core writes the frames of an opened picture into). `SimpleAndAnimatedImageView` and `FullScreenImageView` play an animation, a picture with more
than one frame, with `rememberAnimatedImage(picture, hidden)` in `platform/AnimatedImage.kt`, which opens the picture
again once its frames can be seen and returns the frame to draw. The core writes the first frame after the last one, so each further play reads the
frames of the same opened picture. Frames are decoded off the UI thread on two threads of the shared pool, at the
frame clock. At most 5 animations play at once in the app (`MAX_PLAYING_ANIMATIONS`): another one shows its first frame
until a playing one leaves the screen, in the order they wait; an animation opened again after a frame that fails keeps
playing. An animation that cannot be seen, while the desktop window is
minimized or hidden, while the image is behind the privacy blur, or while a full screen modal covers the chat, closes its
opened picture and stops counting as playing, also within the wait after a frame, and plays again from its first frame once it can be seen;
on Android, an animation keeps its opened picture while the app is in the background (`windowShowsPictures`). A frame declared at 10 ms or less is shown for 100 ms and others for at least
20 ms; the wait after a frame is the longer of its duration and its decode time, less the time it waited for the frame
clock. An animation stops on the frame it
reached when a frame is decoded in more than a second or when its frames cost too much to decode (a debt of 2 for a
frame decoded in more than 100 ms, less 1 for any other, up to 4). When a later frame is not decoded, the frames before
it keep playing, each play from the picture opened again, as the core decodes no frame of an opened picture after a
failed one; an animation whose first frame is not decoded stops. An animation that stopped is not opened again until
the cache of decoded pictures is cleared (`stoppedAnimations`). The chat list preview
(`smallView`) stays a still image.

### Pictures in Messages

The pictures that messages contain as base64 are drawn by `rememberBase64ImagePainter` in `platform/Images.kt`:
previews of images, videos and links, quoted pictures, profile pictures and the pictures of chat links. A picture in
the cache of decoded pictures is drawn at once. Any other picture is decoded by the core in its sandbox
(`chat_image_open_data_uri`), in every format that the sandbox decodes, on background threads (`pictureDecoder`); until
it is decoded, the picture's area is blank and has the size of the decoded picture read from its header for a PNG,
JPEG, GIF, WebP, BMP or TIFF within 4320 × 4320 (`base64BitmapSize`, read in Kotlin from the header of the data URI: the
PNG IHDR chunk, the JPEG frame header, the GIF logical screen, the canvas of a WebP's VP8, VP8L or VP8X chunk, the BMP
DIB header, and the image width and length of the first TIFF directory, swapped for an orientation of 5 to 8, as the core rotates a TIFF), and the size of the error picture otherwise; the other parts of
the item, such as file status icons, are drawn meanwhile. The pictures of chat
items are decoded on the same threads, at most 2 at once in a 32-bit Android process and 4 elsewhere
(`pictureDecoderThreads`); a picture that several views load at once is decoded once (`loadPicture`). A picture whose view
leaves the composition before its decoding starts is not decoded. A picture whose header is readable keeps the header's
size until it is decoded: when its decoding fails, the error picture is drawn at that size, and a decoded picture takes
the size of its bitmap, which differs from the header's for a JPEG that the core rotates by its EXIF orientation
(`Base64ImagePainter.intrinsicSize`); the error picture of a picture without a readable header is drawn at its own size. Pictures are decoded within 1024 × 1024
(`PREVIEW_PICTURE_SIZE`). The cache of decoded pictures (`decodedPictures`), keyed by the picture's source and size,
the source of a chat file with the file's length and modification time, so that a file written under the name of a
deleted one is decoded again, also holds the pictures of chat items; it holds up to 1000 entries and 64 MB of bitmap memory and data URIs, and keeps
the core's refusal of a picture that cannot be decoded, but not a failure in the app, such as a bitmap that cannot be
allocated, after which the picture is decoded again. A picture refused by the core in a decode during which the system
slept is decoded again, as the deadline of the core's decode includes the time of the sleep on macOS: at once when the
wake event comes before the refusal, and when the picture is shown again otherwise, as the wake event drops every cached refusal
(`systemAwoke`, called on the desktop app's system wake events where the JDK delivers them, on macOS and Windows). Android clears the cache when the app's UI is hidden or memory is low
(`onTrimMemory` at `TRIM_MEMORY_UI_HIDDEN` or above).

Notifications of contact requests and incoming calls decode the contact's picture with `base64ToBitmap` where they are
created. The Android call service shows the app icon until the picture is decoded on the background threads. The
compose area decodes the user's own pictures on the UI thread (`ComposeImageView`, `ComposeLinkView`).

### Videos

On desktop, the player (`VideoPlayer`) of a video item whose file is not encrypted is created when the video is played;
until then, the item shows the sender's preview (`CIVideoView`). On Android, the player of such an item is created with
its view and reads the file when the video is played.

---

## 6. Context Menu Actions

Context menu actions are built dynamically in `ChatItemView` based on message type, direction, chat type, and feature flags.

| Action | Condition | Effect |
|---|---|---|
| **Reply** | Message content (not event/deleted), not local notes | Sets `ComposeContextItem.QuotedItem` |
| **Edit** | Sent message, editable (`meta.editable`), text/link content | Sets `ComposeContextItem.EditingItem` |
| **Delete for me** | Any deletable item | `apiDeleteChatItems` with `cidmInternal` mode |
| **Delete for everyone** | Sent + within time window, or moderator privilege | `apiDeleteChatItems` with `cidmBroadcast` mode |
| **Moderate** | Group moderator + received message | `apiDeleteMemberChatItems` |
| **Forward** | Message content, not live message | Opens share sheet via `SharedContent.Forward` |
| **Select** | Any selectable item | Enters multi-select mode (`selectedChatItems`) |
| **React** | Message content, reactions enabled | Opens emoji picker; calls `apiChatItemReaction` |
| **Report** | Received group message, reports enabled | Sets `ComposeContextItem.ReportedItem` with reason |
| **Info** | Any message | Opens `ChatItemInfoView` in end modal |
| **Copy** | Text content present | Copies text to clipboard |
| **Save** | Image/video/file with completed download | Saves media to device |
| **Open** | File with completed download | Opens file with system handler |
| **Reveal / Hide** | Part of a merged group; expanded or collapsed | Toggles `revealedItems` state |

---

## 7. ChatInfoView

**Location:** [`ChatInfoView.kt`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatInfoView.kt)

Opened via the `info` callback when the user taps the toolbar title in a direct chat. Displayed in `ModalManager.end`.

Preloads `apiContactInfo` (connection stats, server profile) and `apiGetContactCode` (verification code) before showing the modal.

Key sections: contact profile, local alias, connection stats, shared media, disappearing messages preference, voice/call/file feature toggles, encryption verification, and contact deletion.

Contact deletion ([`deleteContactDialog`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatInfoView.kt#L239)): a contact with `sndReady && active` gets `confirmActiveContactDeletion` (one "Delete" button for `appPrefs.privacyContactDeletion` Notify, "Delete and notify" and "Delete silently" for Ask), then `deleteActiveContactDialog`, which shows [`showKeepConversationDialog`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatInfoView.kt#L339): "Keep conversation" selects `ChatDeleteMode.Entity` or `ChatDeleteMode.Full` with the chosen `notify`. Other contacts get `deleteNotReadyContact`. [`deleteContact`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatInfoView.kt#L414) calls `apiDeleteContact` with the mode and an optional `LinkNotice`, and updates the model by mode: removes the chat (Full) or updates the contact in place and moves its preset filter counts to the new contact state (Entity, Archive); then it shows "Contact deleted!" after Entity while `showDeleteContactNotice` is set, or "Contact archived!" after Archive while `showDeleteConversationNotice` is set, so a notice follows only a deletion the core confirmed. [`archiveContact`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatInfoView.kt#L445) deletes with `ChatDeleteMode.Archive`, which sets `chatDeleted` and keeps the items.

Delete and block ([`deleteAndBanContactDialog`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatInfoView.kt#L447), the "Delete and block" button when `Contact.canDeleteAndBan`): [`deleteAndBanDialog`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatInfoView.kt#L453) shows `showBanDialog` with "Block for" and "Delete and block"; 1 day and 1 week continue to `deleteAndBanKeepConversationDialog` (`showKeepConversationDialog` with `notify` off), Forever to `deleteAndBanForeverDialog` (`showTypedConfirmationDialog` with the "Keep conversation" toggle as its content). The callback receives the `ChatDeleteMode` and the `LinkNotice` of the duration; contacts delete through `deleteContact`, business chats through `deleteGroupChat`.

---

## 8. GroupChatInfoView

**Location:** [`group/GroupChatInfoView.kt`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/group/GroupChatInfoView.kt)

Opened via the `info` callback for group chats. Displayed in `ModalManager.end`.

Preloads group members (`setGroupMembers`) and group link (`apiGetGroupLink`).

Key sections: group profile, group link, member list with roles, group preferences (disappearing messages, direct messages, full deletion, voice, files, SimpleX links, history), member admission, welcome message, reports view, and group deletion/leave.

Group deletion ([`deleteGroupDialog`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/group/GroupChatInfoView.kt#L215), also from the chat list menu): an active owner (`GroupInfo.isOwner` and `membership.memberActive`, as the core keeps the conversation only for an active owner) of a group or channel (`businessChat == null`), or of the business side of a business chat (`GroupInfo.isCustomerChatOwner`, which also requires an active membership), gets `deleteOwnGroupDialog` (the alert text; "Delete" and "Cancel"), then `keepGroupConversationDialog` (`showKeepConversationDialog`, "Keep messages" for a channel, with "**<customer>** will be notified." for a business chat). Others get the deletion alert with Delete. [`deleteGroupChat`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/group/GroupChatInfoView.kt#L279) calls `apiDeleteGroup` with the mode and an optional `LinkNotice`, then updates the group (`ChatDeleteMode.Entity`) or removes the chat, closes it if open and cancels its notifications. The "Delete" button of the group invitation alert (`acceptGroupInvitationAlertDialog` in `ChatListNavLinkView.kt`) deletes through `deleteGroupChat` with `ChatDeleteMode.Full`.

Delete and block for a business chat: the "Delete and block" button shows when [`canDeleteAndBanCustomer`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/group/GroupChatInfoView.kt#L300) holds (the user is the active owner of the business side, `GroupInfo.isCustomerChatOwner`, and the member with `memberId == businessChat.customerId` passes `canBanAndRemove`, which requires a current or pending member below moderator with `LINK_NOTICE_VERSION`). [`deleteAndBanCustomerDialog`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/group/GroupChatInfoView.kt#L303) runs `deleteAndBanDialog` with the business texts and deletes through `deleteGroupChat` with the notice; the core removes the customer with the notice before deleting the chat. From the chat list, [`deleteAndBanCustomer`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/group/GroupChatInfoView.kt#L309) loads the members first, as the chat list has no members; it shows "Error loading members" when they cannot be loaded, and "Can't block" when the check fails.

Blocks (`group/GroupMemberInfoView.kt`, member menu in `GroupChatInfoView.kt`, bulk buttons in `GroupMembersToolbar.kt`): members below moderator get "Hide messages" / "Show messages" for themselves only. Moderators and above get "Block for all" (`banMembersDialog`, for one member or a selection), a dialog with "Block" (`showBanDialog` with `withDuration` off); admins and owners also get "Block and remove" when `GroupMember.canBanAndRemove` (removal allowed, member current or pending, member below moderator, member supports `LINK_NOTICE_VERSION`) holds for every selected member, which opens `removeBannedMembersDialog` with "Block for" (`BanDuration`: 1 day, 1 week, Forever). "Unblock for all" ends a block. Removing a blocked member that supports `LINK_NOTICE_VERSION`, or a selection with a blocked member where all support it, opens `removeBannedMembersDialog`. A selection with members below `LINK_NOTICE_VERSION` shows `PreviousVersionWarning`, a text with an inline warning icon: "N members with the previous version: block only" in "Block members for all?" to admins and owners when several members are selected, and "N members with the previous version: cannot block" in "Remove members?" when a selected member is blocked, also when one member is removed. Choosing moderator or above in the role picker of a blocked member shows "Unblock first" with Cancel and Unblock (`unblockBeforeRoleChangeAlert`) and keeps the role. The remove button of the selection toolbar shows a small clock in the bottom-right corner of the bin while a selected member is blocked and `GroupMember.canBanAndRemove` holds for every selected member (`recheckItems`, `banAndRemoveEnabled`), the same rule as the removal dialog, so selecting a member on a previous version removes the clock at once. Every removal with a block goes through `removeBannedMembers`: Forever asks to type "yes" in "Remove forever?" (`showTypedConfirmationDialog`), then `removeMembers` sends the `LinkNotice`. The member list shows "blocked" and "hidden" labels.

---

## 9. Source Files

### `views/chat/`

| File | Description |
|---|---|
| `ChatView.kt` | Main chat view, ChatLayout, ChatItemsList, ChatInfoToolbar |
| `ChatInfoView.kt` | Contact info modal |
| `ChatItemInfoView.kt` | Individual message delivery/read info; below a file's expiry, for a user without a badge, a button opening the badges view |
| `ChatItemsLoader.kt` | Pagination and message loading logic |
| `ChatItemsMerger.kt` | MergedItems grouping of consecutive events; nearest shown neighbours of each item; hidden integrity errors |
| `CommandsMenuView.kt` | Bot `/command` menu popup |
| `ComposeContextContactRequestActionsView.kt` | Contact request action buttons in compose area |
| `ComposeContextGroupDirectInvitationActionsView.kt` | Group direct invitation compose actions |
| `ComposeContextPendingMemberActionsView.kt` | Pending member compose actions |
| `ComposeContextProfilePickerView.kt` | Profile picker in compose context |
| `ComposeFileView.kt` | File attachment preview in compose |
| `ComposeImageView.kt` | Image/video attachment preview in compose |
| `ComposeView.kt` | Main compose area (ComposeState, send logic) |
| `ComposeVoiceView.kt` | Voice recording preview in compose |
| `ContactPreferences.kt` | Per-contact feature preferences |
| `ContextItemView.kt` | Reply/edit/forward context indicator |
| `ScanCodeView.kt` | QR code scanner |
| `SelectableChatItemToolbars.kt` | Multi-select toolbar (delete, forward, moderate) |
| `SendMsgView.kt` | Text input field, send button, voice record button |
| `VerifyCodeView.kt` | Contact/member encryption verification |

### `views/chat/item/`

| File | Description |
|---|---|
| `ChatItemView.kt` | Message type routing, context menu, reactions |
| `CIBrokenComposableView.kt` | Fallback for rendering errors |
| `CICallItemView.kt` | Call event display (incoming/outgoing/missed) |
| `CIChatFeatureView.kt` | Chat feature change event |
| `CIEventView.kt` | Generic event display (group/direct/connection) |
| `CIFeaturePreferenceView.kt` | Feature preference change event |
| `CIFileView.kt` | File message (download/upload progress) |
| `CIGroupInvitationView.kt` | Group invitation card |
| `CIImageView.kt` | Image message (thumbnail + fullscreen) |
| `CIInvalidJSONView.kt` | Invalid JSON fallback display |
| `CIMemberCreatedContactView.kt` | Member-created contact event |
| `CIMetaView.kt` | Message metadata (time, status indicators) |
| `CIRcvDecryptionError.kt` | Decryption error display |
| `CIVideoView.kt` | Video message (thumbnail + player) |
| `CIVoiceView.kt` | Voice message (waveform + player) |
| `DeletedItemView.kt` | Deleted message placeholder; `ItemTextCard`, the card of deleted and error items |
| `EmojiItemView.kt` | Large emoji-only message |
| `FramedItemView.kt` | Message bubble frame (quoted item, text, media) |
| `ImageFullScreenView.kt` | Fullscreen image gallery |
| `MarkdownFileView.kt` | Markdown file viewer, formatted or as text |
| `IntegrityErrorItemView.kt` | Message integrity error |
| `MarkedDeletedItemView.kt` | Marked-as-deleted / moderated message |
| `TerminalItemView.kt` | Terminal layout: `LocalChatLayout`, sender row rule, `TerminalChatItemRow`, `ItemWithMeta` |
| `TextItemView.kt` | Plain text message with markdown; blocks of `markdownBlocks` drawn as a column of views by `MarkdownBlocks` (`MarkdownBlocks.kt`) |

### `views/chat/group/`

| File | Description |
|---|---|
| `AddGroupMembersView.kt` | Add members to group |
| `GroupChatInfoView.kt` | Group info and management |
| `GroupLinkView.kt` | Group link display and management |
| `GroupMemberInfoView.kt` | Individual member info; `MemberProfileImage`, the member's avatar: its image, otherwise the placeholder of its peer type (`peerTypeIcon`: person, agent or cube) |
| `GroupMembersToolbar.kt` | Members toolbar in group info |
| `GroupMentions.kt` | @mention autocomplete |
| `GroupPreferences.kt` | Group feature preferences |
| `GroupProfileView.kt` | Group profile editor |
| `GroupReportsView.kt` | Group reports list view |
| `MemberAdmission.kt` | Member admission settings |
| `MemberSupportChatView.kt` | Member support chat (scoped context) |
| `MemberSupportView.kt` | Support chat list for moderators |
| `WelcomeMessageView.kt` | Group welcome message editor |
| `ChannelRelaysView.kt` | Channel relay list. Owner-only Add relay entry opens `AddGroupRelayView` with `existingRelayIds = groupRelays.mapNotNull { it.userChatRelay.chatRelayId }.toSet()` — every relay currently in `groupRelays` is excluded regardless of `relayStatus`, mirroring the backend `APIAddGroupRelays` gate. Long-press menu offers Remove relay for relays that can be removed. |
| `AddGroupRelayView.kt` | Sheet to pick relays to add to a channel |

### Relay Rejection Surface

When a relay operator runs `/leave #channel`, the relay sends `x.grp.relay.reject` over the owner-relay direct contact channel. Owner-side handling: the corresponding `GroupRelay.relayStatus` transitions `RSInvited → RSRejected`; the relay's `GroupMember.memberStatus` is set to `MemLeft` so the owner UI renders the rejected relay identically to one that explicitly ran `/leave` (`MemRejected` is reserved for the knocking-admission flow). In `GroupMemberInfoView`, an additional "Status: rejected by relay operator" `InfoRow` appears when `groupRelay?.relayStatus == RelayStatus.RsRejected`. The status is final on the owner side — clearable only by the relay operator running `/group allow #<channel>`, which has no owner-facing event.

The `RelayStatusIndicator` composable in `AddChannelView.kt` renders `RsRejected` with a red dot and "rejected" text, matching the `connFailed`/`removed` rendering.

---

<a id="TerminalLayout"></a>

## 10. Terminal Layout

**Location:** [`item/TerminalItemView.kt`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt)

Rendering of a chat whose [`ChatInfo.activeChatLayout`](../state.md) is `ChatLayoutMode.Terminal`: full-width start-aligned rows, the sender name once per group of messages, avatars in groups only, messages without bubbles (item-level changes: section 4). Android and desktop; iOS: apps/ios/spec/client/chat-view.md, section 9.

### Activation

| Step | Location |
|---|---|
| `terminal = chatInfo.activeChatLayout(user) == ChatLayoutMode.Terminal` | [`ChatView`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatView.kt#L268) |
| `LocalChatLayout provides layout` (`chatInfo.activeChatLayout(user)`) and `LocalBubbleLayout provides (layout != ChatLayoutMode.Terminal)`, next to `LocalAppBarHandler` and `LocalSelectionManager` | [`ChatView`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatView.kt#L269-L274) |
| `drawWallpaperImage = false` of `chatViewBackgroundModifier` | [`ChatLayout` composable](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatView.kt#L1022) |

[`LocalChatLayout`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L60) is `ChatLayoutMode.Classic` outside `ChatView` and the theme screens (below); chat item info keeps the classic look. The value applies to every `ChatView` of the chat: main view, member support chats and reports.

Colours: the app, user and chat themes apply as in the classic layout. Wallpaper: `chatViewBackgroundModifier` fills the chat with the background colour of the wallpaper (preset or custom) and omits the image.

### Functions

| Function | Purpose |
|---|---|
| [`chatTextStyle(fontSize, color)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L82-L89) | Terminal rows and bubbles (`usesChatTypography()`): line height and line height style of a text (section 4); outside chats: `TextStyle.Default`, so that merging it changes nothing |
| [`terminalItemShowsSender(item, older)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L119-L120) | Whether a row shows the sender row (sender rule below). `older`: the nearest shown older item (section 3) |
| [`sameSender(item, older)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L122-L130) | Private; same sender for grouping |
| [`terminalRowGap(item, older, separated, largeGap, hasSenderRow)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L138-L139) | The gap above a row (section 4, item gaps): `TERMINAL_PARAGRAPH_GAP` or 0. Used by `ChatItemsList` and the theme preview |
| [`terminalTextTop(item)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L141-L145) | The top padding of `CIMarkdownText` (section 4) |
| [`terminalCardTop(item)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L147-L148) | `TERMINAL_PARAGRAPH_GAP` above the first card of the content (an image, video, link preview, chat link card, file, voice message or large emoji) when a header or the quote is above it, otherwise 0 |
| [`terminalQuoteTop(item)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L150-L151) | `TERMINAL_PARAGRAPH_GAP` above the quote below a report or deletion header, otherwise 0 |
| [`terminalReactionsGap(item)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L153-L154) | `gapBelowCard` of `ItemWithMeta` for `FramedItemView`, `EmojiItemView` and `CIVoiceView`: `TERMINAL_PARAGRAPH_GAP` when the item has reactions, otherwise 0 |
| [`terminalShowsStatus(status, showTimestamp)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L156-L161) | Whether a terminal row draws the status: with the time only for `SndNew`, `RcvNew`, `RcvRead`, a complete `SndSent` and a complete `SndRcvd` with an ok receipt; always for other statuses (section 4, time and status) |
| [`ChatItem.isOneLine(layout)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L163-L164) | The one-line test of the row gap (section 4, item gaps) |
| [`ChatItem.hasQuoteOrHeader(layout)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/ChatItemView.kt#L836-L837) | A quote, a forwarded header, a deletion or a report above the content; in bubbles also the live header. Used by `ChatItemView`, with the live state, to choose `EmojiItemView` or `CIVoiceView`, and with `ChatLayoutMode.Terminal` by the gaps above cards and text in terminal rows |
| [`CIContent.hasTerminalSender`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L187-L194) | Also used by the event runs of bubbles (`isEvent` in `ChatView`: false and not the chat banner). True for sent messages, sent deleted and moderated items, sent calls and group invitations, and received content with `showMemberName` (messages, deleted, moderated and blocked items, calls, errors, group invitations, invalid JSON); false for events, feature and preference changes, E2EE info and the chat banner |
| [`TerminalRowInteractionSource`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L196-L210) | Interaction source of the row and its item: press interactions are emitted at the position where the pointer went down in the row, so the ripple starts there |
| [`Modifier.terminalRowIndication(source)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L212-L223) | Records the pointer-down position; hover and press indication of the whole row |
| [`Modifier.terminalStartOffset(offset)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L225-L230) | Shifts the row by the selection offset and narrows it by the same amount |
| [`Modifier.messageLastLine()`, `Modifier.messageCard()`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L237-L245) | `messageLastLine()` sets the private alignment lines `LastLineLeft` and `LastLineRight` to the left and right edges of the element: emoji, and the last code block, table or rule of a message without a meta line. `messageCard()` sets the private alignment lines `CardTop` and `CardBottom` to the top and bottom edges of a card (section 4, cards) |
| [`Modifier.inlineIcon()`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L247-L256) | Terminal: lays the element out with no height, centred on its position, so that a row with `Alignment.CenterVertically` takes the height of its text and centres the element on it: icons of feature and preference items and of message headers. Also in bubbles; outside chats: the modifier unchanged |
| [`ItemWithMeta(meta, overlayMeta, metaReserved, endButton, gapBelowCard, content)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L258-L272) | Classic: `content` with the meta passed as `inlineMeta`. Terminal: `content` without meta, and the meta in a box with 12dp end padding at the end of the available width, the row (private [`TerminalMetaLayout`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L274-L314)). `endButton`, in a box with the same end padding, is placed at the end of the row, centred vertically between the content top and the top of the time box (the whole content when the time is over media); the content is measured in the width less the wider of this box and, without `metaReserved`, the time box. The meta is measured first. Without `metaReserved` and `overlayMeta`, the content is measured in the width less the width of the box, so that it does not reach under the time. `metaReserved` is true for content with its own reserve of the space or a reported last line: text with the transparent copy (`metaReserved` of `FramedItemView`), files, emoji and event items. The first baseline of the box (the baseline of the time; without a time, the baseline of a 12sp time centred in the box) is placed on the last baseline of the content. When the content reports its last line and the line and the box together are wider than the row, the box is placed `TERMINAL_META_GAP` (6sp) under the content and the bottom of the row moves down by that gap and the height of the box. When the content reports a card at its bottom (`CardBottom` at the content height), `gapBelowCard` is added below the content (section 4, cards). Content without a baseline (a message of a rule only, a failed call), and captionless media with `overlayMeta`: the box ends `TERMINAL_META_GAP` above the content bottom; when the content and the box together are wider than the row, the `overlayMeta` box is placed at the bottom end of the content instead, `TERMINAL_META_GAP` above its bottom. Either box is placed at the top of the content at most, and the row is at least as tall as the box. When the rule leaves room for the time beside it, the time stays on the baseline of the last text line above it (D24); otherwise it is placed under the rule. |
| [`ChatItemSender`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L319) | Name, badge, role label, `own`, avatar |
| [`chatItemSender(chatInfo, cItem, range, reversedChatItems, showMemberInfo, showChatInfo)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L321-L371) | Sender of a row (table below) |
| [`SenderNameAndRole(sender, modifier)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L376-L400) | Private; name and badge (the `body1` size, semibold; primary for own items, `secondary` otherwise; user) and role label (the same size, medium, `secondary`) |
| [`terminalGutter(chatInfo)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L406-L408) | The start of the message column: in groups `TERMINAL_MEMBER_IMAGE_SIZE` (27dp, scaled by `fontSizeSqrtMultiplier`) plus `TERMINAL_AVATAR_GAP` less `TERMINAL_AVATAR_OVERSHOOT`, 35dp, so that the text starts at 47dp; 0 in other chats |
| [`TerminalChatItemRow(sender, gutter, topGap, modifier, content)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L410-L452) | Row layout below; constants `TERMINAL_MEMBER_IMAGE_SIZE`, `TERMINAL_AVATAR_OVERSHOOT` and `TERMINAL_AVATAR_GAP` ([L402-L404](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TerminalItemView.kt#L402-L404)) |

In `ChatView.kt`, shared with the classic date separator:

| Function | Purpose |
|---|---|
| [`terminalRowsSeparated(olderRow)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatView.kt#L3835-L3839) | A date separator or the chat banner between a row and the older row: the newest item of the older row is the banner, or the separation of the older row ([`rowItemSeparation(row, terminal)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatView.kt#L3830-L3833)) has a date. False without an older row. The older row is the row of the nearest shown older item ([`MergedItems.olderShownRow(row)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatItemsMerger.kt#L112-L115)) |
| `rowItemSeparation(row, terminal)` | Private; the separation of a row, also used by `ChatItemsList` for the date separator it draws: `getItemSeparation` of the newest item of the row and the nearest shown newer item (the oldest item of the newer shown row) when the row is revealed (`MergedItem.revealed`: a single item or a revealed group row), without the newer item otherwise (user, D32). In bubbles `ChatItemsList` applies the event run gap to it (section 4, Bubbles) |
| [`getItemSeparation(chatItem, prevItem, terminal)`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatView.kt#L3807-L3825) | Private; the time, the large gap and the date between an item and the newer item `prevItem`. The time is hidden when the newer item has the same sender, is less than 60 seconds newer and shows the same minute; in terminal rows it stays shown when the newer item has deleted, moderated or blocked content (`isDeletedContent`) or is marked deleted (`meta.itemDeleted`), although its card shows its own time (user). Bubbles keep this grouping: a bubble before a deleted item in the same minute shows no time |

### Row Layout

```
sender row         the name line topGap (terminalRowGap) below the row top, as on master (user: "no changes in text layout");
                   the avatar centred on it, reaching into the gap above when it is taller than the name line; the row
                   is as tall as the lower of the item bottom and the avatar bottom
  avatar           TERMINAL_MEMBER_IMAGE_SIZE × fontSizeSqrtMultiplier, drawn to the edge of its box; sender rows of groups only;
                   at CHAT_ITEM_TEXT_PADDING − TERMINAL_AVATAR_OVERSHOOT (10dp), 2dp into the screen padding, as round
                   glyphs pass flat ones (user)
  name             name and badge (body1 size, semibold; primary for own messages, secondary otherwise), role label (the
                   same size); start padding CHAT_ITEM_TEXT_PADDING; text style chatTextStyle(body1 size); at the
                   message column, terminalGutter(chatInfo), so in groups it starts TERMINAL_AVATAR_GAP (10dp) after the
                   avatar, at 47dp; in the width less the column
one padding        12dp (user, I26): screen edge to the text in chats without avatars, time to the screen edge
item               ChatItemView in the message column: at terminalGutter(chatInfo) in the width less it, so that its 12dp
                   text edge is at 47dp in groups and at 12dp in other chats, for every row, with or without a sender row;
                   at the bottom of the name line, TERMINAL_PARAGRAPH_GAP lower when the item reports a card at its top
                   (CardTop at 0); at topGap in a row without a sender row; media take the column's width (FlatMediaWidth)
row height         the lower of the item's bottom and the avatar's bottom
```

`ChatItemsList` passes [`showAvatar`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatView.kt#L2468) = `terminalItemShowsSender(item, merged.oldest().nextItem)`, the nearest shown older item, and the row gets `chatItemSender(...)` when it is true, `null` otherwise; the [gap above the row](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatView.kt#L2469-L2474), with `terminalRowsSeparated` of the row of that item (`MergedItems.olderShownRow`), is passed to `ChatViewListItem` as `terminalGap`.

### Sender Rule

`terminalItemShowsSender`: a row shows the sender row when the item has a sender (`hasTerminalSender`) and one of these holds:

- it is the oldest loaded item, hidden items not counted;
- the older item has no sender (an event);
- `sameSender` is false;
- the item is `TERMINAL_NAME_REPEAT_SECONDS` (450, 7.5 minutes; user) or more after the older item, by the shown times (`itemTs`; the 60-second gap compares `createdAt`).

A date change does not repeat the sender row.

`sameSender`: when either item is posted as the channel (`ChannelRcv`, or `GroupSnd` with `meta.showGroupAsSender`), both must be; two `GroupRcv` items need the same `memberId`; other items need the same direction class.

### Sender Resolution

| Direction | Name and badge | Role label | Avatar | Avatar click | Own colour |
|---|---|---|---|---|---|
| `ChannelRcv`, `GroupSnd` with `showGroupAsSender` | Channel name | "channel" (`channel_role_label`) | `ProfileImage` of the group, `toEdge` | `showChatInfo` | For `GroupSnd` |
| `DirectRcv` | Contact display name and badge | None | None | None | No |
| `GroupRcv` | `memberNames` of the merged members; badge for one member | Member role when above `Member`, for one member | `MemberImage`, `toEdge` | `showMemberInfo` | No |
| `GroupSnd` | `groupInfo.membership` display name and badge | Membership role when above `Member` | `MemberImage(membership)`, `toEdge` | None | Yes |
| Other, incognito chat | "Incognito" | None | None | None | Yes |
| Other (`DirectSnd`, `LocalSnd`, `LocalRcv`) | Current user display name and badge | None | None | None | Yes |

The sender row has no time; the time of every item is placed by `ItemWithMeta`.

### Row Background

| State | Background |
|---|---|
| Selected (selection mode) | `primary` at 10% |
| Highlighted (`highlightedItems` contains the item, e.g. after jumping to a quoted message) | `primary` at 14% |
| Otherwise | Transparent |

Hover and press are drawn by `terminalRowIndication` over the whole row.

### Go-to Button

[`GoToItemButton`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/ChatItemView.kt#L290) is activated by the row hover (`parentActivated`; the row interaction source is passed as `bubbleInteractionSource`).

- Search results: the search icon is drawn by `ChatItemView` after the item, as for classic received items: at the end of the row, centred on the item; every row of the results is narrowed by the button and its 13dp start padding, so their times stay aligned.
- Forwarded items drawn by `FramedItemView`: the arrow is passed as `endButton` and placed by `ItemWithMeta` at the end of the row, centred on the item above the line with the time (the forwarded header line for a one-line message); the text is narrowed by the arrow, and the time keeps its place.
- Forwarded items shown as marked deleted (`markedDeleted`, no header line): the arrow after the item, as in search results.

### Selection and Swipe

The selection checkbox (8dp start padding) and the full-row selection click overlay are shared with the classic layout. The row is moved by `Modifier.terminalStartOffset` for sent and received items alike. Swipe to reply uses the `swipeableModifier` of the classic layout on the whole row (Android; off in selection mode).

### Theme Screens

`LocalChatLayout` is provided to the theme screens of a chat or profile:

| Screen | Value |
|---|---|
| Chat theme ([`ChatWallpaperEditorModal`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatInfoView.kt#L1291)) | `activeChatLayout` of the chat |
| Appearance › Themes, preset selector ([`ThemesSection`](../../common/src/commonMain/kotlin/chat/simplex/common/views/usersettings/Appearance.kt#L581)) | `profileChatLayout` of the current user, or of none for the app theme destination |
| Customize theme, profile theme, colour editors | the same, through `profileChatLayout` and the `layout` parameter of `editColor` |

With `ChatLayoutMode.Terminal`:

- the preview draws two terminal rows ("alice", then "bob" in the own colour) without gutter, the gap between them by `terminalRowGap`, as in the chat; [`PreviewInEitherLayout`](../../common/src/commonMain/kotlin/chat/simplex/common/views/usersettings/Appearance.kt#L337) measures both layouts and shows the active one centred in the larger height, so a layout switch keeps the preview height;
- the preview and the preset tiles show the wallpaper colour without the image;
- the custom image tile, the image scale, the scale slider and the wallpaper accent row are hidden.

Layout controls:

| Control | Values | Stored in |
|---|---|---|
| Chat theme screen, first section ([`ChatLayoutSection`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatInfoView.kt#L1316)) | the chat default, "(chat)" when the chat layout is the default, otherwise "(default)"; the other layout | chat theme record, by [`setChatLayout`](../../common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatInfoView.kt#L1385) and `apiSetChatUIThemes` |
| Appearance › Themes, app theme destination ([`ChatLayoutRow`](../../common/src/commonMain/kotlin/chat/simplex/common/views/usersettings/Appearance.kt#L947)) | Classic, Terminal; the selection is `profileChatLayout(null)` | `appPrefs.chatLayout` |
| Appearance › Themes, profile destination | `profileChatLayout(null)` "(default)"; the other layout | profile theme record, by `saveThemeToDatabase` and `apiSetUserUIThemes` |
