# SimpleX Chat iOS -- Chat View Module

> Technical specification for the message rendering, chat item types, and context menu actions in the conversation view.
>
> Related specs: [Compose Module](compose.md) | [State Management](../state.md) | [API Reference](../api.md) | [README](../README.md)
> Related product: [Chat View](../../product/views/chat.md)

**Source:** [`ChatView.swift`](../../Shared/Views/Chat/ChatView.swift) | [`ChatInfoView.swift`](../../Shared/Views/Chat/ChatInfoView.swift) | [`GroupChatInfoView.swift`](../../Shared/Views/Chat/Group/GroupChatInfoView.swift) | [`ChannelMembersView.swift`](../../Shared/Views/Chat/Group/ChannelMembersView.swift) | [`ChannelRelaysView.swift`](../../Shared/Views/Chat/Group/ChannelRelaysView.swift)

---

## Table of Contents

1. [Overview](#1-overview)
2. [ChatView](#2-chatview)
3. [ChatItemView -- Message Routing](#3-chatitemview)
4. [Message Renderers](#4-message-renderers)
5. [Media Views](#5-media-views)
6. [Metadata & Info](#6-metadata--info)
7. [Context Menu Actions](#7-context-menu-actions)
8. [Selection Mode](#8-selection-mode)
9. [Terminal Layout](#9-terminal-layout)

---

## 1. Overview

The chat view module renders individual conversations. It consists of:

- **ChatView** -- The main conversation screen with message list, compose bar, and navigation
- **ChatItemView** -- Router that dispatches each chat item to the appropriate renderer
- **Specialized renderers** -- FramedItemView (standard messages), EmojiItemView (emoji-only), CICallItemView (calls), event views, etc.
- **Media views** -- CIImageView, CIVideoView, CIVoiceView, CIFileView for attachments

```
ChatView
├── Message List (ScrollView / LazyVStack)
│   ├── ChatItemView (per message)
│   │   ├── FramedItemView (text/media bubbles)
│   │   │   ├── MsgContentView (text with markdown)
│   │   │   ├── CIImageView / CIVideoView / CIVoiceView
│   │   │   └── CIMetaView (timestamp, status)
│   │   ├── EmojiItemView (emoji-only messages)
│   │   ├── CICallItemView (call events)
│   │   ├── CIEventView (system events)
│   │   ├── CIGroupInvitationView (group invitations)
│   │   ├── DeletedItemView / MarkedDeletedItemView
│   │   └── CIInvalidJSONView (decode errors)
│   └── ... (more items)
├── ComposeView (message input)
└── Navigation bar (contact/group info)
```

---

## [2. ChatView](../../Shared/Views/Chat/ChatView.swift#L18-L3210)

**File**: [`Shared/Views/Chat/ChatView.swift`](../../Shared/Views/Chat/ChatView.swift)

The main conversation view. Key responsibilities:

### State
- Uses `ItemsModel.shared.reversedChatItems` for the primary message list
- `ChatModel.shared.chatId` identifies the active conversation
- Manages compose state, scroll position, keyboard visibility
- Tracks selection mode for multi-message actions

### Message List
- Renders messages in a `ScrollViewReader` with `LazyVStack`
- Items are in reverse chronological order (newest at bottom)
- Supports infinite scroll: preloads older messages when scrolling up via `ItemsModel.preloadState`
- Handles pagination splits (`chatState.splits`) for non-contiguous loaded ranges

### Navigation Bar
- Title: contact name / group name with connection status indicator
- Trailing button: navigates to [`ChatInfoView`](../../Shared/Views/Chat/ChatInfoView.swift#L93) (direct) or [`GroupChatInfoView`](../../Shared/Views/Chat/Group/GroupChatInfoView.swift#L16) (group)
- Search button: toggles in-chat message search

### Scroll Behavior
[`updateItemsKeepingPosition`](../../Shared/Views/Chat/ChatView.swift#L3495) applies each change of the items:
- At the bottom (the newest message is laid out, `firstVisibleItemIndex == 0` before the change), the list follows new messages, messages moved down and the growth of the newest message
- Otherwise the top message on the screen stays in place ([`anchorOnTopVisibleItem`](../../Shared/Views/Chat/EndlessScrollView.swift#L302)): a change of a message moves only the messages below it; a removed or moved top message gives its upper edge to the next message, and a top message that shrinks above the screen gives the top of the screen to the next message ([`adaptItems`](../../Shared/Views/Chat/EndlessScrollView.swift#L322))
- A new sent message scrolls the list by 34 pt when it is not at the bottom
- During a scroll to an item, changes are applied without keeping the top message
- A grouped message revealed or collapsed is applied with `updateItems`, and the lowest message on the screen stays in place; Android and desktop keep the top message when the list is not at the bottom
- "Scroll to bottom" floating button when scrolled up
- `openAroundItemId` support: scrolls to a specific message (e.g., from search or notification)

### Key Functions

| Function | Line | Description |
|----------|------|-------------|
| [`body`](../../Shared/Views/Chat/ChatView.swift#L75) | L75 | Main view body |
| [`initChatView()`](../../Shared/Views/Chat/ChatView.swift#L660) | L660 | Initializes chat view state on appear |
| [`chatItemsList()`](../../Shared/Views/Chat/ChatView.swift#L817) | L817 | Builds the scrollable message list |
| [`scrollToItem(_:)`](../../Shared/Views/Chat/ChatView.swift#L731) | L731 | Scrolls to a specific message by ID |
| [`searchToolbar()`](../../Shared/Views/Chat/ChatView.swift#L765) | L765 | In-chat search toolbar UI |
| [`searchTextChanged(_:)`](../../Shared/Views/Chat/ChatView.swift#L1095) | L1095 | Handles search query changes |
| [`loadChatItems(_:_:)`](../../Shared/Views/Chat/ChatView.swift#L1531) | L1531 | Loads chat items with pagination |
| [`filtered(_:)`](../../Shared/Views/Chat/ChatView.swift#L803) | L803 | Filters items by content type |
| [`callButton(_:_:imageName:)`](../../Shared/Views/Chat/ChatView.swift#L1273) | L1273 | Audio/video call toolbar button |
| [`searchButton()`](../../Shared/Views/Chat/ChatView.swift#L1293) | L1293 | Search toggle toolbar button |
| [`addMembersButton()`](../../Shared/Views/Chat/ChatView.swift#L1361) | L1361 | Group add-members toolbar button |
| [`forwardSelectedMessages()`](../../Shared/Views/Chat/ChatView.swift#L1420) | L1420 | Forwards batch-selected messages |
| [`deletedSelectedMessages()`](../../Shared/Views/Chat/ChatView.swift#L1411) | L1411 | Deletes batch-selected messages |
| [`onChatItemsUpdated()`](../../Shared/Views/Chat/ChatView.swift#L1572) | L1572 | Reacts to chat items model changes |
| [`contentFilterMenu(withLabel:)`](../../Shared/Views/Chat/ChatView.swift#L1301) | L1301 | Content filter dropdown menu |

### Supporting Types

| Type | Line | Description |
|------|------|-------------|
| [`ChatItemWithMenu`](../../Shared/Views/Chat/ChatView.swift#L1600) | L1600 | Wraps each chat item with context menu |
| [`FloatingButtonModel`](../../Shared/Views/Chat/ChatView.swift#L2787) | L2787 | Manages scroll-to-bottom button state |
| [`ReactionContextMenu`](../../Shared/Views/Chat/ChatView.swift#L2974) | L2974 | Reaction picker context menu |
| [`ContactReactionMenu`](../../Shared/Views/Chat/ChatView.swift#L3317) | L3317 | Reaction context menu of a direct chat, with the avatars decoded off the main thread |
| [`ToggleNtfsButton`](../../Shared/Views/Chat/ChatView.swift#L3072) | L3072 | Mute/unmute notifications button |
| [`ContentFilter`](../../Shared/Views/Chat/ChatView.swift#L3124) | L3124 | Enum for message content filter types |
| [`deleteMessages()`](../../Shared/Views/Chat/ChatView.swift#L2870) | L2870 | Deletes messages with confirmation |
| [`archiveReports()`](../../Shared/Views/Chat/ChatView.swift#L2917) | L2917 | Archives report messages |

---

## [3. ChatItemView](../../Shared/Views/Chat/ChatItemView.swift#L42)

**File**: [`Shared/Views/Chat/ChatItemView.swift`](../../Shared/Views/Chat/ChatItemView.swift)

Routes each `ChatItem` to the appropriate renderer based on its `CIContent` type:

### Content Types (CIContent enum)

| Content Type | Renderer | Line | Description |
|-------------|----------|------|-------------|
| `sndMsgContent` / `rcvMsgContent` | [`FramedItemView`](../../Shared/Views/Chat/ChatItem/FramedItemView.swift#L14) | L14 | Standard sent/received text+media message |
| `sndDeleted` / `rcvDeleted` | [`DeletedItemView`](../../Shared/Views/Chat/ChatItem/DeletedItemView.swift#L14) | L14 | Locally deleted message placeholder |
| `sndCall` / `rcvCall` | [`CICallItemView`](../../Shared/Views/Chat/ChatItem/CICallItemView.swift#L13) | L13 | Call event (missed, ended, duration) |
| `rcvIntegrityError` | [`IntegrityErrorItemView`](../../Shared/Views/Chat/ChatItem/IntegrityErrorItemView.swift#L14) | L14 | Message integrity error |
| `rcvDecryptionError` | [`CIRcvDecryptionError`](../../Shared/Views/Chat/ChatItem/CIRcvDecryptionError.swift#L16) | L16 | Decryption failure |
| `sndGroupInvitation` / `rcvGroupInvitation` | [`CIGroupInvitationView`](../../Shared/Views/Chat/ChatItem/CIGroupInvitationView.swift#L14) | L14 | Group invite |
| `sndGroupEvent` / `rcvGroupEvent` | [`CIEventView`](../../Shared/Views/Chat/ChatItem/CIEventView.swift#L14) | L14 | Group system event |
| `rcvConnEvent` / `sndConnEvent` | [`CIEventView`](../../Shared/Views/Chat/ChatItem/CIEventView.swift#L14) | L14 | Connection event |
| `rcvChatFeature` / `sndChatFeature` | [`CIChatFeatureView`](../../Shared/Views/Chat/ChatItem/CIChatFeatureView.swift#L14) | L14 | Feature toggle event |
| `rcvChatPreference` / `sndChatPreference` | [`CIFeaturePreferenceView`](../../Shared/Views/Chat/ChatItem/CIFeaturePreferenceView.swift#L14) | L14 | Preference change |
| `invalidJSON` | [`CIInvalidJSONView`](../../Shared/Views/Chat/ChatItem/CIInvalidJSONView.swift#L14) | L14 | Failed to decode |

### Bubble Direction
- Sent messages: aligned right, sender-colored bubble
- Received messages: aligned left, receiver-colored bubble
- Events/system messages: centered, no bubble

### Appearance Dependencies
Each [`ChatItemWithMenu`](../../Shared/Views/Chat/ChatView.swift#L1600) may depend on the previous and next items for visual decisions:
- Whether to show the sender name (group messages, different sender than previous)
- Whether to show the tail on the bubble (last consecutive message from same sender)
- Date separator between messages on different days
- Whether to show the time (`getItemSeparation`): hidden when the newer item has the same sender, is at most 60 seconds newer and shows the same minute; in Flat rows also shown when the newer item is deleted or marked deleted, whose card shows its own time

The previous and next items (`ListItem.prevItem`, `nextItem`) are the nearest shown items: `MergedItems.create` skips hidden items, integrity errors that are not marked deleted while developer tools are off (`ChatItem.isHidden(developerTools:)`). Grouping by `mergeCategory` and the revealed flags of the hash use the adjacent items. A hidden row draws only the date separator at the top of the oldest loaded row, with the date of the nearest shown newer item. `ChatView` creates `MergedItems` again when developer tools are turned on or off.

`ChatItemDummyModel.shared.sendUpdate()` forces a re-render of all items when global appearance changes.

### Channel Message Rendering (`.channelRcv`)

Channel messages (`CIDirection.channelRcv`) are rendered with the group avatar and group name as sender, with "channel" as the role label. This mirrors the `.groupRcv` path's `showGroupAsSender` visual but uses a dedicated code branch in [`chatItemListView()`](../../Shared/Views/Chat/ChatView.swift#L1846).

Key differences from `.groupRcv`:
- No `prevMember`/`memCount` logic — channels have no per-member identity
- Always shows group avatar (via `ProfileImage` with `groupInfo.image` / `groupInfo.chatIconName`)
- Tapping avatar opens `showChatInfoSheet` (not member info)
- [`shouldShowAvatar()`](../../Shared/Views/Chat/ChatView.swift#L1670) treats consecutive `.channelRcv` items as same sender
- [`getItemSeparation()`](../../Shared/Views/Chat/ChatView.swift#L1649) treats consecutive `.channelRcv` items as `sameMemberAndDirection`
- [`showMemberImage()`](../../Shared/Views/Chat/ChatView.swift#L2116) returns `true` when previous item is `.channelRcv` (different sender type)
- [`memberToModerate()`](../../SimpleXChat/ChatTypes.swift#L3297) returns `nil` for `.channelRcv` (no per-member moderation)

---

## 4. Message Renderers

### [FramedItemView](../../Shared/Views/Chat/ChatItem/FramedItemView.swift#L14)

**File**: [`Shared/Views/Chat/ChatItem/FramedItemView.swift`](../../Shared/Views/Chat/ChatItem/FramedItemView.swift)

The standard message bubble. Renders:
- Quote/reply preview (if replying to another message)
- Forwarded indicator
- Sender name (in groups)
- Message content (`MsgContentView` with markdown)
- Attached media (image, video, voice, file, link preview)
- Reaction summary bar
- Metadata line (`CIMetaView`)

### [EmojiItemView](../../Shared/Views/Chat/ChatItem/EmojiItemView.swift#L14)

**File**: [`Shared/Views/Chat/ChatItem/EmojiItemView.swift`](../../Shared/Views/Chat/ChatItem/EmojiItemView.swift)

Renders emoji-only messages (messages containing only emoji characters) in a larger font without a bubble background.

### [MsgContentView](../../Shared/Views/Chat/ChatItem/MsgContentView.swift#L28)

**File**: [`Shared/Views/Chat/ChatItem/MsgContentView.swift`](../../Shared/Views/Chat/ChatItem/MsgContentView.swift)

Renders message text with SimpleX markdown formatting (bold, italic, code, links, mentions). Blocks of `markdownBlocks` (paragraphs, headings, lists, quotes, code blocks, tables, rules) are drawn as a column of views by `MarkdownBlocksView`; code blocks and tables scroll sideways. The core sends `markdownBlocks` for text with block syntax or an empty line, up to 2000 markup tokens. A report whose blocks have no text ranges (only rules) is drawn as one text: the reason, then the source text of the rules. In bubbles and outside chats, the gap of n empty lines is n × (`font.lineHeight` + `font.leading`), with one `font.leading` more after a block, as the same lines in one text, where the leading is added between lines only; the gap has zero width: the bubble is as wide as its widest block.

Text colour: `textColor`, else `messageTextColor(theme)`: `onSurface`, at 95% in dark themes. `FramedItemView` passes `onSurface` for quote text (terminal rows: 70%). `MarkdownView` (chat item info, group welcome message, profile description) draws its text in `messageTextColor(theme)`.

### DeletedItemView / MarkedDeletedItemView

**Files**: [`Shared/Views/Chat/ChatItem/DeletedItemView.swift`](../../Shared/Views/Chat/ChatItem/DeletedItemView.swift) | [`Shared/Views/Chat/ChatItem/MarkedDeletedItemView.swift`](../../Shared/Views/Chat/ChatItem/MarkedDeletedItemView.swift)

- [`DeletedItemView`](../../Shared/Views/Chat/ChatItem/DeletedItemView.swift#L14): Placeholder for locally deleted messages
- [`MarkedDeletedItemView`](../../Shared/Views/Chat/ChatItem/MarkedDeletedItemView.swift#L14): Shows "message deleted" with optional moderation info (who deleted, when)

### [CIEventView](../../Shared/Views/Chat/ChatItem/CIEventView.swift#L14)

**File**: [`Shared/Views/Chat/ChatItem/CIEventView.swift`](../../Shared/Views/Chat/ChatItem/CIEventView.swift)

Centered system event text for group events (member joined, left, role changed) and connection events.

### [CIGroupInvitationView](../../Shared/Views/Chat/ChatItem/CIGroupInvitationView.swift#L14)

**File**: [`Shared/Views/Chat/ChatItem/CIGroupInvitationView.swift`](../../Shared/Views/Chat/ChatItem/CIGroupInvitationView.swift)

Renders group invitation with accept/reject buttons.

---

## 5. Media Views

### [CIImageView](../../Shared/Views/Chat/ChatItem/CIImageView.swift#L14)

**File**: [`Shared/Views/Chat/ChatItem/CIImageView.swift`](../../Shared/Views/Chat/ChatItem/CIImageView.swift)

Renders inline images. Tapping opens `FullScreenMediaView` for zooming/panning. Images are compressed to `MAX_IMAGE_SIZE` (255KB) before sending.

The file of a loaded item is decoded by the core in its sandbox, off the main thread on at most four threads, at the size of the bubble ([`DecodedImageView`](../../SimpleXChat/ImageUtils.swift#L343), [`loadedImageRequest`](../../SimpleXChat/ImageUtils.swift#L52)); the sender's preview is shown until the picture is decoded. Until its preview is decoded, an image, video or link item is laid out at the size that the preview will have, from the width and height in the JPEG or PNG header of the preview's data URI ([`base64ImageSize`](../../SimpleXChat/ImageUtils.swift#L813)), and leaves that area empty, so that the item does not change its size when the preview is shown. A picture that the core refuses or does not decode is shown as the preview, or as a grey rectangle of the preview's size, or of 4:3 when that size is unknown, when the preview is absent or refused too, with the × mark, and a tap shows that it cannot be shown. Decoded pictures are kept in [`DecodedImages`](../../SimpleXChat/ImageUtils.swift#L209), so that a body evaluation decodes nothing, and each view keeps the picture it shows when the cache drops it; a picture refused in a decode during which the app entered the background or returned to the foreground is decoded again, as the core's deadline is measured on a clock that advances while the app is suspended, and every refused picture is removed from them when the app returns to the foreground, so that it is decoded again when it is shown. A removed view cancels its decode, and a queued decode that no view waits for is skipped. A quote keeps the place of its picture while the picture is decoded, and is shown without it when the core refuses or does not decode the picture ([`ciQuoteView`](../../Shared/Views/Chat/ChatItem/FramedItemView.swift#L291)), so that the width of the bubble is the same as with a decoded picture.

### [CIVideoView](../../Shared/Views/Chat/ChatItem/CIVideoView.swift#L16)

**File**: [`Shared/Views/Chat/ChatItem/CIVideoView.swift`](../../Shared/Views/Chat/ChatItem/CIVideoView.swift)

Renders video thumbnails with play button. Tapping opens video player. Videos above auto-receive threshold require manual download.

### CIVoiceView / FramedCIVoiceView

**Files**: [`Shared/Views/Chat/ChatItem/CIVoiceView.swift`](../../Shared/Views/Chat/ChatItem/CIVoiceView.swift) | [`Shared/Views/Chat/ChatItem/FramedCIVoiceView.swift`](../../Shared/Views/Chat/ChatItem/FramedCIVoiceView.swift)

Renders voice messages with waveform visualization, play/pause control, and duration. [`FramedCIVoiceView`](../../Shared/Views/Chat/ChatItem/FramedCIVoiceView.swift#L16) is the version inside a message bubble with additional context.

### [CIFileView](../../Shared/Views/Chat/ChatItem/CIFileView.swift#L14)

**File**: [`Shared/Views/Chat/ChatItem/CIFileView.swift`](../../Shared/Views/Chat/ChatItem/CIFileView.swift)

Renders file attachments with filename, size, and download/open actions. Shows transfer progress during upload/download.

### MarkdownFileView

**File**: [`Shared/Views/Chat/ChatItem/MarkdownFileView.swift`](../../Shared/Views/Chat/ChatItem/MarkdownFileView.swift)

Sheet with a viewer of Markdown files up to `MAX_MARKDOWN_VIEW_SIZE` (1 MB), formatted or as text, with Save. Opened by a tap on the file item, or when reception completes after the tap that started it. The formatted view shows the JPEG and PNG pictures of the file's data URIs decoded by the core, at most `MAX_MARKDOWN_IMAGES` (100) of them within `MAX_MARKDOWN_IMAGE_PIXELS`, as JPEG data URIs when they are opaque and PNG ones otherwise ([`imagesWithinBudget`](../../Shared/Views/Chat/ChatItem/MarkdownFileView.swift#L115)).

### [CILinkView](../../Shared/Views/Chat/ChatItem/CILinkView.swift#L14)

**File**: [`Shared/Views/Chat/ChatItem/CILinkView.swift`](../../Shared/Views/Chat/ChatItem/CILinkView.swift)

Renders link preview cards with OpenGraph metadata (title, description, image).

### [AnimatedImageView](../../Shared/Views/Chat/ChatItem/AnimatedImageView.swift#L22)

**File**: [`Shared/Views/Chat/ChatItem/AnimatedImageView.swift`](../../Shared/Views/Chat/ChatItem/AnimatedImageView.swift)

Plays animations whose frames the core decodes in a session, while the view is shown ([`playAnimation`](../../Shared/Views/Chat/ChatItem/AnimatedImageView.swift#L105)); at most 5 animations play at once in the app (`MAX_PLAYING_ANIMATIONS`, `AnimationSlots`), and another one shows its first frame until a playing one leaves the screen, in the order they wait, while an animation opened again after an error of a later frame keeps playing; while the full-screen view is shown (`AppSheetState.fullScreenMediaShown`, the coverage that a chat row passes and the full-screen view does not), the animations of the chat behind it close their sessions and stop counting as playing, also within the wait after a frame, and play again from their first frame once it is closed; while the app is not active, as `AppSheetState.scenePhaseActive` states, because the scene phase in the environment of a chat row is `.background`, it waits on its frame and keeps its loop and debt, so that an animation that stopped stays stopped: a frame declared at 10 ms or less is shown for 100 ms, others for at least 20 ms; the wait after a frame is the longer of its duration and its decode time, which excludes the wait for one of the two decoder threads of animations; a frame decoded in more than 100 ms adds 2 to a debt, any other takes 1 from it, and the animation stops on its frame at 4, after a frame decoded in more than 1 s, or after an error of the first or the second frame of a pass. An error of a later frame ends the pass, and the animation is opened again for its next pass, as the session ends at an error; the time of that open is added to the debt as the decode time of a frame. A frame decoded while the app entered the background or returned to the foreground ([`DecodedImages.backgroundTransitions`](../../SimpleXChat/ImageUtils.swift#L238)) is not timed, as the time the app was suspended is part of its decode time, and the animation is opened again after its error. The core opens an animation outside its bounds as its first frame, which the bubble and the full-screen view show as a still picture ([`decodeImage`](../../SimpleXChat/ImageUtils.swift#L194)). A removed view cancels the open and the frame decodes that wait for a decoder thread.

### [FullScreenMediaView](../../Shared/Views/Chat/ChatItem/FullScreenMediaView.swift#L29)

**File**: [`Shared/Views/Chat/ChatItem/FullScreenMediaView.swift`](../../Shared/Views/Chat/ChatItem/FullScreenMediaView.swift)

Full-screen media viewer with zoom, pan, and share actions. Supports images and videos. Each image is decoded by the core at full size ([`fullImageRequest`](../../Shared/Views/Chat/ChatItem/FullScreenMediaView.swift#L20)), with the bubble's picture or the preview shown until then; an image that the core refuses or does not decode shows "Image cannot be shown".

---

## 6. Metadata & Info

### [CIMetaView](../../Shared/Views/Chat/ChatItem/CIMetaView.swift#L14)

**File**: [`Shared/Views/Chat/ChatItem/CIMetaView.swift`](../../Shared/Views/Chat/ChatItem/CIMetaView.swift)

Displays message metadata inline at the bottom of the bubble:
- Timestamp (sent time)
- Delivery status icon (sending, sent, delivered, read, error)
- Edit indicator (pencil icon if message was edited)
- Disappearing message timer (if timed message)

### [ChatItemInfoView](../../Shared/Views/Chat/ChatItemInfoView.swift#L13)

**File**: [`Shared/Views/Chat/ChatItemInfoView.swift`](../../Shared/Views/Chat/ChatItemInfoView.swift)

Detailed message information sheet (accessed via long-press menu "Info"):
- Full delivery history (per-member delivery status in groups)
- Edit history (all previous versions of edited messages)
- Forward chain info
- Message timestamps (created, updated, deleted)
- When the file expires, and below it, for a user without a badge, a button opening the badges sheet

---

## 7. Context Menu Actions

Long-pressing a message shows a context menu with actions based on message type and ownership:

| Action | Available For | API Command |
|--------|--------------|-------------|
| Reply | All messages | Sets compose state to `.replying` |
| Forward | Sent/received content messages | `apiForwardChatItems` |
| Copy | Text messages | Copies to clipboard |
| Edit | Own sent messages (within edit window) | `apiUpdateChatItem` |
| Delete for me | All messages | `apiDeleteChatItem(mode: .cidmInternal)` |
| Delete for everyone | Own sent messages | `apiDeleteChatItem(mode: .cidmBroadcast)` |
| Moderate | Group admin/owner for others' messages | `apiDeleteMemberChatItem` |
| React | Content messages (if reactions enabled) | `apiChatItemReaction` |
| Select | All messages | Enters multi-select mode |
| Info | All messages | Opens [`ChatItemInfoView`](../../Shared/Views/Chat/ChatItemInfoView.swift#L13) |
| Save | Media messages | Saves to photo library / files |
| Share | Content messages | iOS share sheet |

---

## 8. Selection Mode

Multi-selection mode allows batch operations on messages:

- Enter via long-press "Select" action
- Toggle individual messages with tap
- Toolbar appears with batch actions: Delete, Forward
- Exit via cancel button or completing batch action

---

## 9. Terminal Layout

**File**: [`Shared/Views/Chat/ChatItem/TerminalItemView.swift`](../../Shared/Views/Chat/ChatItem/TerminalItemView.swift)

Rendering of a chat whose `ChatInfo.activeChatLayout(profileChatLayout(currentUser))` is `.terminal`: full-width start-aligned rows, messages without bubbles, the sender name once per group of messages, avatars in groups only. Reference: `apps/multiplatform/spec/client/chat-view.md`, sections 4 and 10.

### Activation

```
ChatView.chatLayout          chat.chatInfo.activeChatLayout(profileChatLayout(currentUser))
cells                        .environment(\.chatLayout, chatLayout); views compare chatLayout == .terminal where they use it
layout change                scrollView.updateItems(items, true): visible cells rebuilt
background                   wallpaper background colour; image omitted
```

`EnvironmentValues.chatLayout` is `.classic` outside the chat cells and the theme screens: chat item info and the chat list are drawn classic.

Layout resolution, in [`ChatTypes.swift`](../../SimpleXChat/ChatTypes.swift) and [`ChatModel.swift`](../../Shared/Model/ChatModel.swift):

```
ChatInfo.activeChatLayout(profileLayout)    chat uiThemes.chatLayout, else defaultChatLayout(profileLayout)
ChatInfo.defaultChatLayout(profileLayout)   ChatInfo.chatLayout (contact or group profile), else profileLayout
profileChatLayout(user)                     user uiThemes.chatLayout, else chatLayoutDefault (app setting), else classic
unknown values                              skipped
```

### Rows

[`ChatItemWithMenu.terminalItemRow`](../../Shared/Views/Chat/ChatView.swift#L2155) wraps `chatItemWithMenu` in [`TerminalChatItemRow`](../../Shared/Views/Chat/ChatItem/TerminalItemView.swift#L405). Gaps follow the paragraph unit `terminalParagraphGap` (user, terminal spacing mockup):

```
row padding        top: topGap, as on master (user: "no changes in text layout")
sender row         the name, as tall as its line; the avatar is its overlay
  avatar column    groups and channels: the avatar at chatItemTextPadding − terminalAvatarOvershoot (10pt), 2pt into
                   the screen padding, as round glyphs pass flat ones (user); centred on the name line, reaching into
                   the gap above and the content below without taking height; other chats: none (avatarSize 0)
                   one 12pt padding (user, I26): screen edge to the text in chats without avatars, time to the screen edge
  avatar           avatarSize: scaledMemberImageSize(font, terminalMemberImageBaseSize), 30pt × chat list profileImageSize ÷ 63
                   (dynamicSize at the text size, at most 75), centred on the name line
                   classic rows: memberImageSize, scaledMemberImageSize(font), 34pt (memberImageBaseSize) × the same ratio
                   classic group bubbles: maximum width less the avatar column, scaledMemberImageSize + 8pt
                   classic sender name: memberImageSize + 10pt after the avatar's start, on the bubble edge (user, I23)
  name             name and badge in the body text style, semibold (primary for own items, secondary otherwise)
                   role label in the body text style, medium, secondary, 15pt after the name; line box of the body font
                   start padding terminalColumn(avatarSize) + chatItemTextPadding: terminalAvatarGap (10pt) after the
                   avatar, at the text start (50pt); without an avatar chatItemTextPadding
  below            terminalParagraphGap when the content starts with a card (contentStartsWithCard:
                   terminalItemStartsWithCard), otherwise 0, as the bottom padding
content            below the name line, after terminalColumn(avatarSize): avatarSize + terminalAvatarGap −
                   terminalAvatarOvershoot (38pt), so its 12pt text edge is at 50pt; every row of a group, with or without
                   a sender row; 0 in other chats
selection          SelectedChatItem 8pt from the start; row moved by 28pt; selected row tint primary 10%
media width        terminalMediaWidth(listWidth less the selection offset, a go-to button and the column): that width less two text
                   edges, at most terminalMaxMediaWidth (500); tall or square media 0.75 of it, as computed by ChatItemView
                   from maxWidth. The go-to button, in search results and on items forwarded from a chat of the user, is
                   the icon, its gap and chatItemTextPadding wide (goToItemIconSize + goToItemIconGap + 12), so media end
                   before it
bottom padding     newest row: 8pt; above a date separator: terminalLevelStep; otherwise 0
```

| Function | Rule |
|----------|------|
| [`terminalItemShowsSender(item, older)`](../../Shared/Views/Chat/ChatItem/TerminalItemView.swift#L118) | Item with a sender (`hasTerminalSender`), and the older item is absent, has no sender, has another sender, or is `terminalNameRepeatInterval` (7.5 minutes) or more older. Same sender: channel as sender on both items, or `CIDirection.sameDirection` when neither item has it |
| [`terminalRowGap(item, older, separated, largeGap, hasSenderRow)`](../../Shared/Views/Chat/ChatItem/TerminalItemView.swift#L130) | `terminalParagraphGap` when the older item exists, the rows are not separated, and one holds: large gap (`getItemSeparation`: another sender, or more than 60 seconds apart), sender row, either item not one-line. Otherwise 0, also below a reactions row |
| `ChatItem.isOneLine(layout: .terminal)` | Text at the item top (`textAtItemTop(layout:)`: text content without a quote or header, `hasQuoteOrHeader(layout:)`), no block markdown, no line break in the text; a large emoji is one-line; reactions do not count. Items without a sender (events) are not one-line |
| [`terminalItemStartsWithCard(item, revealed)`](../../Shared/Views/Chat/ChatItem/TerminalItemView.swift#L137) | The first element of the item is a card: a marked deleted item drawn as a card; a quote without a report or deleted header above it (`hasHeaderAboveQuote(layout:)`). Without a quote or header: content other than a message, except calls (deleted, error and group invitation cards, invalid data); media (`terminalMediaCard`: image, video, voice, file, link preview, chat link); text starting with a code block, table or rule (`MarkdownBlock.isCard`); a large emoji (text content, or `FramedItemView.showsEmoji`) |
| [`terminalCardTopGap(item)`](../../Shared/Views/Chat/ChatItem/TerminalItemView.swift#L150) | `terminalParagraphGap` above media, voice, file and emoji when a quote or header is above them (`hasQuoteOrHeader(layout:)`), otherwise 0 |
| [`terminalCardBottomGap(item)`](../../Shared/Views/Chat/ChatItem/TerminalItemView.swift#L154) | `terminalParagraphGap` below a card that ends the item when reactions follow, otherwise 0 |
| [`terminalTextTopGap(item)`](../../Shared/Views/Chat/ChatItem/TerminalItemView.swift#L158) | Above the text of `FramedItemView`: 0 at the item top; `terminalParagraphGap` below a quote or media, or when the text starts with a code block, table or rule (0 when the text starts with empty lines, which are at least as high: `startsWithEmptyLine`; block markdown: `leadingEmptyLines`; other text: a line break at its start, except in reports, whose reason is drawn first); `terminalLevelStep` below a header when the text starts with a heading; otherwise 0 |
| [`terminalRowsSeparated(olderRow)`](../../Shared/Views/Chat/ChatView.swift#L2186) | The newest item of the older row is the chat banner, or its `getItemSeparation` has a date (against its newer item only for single and revealed rows) |
| [`chatItemSender(ci, range)`](../../Shared/Views/Chat/ChatView.swift#L2193) | Images of the flat avatar size, `terminalImageSize`. Channel as sender: group name, role "channel", group image. Received direct: contact name and badge. Group member: `memberNames`, badge and role of a single member, member image (tap: member info). Own group items: membership name, badge, role, image. Other own items: user name and badge, or "Incognito" |
| `CIContent.hasTerminalSender` | Sent messages, deleted and moderated items, calls and group invitations; received content with `showMemberName` |

`ChatView` passes `olderRow`, the row of the nearest shown older item (`MergedItems.olderShownRow`). `MergedItem.revealed`: true for `.single`, the flag of `.grouped`.

A visible cell is rebuilt when the hash of its merged item changes ([`ListItem.genHash`](../../Shared/Views/Chat/ChatItemsMerger.swift#L284)). The hash of a single item includes whether the older item (`nextItem`) is one-line, so the cell is rebuilt, and `terminalRowGap` computed again, when an edit adds or removes its line break or block markdown. The gap of a grouped row does not depend on the older item's lines: its newest item is a deleted item or an event (`mergeCategory`), which is not one-line. The hash also includes whether the newer item (`prevItem`) has deleted content, as its `mergeCategory` does for marked deleted items, so the time is shown again when the newer item is deleted (`getItemSeparation`).

Visible cells are measured again, without a rebuild, when the list returns to a window, and while it is in one at most every 50 ms after a view receives a picture decoded off the main thread ([`DecodedImages.decodedForView`](../../SimpleXChat/ImageUtils.swift#L211), observed in [`EndlessScrollView`](../../Shared/Views/Chat/EndlessScrollView.swift#L160)), and the list is laid out again when a height changed, so that a row is measured with its pictures.

### Items

`chatItemWithMenu`:

```
alignment          start for both directions (alignEnd = sent && !terminal); maximum width: the row
clip               ChatItemClipped skipped; its tail disabled in terminal rows
go-to button       search results and marked deleted items: after the item
                   forwarded items: endButton of FramedItemView, placed by ItemWithMeta
reactions          chatItemTextPadding − 6pt from the start; no spacing above or below, as a line of text
                   (classic: 3pt above, 4pt below); below a card that ends the item: terminalCardBottomGap of the card
                   the next row: the gap it has without reactions (terminalRowGap), 0 for close one-line messages of one sender
```

Item views start at the text edge `chatItemTextPadding` (12pt):

```
FramedItemView        background, quote background and header backgrounds omitted
                      headers: terminalHeaderTopGap above, terminalHeaderBottomGap below; no LIVE header
                      quote: quoteBar(), text onSurface 70%; above: terminalParagraphGap below a report or deleted
                      header (hasHeaderAboveQuote(layout:)), otherwise 0; below: none, the content below it has the gap
                      quote sender: terminalNameSize (13.5 × 17/16 pt, Dynamic Type), no spacing above the text
                      quote thumbnail: 12pt after the quote text; a quote without text and sender: 12pt after the bar (quotedMsgOrGap)
                      quote thumbnail end padding: chatItemTextPadding, as the time's
                      quote thumbnails and media: message corner clip (msgRectMaxRadius × roundness)
                      link preview and chat link cards: quote colour, message corner clip (terminalBlock)
                      link preview card: at most maxWidth wide
                      media width limit for captionless media only (mediaLimit)
                      media, voice, file and emoji: terminalCardTopGap above
                      captionless media, chat link without text, voice and file without text (metaPlacement.gapBelowBlock),
                      emoji: terminalCardBottomGap below
                      text: terminalTextTopGap above
MsgContentView        line box terminalLineBox; meta line for live messages
                      text ends with the transparent copy of the meta (reserveSpaceForMeta)
                      text without markdownBlocks (over 2000 markup tokens) keeps one full line per empty line
MarkdownBlocksView    all gaps have zero width: the column is as wide as its widest block
                      code block, table or rule next to another block (MarkdownBlock.isCard): terminalParagraphGap,
                      or the typed empty lines when they are higher
                      heading after another block: terminalLevelStep
                      block other than a heading after a heading: terminalHeadingBottomGap
                      each empty line typed before or between blocks and list entries: terminalParagraphGap added
                      empty lines after the last block: not drawn (BlocksLayout.trailingEmptyLines 0), so the time is beside
                      the last line when it fits; bubbles draw them, as line breaks of the tokens after it, less one when the
                      text does not end with a line break (the core removes one final line break), then the meta line
                      at most maxEmptyLines (100) empty lines in one gap (emptyLines)
                      heading size: body × 1.25^max(0, 3 − level), bold (terminalHeadingFont); classic chat items too (chatHeadings, user)
                      item info, welcome message and profile description: body × 1.5, 1.3, 1.15 for levels 1–3 (headingFont)
                      code, tables and rules (cardMargins): last block of a live message: terminalParagraphGap below,
                      above the typing line; otherwise no margins
                      code cards (CodeBlockCard): as wide as the code, at most the row, so the time is beside a short card,
                      on the last baseline of the code (bubbles: as wide as the bubble)
                      last block of a message that is not live: MessageLastBlock
                      rules of a rule-only message: as wide as the copy of the meta, or the item less its text edges
                      when a quote or header is wider (ruleMinWidth: msgWidth less 24pt; terminalQuote reports its full width)
emoji                 EmojiItemView: 0 above, terminalCardBottomGap below; MessageLastLine
                      FramedItemView: terminalCardTopGap above, terminalCardBottomGap below; MessageLastLine
voice                 CIVoiceView: received layout for both directions, 0 above, terminalCardBottomGap below
                      slider 8pt after the time on the line of the controls,
                      under them when less than 44pt remains beside them;
                      then the stopped row keeps the slider's 44pt line too (VoiceControlsLayout keepsSliderLine,
                      iOS 16 and later); with the time hidden it decides with the width of the speed's box
                      and the caption space that the meta takes while playing (hasMetaGrowth); bubbles keep none
                      while playing or paused mid-way (VoiceMessagePlaybackState.inProgress):
                      PlaybackSpeedButton in the meta in place of the time, on its line (TerminalVoiceMeta),
                      after the status, edited mark and timer (CIMetaView timestampReplaced) and one caption space,
                      at the start of the time's box, as wide as the time (PlaybackSpeedButton reserve);
                      a wider speed extends past the box into the padding after the meta, never truncated;
                      with the time hidden: one caption space before the status, edited mark and timer,
                      at the end of a box as wide as the widest speed (AllPlaybackSpeeds, SpeedBeforeMeta),
                      so that they keep their places
                      FramedCIVoiceView: terminalCardTopGap above, 0 below, player background;
                      without text (a reply or a forwarded message)
                      the speed in the meta of FramedItemView as in CIVoiceView (TerminalVoiceMeta);
                      with the time hidden that meta keeps the speed's box while stopped too (keepsWidth),
                      so that the quote and the header keep their width when playback starts;
                      with text no speed (bubbles: the speed 7pt before the meta of a framed voice message without text,
                      which leaves out its invisible status spacer: CIMetaView statusSpacer)
                      VoiceMessagePlayer circle in the quote colour (chatItemFrameContextColor); classic: the bubble colour
files                 CIFileView: 0 above, icon without top padding; FramedItemView: terminalCardTopGap above
events                terminalEventPadding: chatItemTextPadding at the sides, 0 above and below; line box, line limit removed
                      feature and preference icons without height; merged feature icons one event line high
cards                 DeletedItemView, MarkedDeletedItemView, CIMsgError, CIRcvDecryptionError, CIGroupInvitationView:
                      ChatItemClipped(tailVisible: false), time beside the card
                      shape in terminal rows: msgRectMaxRadius × roundness, without a tail, as the clip of media (user);
                      square at 0
  start               CIGroupInvitationView: chatItemTextPadding before the card
                      the others, text 12pt inside the card: terminalPillStart(terminalMessageColumn), chatItemTextPadding
                      less the column (environment, set by TerminalChatItemRow), at least 0; in groups the card starts
                      at the column and its text is on the text edge of the messages, as on master (user); in chats
                      without avatars the card starts at the text edge
```

### Time and Status

[`ItemWithMeta(showMeta, metaReserved, overlayMeta, endButton, lastBlockGap, meta, content)`](../../Shared/Views/Chat/ChatItem/TerminalItemView.swift#L223):

```
classic            content(meta()): the meta drawn inside the item, as before
terminal           content(nil); the meta in a box with 12pt end padding and the caption line box
iOS 16             TerminalMetaLayout
iOS 15             HStack(alignment: .lastTextBaseline): content, end button, meta; lastBlockGap not applied
```

[`TerminalMetaLayout`](../../Shared/Views/Chat/ChatItem/TerminalItemView.swift#L280):

```
content width      row width less the wider of: the end button; the meta, without metaReserved and overlayMeta
meta baseline      on the last text baseline of the content
meta below         content reports MessageLastLine.right and its right edge plus the meta width exceeds the row:
                   terminalMetaGap under the content
no baseline        meta ends terminalMetaGap above the content bottom
last block         MessageLastBlock.bottom at the content bottom, meta beside it: lastBlockGap below the content
                   (FramedItemView: terminalCardBottomGap)
overlayMeta        content and meta wider than the row: white meta over the media corner, terminalMetaGap above its bottom
end button         row end, centred between the content top and the meta top (overlayMeta: on the content)
row height         at least the meta height
```

`metaReserved`: content with its own reserve for the time: text with the copy, files, emoji, events.

Status: [`terminalShowsStatus(status, showTimestamp)`](../../Shared/Views/Chat/ChatItem/TerminalItemView.swift#L216) draws the status without the time only for a partial delivery (`.partial`) and errors (`sndRcvd(.badMsgHash)`, `sndErrorAuth`, `sndError`, `sndWarning`, `invalid`); a new, completely sent or delivered, unread or read item draws it only with the time, so the copy of an invisible meta takes no line and marking an item read does not move its text. `CIMetaView` and the copies in `MsgContentView` and `CIFileView` apply it in Flat rows; bubbles draw the status in each bubble. The status of a received important item is the bell ([`CIStatus.statusIcon`](../../SimpleXChat/ChatTypes.swift#L4706)): blue while unread, in the place of the unread circle, gray once read.

LIVE: in Flat rows, a live item draws LIVE before the time, in the size and colour of the time, and alone when the time is hidden; the copies in `MsgContentView` and `CIFileView` include it. Bubbles draw the LIVE header.

[`ChatEventWithMeta(chatItem) { ts in }`](../../Shared/Views/Chat/ChatItem/TerminalItemView.swift#L358) passes the end of the event text, placed after the classic separator: classic `chatItem.timestampText`; terminal `metaCopyJoiner`, two no-break spaces and the transparent unbreakable time in regular weight.

Meta copy, `ciMetaText(unbreakable: true)`:

```
separators         no-break spaces
icons              word joiner after the edit, timer and via-proxy icons
time               no-break space inside
prefix             messages: U+200E or U+200F, then three spaces, where the line breaks when the copy does not fit
                   beside the last word, so the time alone moves to the next line, as in bubbles; events:
                   metaCopyJoiner(rightToLeft), U+2060 and the same mark, then two no-break spaces
content            file encryption and signature included (MsgContentView encrypted, signedFileVerified)
```

### Spacing and Line Heights

Constants at the top of `TerminalItemView.swift`: the Kotlin values in sp at its 16sp body, converted by `terminalGap`, value × body point size ÷ 16 (17pt body by default; Dynamic Type included):

```
terminalParagraphGap        7.33     ⅓ of the line height at the 16sp body: 16 × 22/16 ÷ 3
terminalLevelStep           4.75
terminalHeadingBottomGap    2.375
terminalHeaderTopGap        2.5
terminalHeaderBottomGap     1.5
terminalMetaGap             6
```

`terminalNameRepeatInterval`: 7.5 minutes; after this pause the name is shown again (`terminalItemShowsSender`).

[`terminalLineBox(font, color, theme, capsOf:)`](../../Shared/Views/Chat/ChatItem/TerminalItemView.swift#L58), a `TerminalLineBox` view modifier:

```
line height        font size × 22/16 × f(w)
f(w)               1 − 0.1515 × (1 − w); nil colour: 1
w                  L* contrast of the colour against the background ÷ that of messageTextColor, 0…1
extra height       split by ascent and descent: lineSpacing between lines, padding above and below
headings           capsOf body font: body line height scaled by the size ratio; capitals placed as body capitals
taps               handleTextTaps lays the text out with the same lineSpacing (withLineSpacing)
```

### Theme Screens

| Screen | `chatLayout` |
|--------|--------------|
| Appearance: wallpaper presets | `profileChatLayout` of the theme destination: app or current profile |
| Customize theme | `profileChatLayout(nil)` |
| Profile theme | `profileChatLayout(currentUser)` |
| Chat theme | `activeChatLayout(profileChatLayout(currentUser))` of the chat |

```
ChatThemePreview          two TerminalChatItemRow rows: "alice", then "bob" as own, with the gaps of terminalRowGap and
                          terminalItemStartsWithCard; both layouts in one ZStack, one height
background                wallpaper background colour, image omitted; preset tiles drawn as colours
WallpaperPresetSelector   custom image tile hidden
WallpaperSetupView        image scale type, scale slider and wallpaper tint hidden
```

---

## GroupChatInfoView and GroupMemberInfoView — Blocks

Rows of the group member list (`GroupChatInfoView` `MemberRowView.memberInfo`) show "blocked" for a member blocked by admin, "hidden" for a member whose messages the user hid, and the role badge otherwise.

Members below moderator get "Hide messages" / "Show messages" (`blockMemberAlert`, `unblockMemberAlert`), which change only the user's `memberSettings.showMessages`. Moderators and above get "Block for all" (`showBanMemberSheet`, which presents `banMemberDialog`), a sheet with "Block" (`BanDialog` with `withDuration` off); admins and owners also get "Block and remove" when `GroupMember.canBanAndRemove` (removal allowed, member current or pending, member below moderator, member supports `LINK_NOTICE_VERSION`), which opens `showRemoveBannedMemberSheet`. The sheet is closed before the chosen action runs. "Unblock for all" (`unblockForAllAlert`) ends a block. Removal of a blocked member that supports `LINK_NOTICE_VERSION` uses `showRemoveBannedMemberSheet` (`removeBannedMemberDialog`); every removal with a block goes through `removeBannedMember`, where Forever asks to type "yes" in "Remove forever?" (`removeForeverAlert`), and calls `removeMember` with a `LinkNotice`. Removal of a blocked member below `LINK_NOTICE_VERSION` shows today's alert with "1 member with the previous version: cannot block" (`cannotBlockWarning`). Choosing moderator or above in the role picker of a blocked member shows "Unblock first" with Cancel and Unblock (`unblockBeforeRoleChangeAlert`) and keeps the role.

---

## ChatInfoView and GroupChatInfoView — Deletion, Archive, Delete and Block

Sheets: `showClosableAppSheet` (`AppSheet.swift`) presents a sheet with `showAppSheet` at the medium and large detents and passes it a `CloseSheet`, which dismisses the sheet and then runs the next step; `BanDialog` and `KeepConversationDialog` close before their action runs.

`KeepConversationDialog` (`ChatInfoView.swift`):

```
title          optional navigation title
toggle         Keep conversation, off
confirmWord    optional field; the action is enabled when the trimmed, lowercased text equals the word
action         destructive button, actionTitle; delete(keepConversation) after closing
Cancel         closes
footer         optional text
```

`ChatDeleteMode(keepConversation:notify:)` maps the toggle: on gives `.entity(notify:)`, off `.full(notify:)`.

Contact deletion (`deleteContactDialog`):

```
ready and active    deleteActiveContactDialog: privacyContactDeletionDefault
  .notify           deleteContactAlert (Alert): Delete, Cancel → dialog 2, notify on
  .ask              deleteContactActionSheet: Delete and notify, Delete silently → dialog 2
  dialog 2          deleteContactKeepDialog: Delete; footer "**<name>** will be notified." or "won't be notified.",
                    with ", and can reconnect via your address." when ChatModel.userAddress is set
otherwise           deleteNotReadyContact: Confirm contact deletion?
```

`deleteContactMessage` is the message of both dialog 1 forms: "Contact with **<name>** will be deleted - this cannot be undone!". `deleteContactMaybeErrorAlert` deletes with `deleteContactChat` and an optional `LinkNotice`, then shows `deleteContactNotice` after `.entity`: "Contact deleted!", with "in Archived contacts" for an archived contact (`chatDeleted`) and "in the list of chats" otherwise.

Archive (`archiveContact`): `deleteContactChat` with `.archive` (`/_delete @<id> archive`), then `deleteConversationNotice` through `AlertManager`: "Contact archived!", with the text for an active contact or for a deleted one. For `.entity` and `.archive`, `deleteContactChat` updates the contact in place (`ChatModel.updateContact`), so the chat keeps its items, stats, position and wallpaper files, and moves the chat's preset tag counts from the previous contact to the returned one.

Delete and block (`showDeleteAndBanDialog`), with the name and the deletion line of the contact or the customer:

```
dialog 1        deleteAndBanDialog: BanDialog "Delete and block?", "Block for", Delete and block, Cancel; the deletion line
1 day, 1 week   deleteAndBanKeepDialog: "Delete and block?", Keep conversation; "won't be notified, and can't connect to you for <duration>."
Forever         deleteAndBanKeepDialog: "Delete and block forever?", Keep conversation, field "Type yes"; "won't be notified, and can't connect via your address again, except from another app."
result          delete(keepConversation, duration.notice)
```

- contact: `deleteAndBanContactDialog`, shown when `Contact.canDeleteAndBan` (`sndReady`, `active`, `activeConn.viaUserContactLink` set, `peerChatVRange.maxVersion >= LINK_NOTICE_VERSION`): `deleteContactMaybeErrorAlert` with `notify: false` and the notice; entries: `ChatInfoView.deleteAndBanButton`, the chat list "Block", the Archived contacts "Block" (`ContactListNavLink.deletedChatNavLink`)
- customer: `deleteAndBanCustomerDialog` (`GroupChatInfoView.swift`): `deleteChat` with the notice; `GroupChatInfoView.deleteAndBanButton` is shown when `GroupInfo.canDeleteAndBanCustomer(members)`: `isCustomerChatOwner` (`isOwner`, `membership.memberActive`, `businessChat.chatType == .customer`) and the member with `businessChat.customerId` passes `canBanAndRemove`

Group deletion (`deleteGroupAlert`, `GroupChatInfoView.swift`, also used by the chat list):

```
alert           "Delete group?", "Delete channel?" or "Delete chat?"; name and deleteGroupAlertMessage
owner           (isOwner && membership.memberActive && businessChat == nil) || isCustomerChatOwner:
                deleteGroupKeepDialog, Delete; footer for isCustomerChatOwner "**<name>** will be notified.",
                with ", and can reconnect via your address." when userAddress.addressSettings.businessAddress
others          deletion after the alert
deletion        deleteGroup → deleteChat(chatDeleteMode, notice); afterDeletion on success
```

`deleteChat` (`SimpleXAPI.swift`) returns whether the deletion succeeded; with `.entity` it updates the group that `apiDeleteChat` returns (membership `memGroupDeleted`), otherwise it removes the chat. From group info, `afterDeletion` dismisses the sheet and closes the chat.

---

## GroupChatInfoView — Channel Adaptations

When `groupInfo.useRelays == true`, [`GroupChatInfoView`](../../Shared/Views/Chat/Group/GroupChatInfoView.swift#L16) adapts its sections:

### Section Structure (Channel)

| Section | Owner | Subscriber |
|---------|-------|-----------|
| 1. Links & Members | Channel link (manage via GroupLinkView), Owners & subscribers | Channel link (read-only QR from `groupProfile.publicGroup?.groupLink`), Owners |
| 2. Profile & Welcome | Edit channel profile, Welcome message | Welcome message (if exists) |
| 3. Theme & TTL | Chat theme, Delete messages after | Chat theme, Delete messages after |
| 4. Actions | Chat relays, Clear chat, Delete channel | Chat relays, Clear chat, Leave channel |

**Hidden for channels:** Member support, group reports, user support chat, send receipts, inline members list, group preferences.

### Label Replacements

All "group" labels are replaced with "channel" equivalents via `groupInfo.useRelays ? "Channel..." :` ternary prepended before existing `businessChat` ternary. Affected: delete/leave buttons, delete/leave alerts, remove member alert, edit profile button, group link nav title. Channel link button uses a separate `channelLinkButton()` with hardcoded "Channel link" label.

### [`channelMembersButton()`](../../Shared/Views/Chat/Group/GroupChatInfoView.swift#L627) → [`ChannelMembersView`](../../Shared/Views/Chat/Group/ChannelMembersView.swift)

Navigates to a dedicated members view with two sections:
- **Owners**: current user (if owner) + members with `memberRole >= .owner`
- **Subscribers** (admin+ only): members with `memberRole < .owner`

Member rows show profile image, display name (with verified shield), connection status, and role badge. Non-user rows link to `GroupMemberInfoView`. `MemberProfileImage` draws a member's avatar: the member's image, otherwise the placeholder of its peer type (`peerTypeIcon`: person, agent or cube).

### Channel Link

Owner sees [`channelLinkButton()`](../../Shared/Views/Chat/Group/GroupChatInfoView.swift#L605) (navigates to `GroupLinkView` for full link management), guarded by `groupInfo.isOwner && groupLink != nil` — channel links can only be created during channel creation, not from the info view. A TODO marks the need for protocol changes to allow other owners to manage the same channel link. Non-owner sees read-only QR code displaying `groupProfile.publicGroup?.groupLink` via `SimpleXLinkQRCode`. `apiGetGroupLink` is skipped in `onAppear` for non-owner channels.

Groups use separate [`groupLinkButton()`](../../Shared/Views/Chat/Group/GroupChatInfoView.swift#L593) which supports both "Create group link" and "Group link" labels.

### [`channelRelaysButton()`](../../Shared/Views/Chat/Group/GroupChatInfoView.swift#L639) → [`ChannelRelaysView`](../../Shared/Views/Chat/Group/ChannelRelaysView.swift)

Navigates to relay list view with role-based branches:
- **Owner**: loads `[GroupRelay]` via [`apiGetGroupRelays`](../../Shared/Model/SimpleXAPI.swift#L1839) (owner-only API, guarded by `assertUserGroupRole GROwner` on backend). Joins with `chatModel.groupMembers` by `groupMemberId` for display names. Shows status indicators (colored circle + `RelayStatus.text`). When `relayStatus == .rsRejected` the indicator dot is red and the text reads "rejected", matching the `connFailed`/`removed` rendering.
- **Member**: filters `chatModel.groupMembers` by `.memberRole == .relay`. Shows relay member display names only (no status data).
- **Add relay sheet**: `existingRelayIds` excludes every `chatRelayId` present in `groupRelays` regardless of `relayStatus`, so an already-listed relay (including `.rsInactive` and `.rsRejected`) cannot be re-added from the sheet. This mirrors the backend gate at `APIAddGroupRelays` (`existingRelayIds`), which rejects duplicate `chatRelayId`s; operator must remove the relay first via the swipe action.

### Relay Rejection Surface

When a relay operator runs `/leave #channel`, the relay sends `x.grp.relay.reject` over the owner-relay direct contact channel. Owner-side handling: the corresponding `GroupRelay.relayStatus` transitions `RSInvited → RSRejected`; the relay's `GroupMember.memberStatus` is set to `.memLeft` so the owner UI renders the rejected relay identically to one that explicitly ran `/leave` (`.memRejected` is reserved for the knocking-admission flow). The transition surfaces through `CEvtGroupRelayUpdated`. In `GroupMemberInfoView`, an additional `Status: rejected by relay operator` info row appears when `groupRelay?.relayStatus == .rsRejected`. The status is final on the owner side — clearable only by the relay operator running `/group allow #<channel>`, which has no owner-facing event.

### Leave Button Logic

Sole channel owner cannot leave (only delete). Guard: `members.filter({ $0.wrapped.memberRole == .owner && $0.wrapped.groupMemberId != groupInfo.membership.groupMemberId }).count > 0`.

---

## Source Files

| File | Path | Line |
|------|------|------|
| Chat view | [`Shared/Views/Chat/ChatView.swift`](../../Shared/Views/Chat/ChatView.swift) | [L18](../../Shared/Views/Chat/ChatView.swift#L18) |
| Item router | [`Shared/Views/Chat/ChatItemView.swift`](../../Shared/Views/Chat/ChatItemView.swift) | [L42](../../Shared/Views/Chat/ChatItemView.swift#L42) |
| Framed bubble | [`Shared/Views/Chat/ChatItem/FramedItemView.swift`](../../Shared/Views/Chat/ChatItem/FramedItemView.swift) | [L14](../../Shared/Views/Chat/ChatItem/FramedItemView.swift#L14) |
| Emoji message | [`Shared/Views/Chat/ChatItem/EmojiItemView.swift`](../../Shared/Views/Chat/ChatItem/EmojiItemView.swift) | [L14](../../Shared/Views/Chat/ChatItem/EmojiItemView.swift#L14) |
| Image view | [`Shared/Views/Chat/ChatItem/CIImageView.swift`](../../Shared/Views/Chat/ChatItem/CIImageView.swift) | [L14](../../Shared/Views/Chat/ChatItem/CIImageView.swift#L14) |
| Video view | [`Shared/Views/Chat/ChatItem/CIVideoView.swift`](../../Shared/Views/Chat/ChatItem/CIVideoView.swift) | [L16](../../Shared/Views/Chat/ChatItem/CIVideoView.swift#L16) |
| Voice view | [`Shared/Views/Chat/ChatItem/CIVoiceView.swift`](../../Shared/Views/Chat/ChatItem/CIVoiceView.swift) | [L14](../../Shared/Views/Chat/ChatItem/CIVoiceView.swift#L14) |
| File view | [`Shared/Views/Chat/ChatItem/CIFileView.swift`](../../Shared/Views/Chat/ChatItem/CIFileView.swift) | [L14](../../Shared/Views/Chat/ChatItem/CIFileView.swift#L14) |
| Link preview | [`Shared/Views/Chat/ChatItem/CILinkView.swift`](../../Shared/Views/Chat/ChatItem/CILinkView.swift) | [L14](../../Shared/Views/Chat/ChatItem/CILinkView.swift#L14) |
| Call event | [`Shared/Views/Chat/ChatItem/CICallItemView.swift`](../../Shared/Views/Chat/ChatItem/CICallItemView.swift) | [L13](../../Shared/Views/Chat/ChatItem/CICallItemView.swift#L13) |
| Metadata | [`Shared/Views/Chat/ChatItem/CIMetaView.swift`](../../Shared/Views/Chat/ChatItem/CIMetaView.swift) | [L14](../../Shared/Views/Chat/ChatItem/CIMetaView.swift#L14) |
| Message info | [`Shared/Views/Chat/ChatItemInfoView.swift`](../../Shared/Views/Chat/ChatItemInfoView.swift) | [L13](../../Shared/Views/Chat/ChatItemInfoView.swift#L13) |
| System event | [`Shared/Views/Chat/ChatItem/CIEventView.swift`](../../Shared/Views/Chat/ChatItem/CIEventView.swift) | [L14](../../Shared/Views/Chat/ChatItem/CIEventView.swift#L14) |
| Deleted placeholder | [`Shared/Views/Chat/ChatItem/DeletedItemView.swift`](../../Shared/Views/Chat/ChatItem/DeletedItemView.swift) | [L14](../../Shared/Views/Chat/ChatItem/DeletedItemView.swift#L14) |
| Moderated placeholder | [`Shared/Views/Chat/ChatItem/MarkedDeletedItemView.swift`](../../Shared/Views/Chat/ChatItem/MarkedDeletedItemView.swift) | [L14](../../Shared/Views/Chat/ChatItem/MarkedDeletedItemView.swift#L14) |
| Text content | [`Shared/Views/Chat/ChatItem/MsgContentView.swift`](../../Shared/Views/Chat/ChatItem/MsgContentView.swift) | [L28](../../Shared/Views/Chat/ChatItem/MsgContentView.swift#L28) |
| Group invitation | [`Shared/Views/Chat/ChatItem/CIGroupInvitationView.swift`](../../Shared/Views/Chat/ChatItem/CIGroupInvitationView.swift) | [L14](../../Shared/Views/Chat/ChatItem/CIGroupInvitationView.swift#L14) |
| Feature event | [`Shared/Views/Chat/ChatItem/CIChatFeatureView.swift`](../../Shared/Views/Chat/ChatItem/CIChatFeatureView.swift) | [L14](../../Shared/Views/Chat/ChatItem/CIChatFeatureView.swift#L14) |
| Decryption error | [`Shared/Views/Chat/ChatItem/CIRcvDecryptionError.swift`](../../Shared/Views/Chat/ChatItem/CIRcvDecryptionError.swift) | [L16](../../Shared/Views/Chat/ChatItem/CIRcvDecryptionError.swift#L16) |
| Integrity error | [`Shared/Views/Chat/ChatItem/IntegrityErrorItemView.swift`](../../Shared/Views/Chat/ChatItem/IntegrityErrorItemView.swift) | [L14](../../Shared/Views/Chat/ChatItem/IntegrityErrorItemView.swift#L14) |
| Full-screen media | [`Shared/Views/Chat/ChatItem/FullScreenMediaView.swift`](../../Shared/Views/Chat/ChatItem/FullScreenMediaView.swift) | [L29](../../Shared/Views/Chat/ChatItem/FullScreenMediaView.swift#L29) |
| Animated image | [`Shared/Views/Chat/ChatItem/AnimatedImageView.swift`](../../Shared/Views/Chat/ChatItem/AnimatedImageView.swift) | [L22](../../Shared/Views/Chat/ChatItem/AnimatedImageView.swift#L22) |
| Framed voice | [`Shared/Views/Chat/ChatItem/FramedCIVoiceView.swift`](../../Shared/Views/Chat/ChatItem/FramedCIVoiceView.swift) | [L16](../../Shared/Views/Chat/ChatItem/FramedCIVoiceView.swift#L16) |
| Member contact | [`Shared/Views/Chat/ChatItem/CIMemberCreatedContactView.swift`](../../Shared/Views/Chat/ChatItem/CIMemberCreatedContactView.swift) | [L14](../../Shared/Views/Chat/ChatItem/CIMemberCreatedContactView.swift#L14) |
| Terminal layout | [`Shared/Views/Chat/ChatItem/TerminalItemView.swift`](../../Shared/Views/Chat/ChatItem/TerminalItemView.swift) | [L4](../../Shared/Views/Chat/ChatItem/TerminalItemView.swift#L4) |
| Channel members | [`Shared/Views/Chat/Group/ChannelMembersView.swift`](../../Shared/Views/Chat/Group/ChannelMembersView.swift) | [L12](../../Shared/Views/Chat/Group/ChannelMembersView.swift#L12) |
| Channel relays | [`Shared/Views/Chat/Group/ChannelRelaysView.swift`](../../Shared/Views/Chat/Group/ChannelRelaysView.swift) | [L12](../../Shared/Views/Chat/Group/ChannelRelaysView.swift#L12) |
