# Updates of messages not loaded

## Problem

While messages arrive in an open chat, the list does not follow them,
and older sent messages appear at the bottom out of order.

Run 48255437013 (android-perf, master with KeepChatPosition markers, a burst of 100 received messages):

| Device | Rows drawn after arrival | Lag p50 | Lag max |
|---|---|---|---|
| normal | 14–33 of 100 | 39–108 ms | 7–31 s |
| slowed | 12–13 of 100 | 56–65 s | 75–112 s |

Older messages deleted by other members and older files in transfer are appended at the bottom in the same way.

## Cause

- The members send delivery receipts for the user's older messages during the burst.
- The core reports them as `chatItemsStatusesUpdated`;
  its items are sent items only (`SMDSnd`, Subscriber.hs:710, 1215, 4218, 4225, 4233).
- Kotlin: the event calls `upsertChatItem` (SimpleXAPI.kt:3171-3183).
  An item that is not loaded is appended as the newest row (`addToChatItems`, ChatModel.kt:716-720).
- KeepChatPosition takes an appended sent item for the user's new message.
  Away from the bottom it scrolls by 39 dp, which cancels the scroll that follows received messages.
- Per burst: 63–74 such scrolls on the normal device, 79–94 on the slowed device.
- iOS: the same path, SimpleXAPI.swift:2796-2802.
  `_upsertChatItem` inserts the item at the bottom (ChatModel.swift:875-885).
  With the chat open and the item not loaded, the chat list preview is also set to that item (ChatModel.swift:801).
- `upsertChatItem` also handles the `chatItemsDeleted` event and the file events, with the same append.

## Fix

`upsertChatItem` adds an item that is not loaded only when the item belongs at the end:
- the newest page is loaded: `lastItemsLoaded`;
- the item is after the newest loaded item, in the order of the chat's pages.

| Chat | Order of pages (Store/Messages.hs:1608-1623) |
|---|---|
| group | `item_ts`, then `chat_item_id` |
| direct, notes | `created_at`, then `chat_item_id` |

The live message placeholder is not compared.

```mermaid
flowchart LR
  U["upsertChatItem"] --> L{"item loaded"}
  L -->|yes| R["item replaced, an older status kept as before"]
  L -->|no| E{"newest page loaded and item after the newest loaded item"}
  E -->|yes| A["item added at the end"]
  E -->|no| N["nothing added"]
```

Kotlin:

```kotlin
// ChatModel.ChatsContext.upsertChatItem
if (chatItemBelongsToScope(cInfo, cItem) && !replaceLoadedChatItem(cItem) && belongsAtTheEnd(cInfo, cItem)) {

// ChatModel.ChatsContext
private fun belongsAtTheEnd(cInfo: ChatInfo, cItem: ChatItem): Boolean {
  val newest = chatItems.value.lastOrNull { !it.isLiveDummy } ?: return lastItemsLoaded(this)
  val (ts, newestTs) = if (cInfo.chatType == ChatType.Group) cItem.meta.itemTs to newest.meta.itemTs else cItem.meta.createdAt to newest.meta.createdAt
  return lastItemsLoaded(this) && (ts > newestTs || ts == newestTs && cItem.id > newest.id)
}
```

- ChatView.kt:2559 `lastItemsLoaded`: `private` removed, so that ChatModel.kt calls it.

iOS:

```swift
// ChatModel.upsertChatItem, the preview of an open chat (line 801)
if pItem.id == cItem.id || (chatId == cInfo.id && im.reversedChatItems.first(where: { $0.id == cItem.id }) == nil && im.belongsAtTheEnd(cInfo, cItem)) {
// ChatModel.upsertChatItem, the current scope (line 816)
if let ciIM = getCIItemsModel(cInfo, cItem), getChatItemIndex(ciIM, cItem) != nil || ciIM.belongsAtTheEnd(cInfo, cItem) {

// ItemsModel
func belongsAtTheEnd(_ cInfo: ChatInfo, _ cItem: ChatItem) -> Bool {
    guard lastItemsLoaded else { return false }
    guard let newest = reversedChatItems.first(where: { !$0.isLiveDummy }) else { return true }
    return cInfo.chatType == .group
        ? (cItem.meta.itemTs, cItem.id) > (newest.meta.itemTs, newest.id)
        : (cItem.meta.createdAt, cItem.id) > (newest.meta.createdAt, newest.id)
}
```

`addChatItem` and `applyChatItemUpdate` are unchanged: a new item and an item updated as new are added as before.

A status update processed before the send response of its item adds the item with that status, as on master.
The response then keeps that status:
Kotlin `addChatItem` finds the item present (ChatModel.kt:645);
iOS `_replaceChatItem` keeps a sent or received status over `sndNew`
(`shouldKeepOldSndCIStatus`, ChatTypes.swift:4763-4772).

## Callers of upsertChatItem

| Caller | Item | Result |
|---|---|---|
| Kotlin SimpleXAPI.kt:3177, 3180<br>iOS SimpleXAPI.swift:2801<br>`chatItemsStatusesUpdated` | a sent item | added only at the end: an older one is no longer appended |
| Kotlin SimpleXAPI.kt:3228, 3238<br>iOS SimpleXAPI.swift:2842<br>`chatItemsDeleted` event | the item deleted by another member | added only at the end: an older one is no longer appended as deleted |
| Kotlin SimpleXAPI.kt:3831, 3834<br>iOS SimpleXAPI.swift:3287<br>`chatItemSimpleUpdate`: file events, `receiveFiles`, `cancelFile` | the file's item | added only at the end: an older file's progress is no longer appended |
| iOS SimpleXAPI.swift:3014-3015<br>`rcvFileAccepted` event | an item first seen by the app: its file was accepted by the notification service | added, and notified (3287-3290), when it is after the newest loaded item of the newest page |
| Kotlin SimpleXAPI.kt:3871, 3888<br>iOS SimpleXAPI.swift:3347<br>`groupChatItemsDeleted` | taken from the loaded items | replaced; unchanged |
| Kotlin ChatView.kt:592, 604, 3484, 3501, 3538<br>iOS ChatView.swift:3002, 3204, 3242<br>deletion by the user | an item the user selected | replaced; unchanged |
| Kotlin ComposeView.kt:872<br>iOS ComposeView.swift:1689<br>edit, live message | the item being edited | replaced; unchanged |

## Tests

Core, tests/ChatTests/Groups.hs, `/updates recorded for the apps/`:
- alice and bob in a group;
  alice's events recorded by `recordItemEvent` and `recordUpdateEvent`,
  a new recorder of `chatItemsStatusesUpdated` and `chatItemsDeleted`, as `recordSndFileEvent`;
- bob sends "hi";
- alice sends "hello" by `apiFixture`,
  which writes the send response to tests/fixtures/api/updates/group-statuses-sent.json;
- the receipt of "hello" is awaited (`snd_rcvd ok complete`);
- bob deletes "hi" for everyone, and alice's item is marked deleted;
- the events are written to tests/fixtures/api/updates/group-statuses.json;
- scripts/ci/README.md: the pattern in the list of recordings.

Kotlin desktopTest; the loaded items are newer than the recorded ones unless stated:
- ChatPositionTest, `olderSentRowStatusKeepsTheScreen`:
  scrolled up, the status event of "hello" is replayed;
  the loaded items and the top row's position are unchanged.
  On master "hello" is appended and the list scrolls by 39.
- ChatItemUpdateTest:
  - `statusOfOlderItemInsertsNothing`: the items and the preview are unchanged; on master "hello" is appended;
  - `statusWithNewestPageNotLoadedInsertsNothing`: "hi" loaded with a split after it; on master "hello" is appended;
  - `statusBeforeSendResponseShowsTheStatus`: "hi" loaded;
    the status event of "hello", then the recorded send response;
    "hello" is shown once, with the received status;
  - `statusReplacesLoadedItemAndPreview`: "hello" loaded and the chat's last item; its status is replaced in both;
  - `deletionOfOlderItemInsertsNothing`: the `chatItemsDeleted` event of "hi"; on master "hi" is appended as deleted;
  - `fileEventOfOlderItemInsertsNothing`: files/upload-complete.json; on master the file's item is appended.

iOS, ChatItemUpdateTests and FileUploadTests: the same six cases without the screen position.

## Measurement

android-perf, both devices, two passes each, with the KeepChatPosition markers of ep/keep-position-markers:
- master with the markers against the fix with the markers;
- reported per pass: scrolls by 39 dp, follows to the bottom, rows drawn after arrival, lag p50 and max.
