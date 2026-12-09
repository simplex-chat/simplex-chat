# Status updates of messages not loaded

## Problem

While messages arrive in an open chat, the list does not follow them,
and older sent messages appear at the bottom out of order.

Run 48255437013 (android-perf, master with KeepChatPosition markers, a burst of 100 received messages):

| Device | Rows drawn after arrival | Lag p50 | Lag max |
|---|---|---|---|
| normal | 14–33 of 100 | 39–108 ms | 7–31 s |
| slowed | 12–13 of 100 | 56–65 s | 75–112 s |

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

## Fix

A status update changes the chat list preview and the loaded items only.

```mermaid
flowchart LR
  E["chatItemsStatusesUpdated"] --> P{"item is the chat's last item"}
  P -->|yes| PV["preview replaced"]
  P -->|no| N1["preview kept"]
  E --> L{"item loaded in the open chat"}
  L -->|yes| R["item replaced, an older status kept as before"]
  L -->|no| N2["nothing added"]
```

Kotlin, `ChatModel.ChatsContext`:

```kotlin
suspend fun updateChatItemStatus(rhId: Long?, cInfo: ChatInfo, cItem: ChatItem) {
  if (cInfo.groupChatScope() == null) {
    val i = getChatIndex(rhId, cInfo.id)
    if (i >= 0 && chats[i].chatItems.lastOrNull()?.id == cItem.id) {
      chats[i] = chats[i].copy(chatItems = arrayListOf(cItem))
    }
  }
  withContext(Dispatchers.Main) {
    if (chatItemBelongsToScope(cInfo, cItem)) replaceLoadedChatItem(cItem)
  }
}
```

- SimpleXAPI.kt:3177 and 3180: `updateChatItemStatus` in place of `upsertChatItem`.
- `replaceLoadedChatItem` keeps `shouldKeepOldSndCIStatus`.

iOS, `ChatModel`:

```swift
func updateChatItemStatus(_ cInfo: ChatInfo, _ cItem: ChatItem) {
    if cInfo.groupChatScope() == nil, let chat = getChat(cInfo.id), chat.chatItems.last?.id == cItem.id {
        chat.chatItems = [cItem]
    }
    if let ciIM = getCIItemsModel(cInfo, cItem), let i = getChatItemIndex(ciIM, cItem) {
        _replaceChatItem(ciIM, at: i, with: cItem)
    }
}
```

- SimpleXAPI.swift:2801: `updateChatItemStatus` in place of `upsertChatItem`.
- The delivery tasks of `messageDelivery` (SimpleXAPI.swift:2803-2815) are unchanged.

A status update processed before the send response of its item is not applied.
The item then shows the status of the response until its next status update.
The response and the events are processed independently:
`sendCmd` (SimpleXAPI.kt:999-1021) and the receiver (SimpleXAPI.kt:845-874).
On master such a status update adds the item, and the response finds it present (ChatModel.kt:645).

## Callers of upsertChatItem

| Caller | Item | Adds | Reason |
|---|---|---|---|
| Kotlin SimpleXAPI.kt:3177, 3180<br>iOS SimpleXAPI.swift:2801<br>`chatItemsStatusesUpdated` | a sent item, often older than the loaded page | never | this fix |
| Kotlin SimpleXAPI.kt:3228, 3238<br>iOS SimpleXAPI.swift:2842<br>`chatItemsDeleted` event | the deleted item, any age | only updates | a message deleted by another member is appended at the bottom as deleted when not loaded; unchanged here |
| Kotlin SimpleXAPI.kt:3831, 3834 `chatItemSimpleUpdate`<br>file events, `receiveFiles`, `cancelFile` | the file's item, any age | only updates (Kotlin) | an older file's progress is appended at the bottom when not loaded; unchanged here |
| iOS SimpleXAPI.swift:3287 `chatItemSimpleUpdate` | the file's item | adds | `rcvFileAccepted` is also an event for files accepted by the notification service (SimpleXAPI.swift:3014), and its notification is shown only for an added item (3287-3290); unchanged |
| Kotlin SimpleXAPI.kt:3871, 3888<br>iOS SimpleXAPI.swift:3347<br>`groupChatItemsDeleted` | taken from the loaded items | only updates | the item is always loaded; unchanged |
| Kotlin ChatView.kt:592, 604, 3484, 3501, 3538<br>iOS ChatView.swift:3002, 3204, 3242<br>deletion by the user | an item the user selected | only updates | the item is loaded; unchanged |
| Kotlin ComposeView.kt:872<br>iOS ComposeView.swift:1689<br>edit, live message | the item being edited | only updates | the item is loaded; unchanged |

`applyChatItemUpdate` (`chatItemUpdated`) already replaces loaded items only and inserts only an item updated as new.

## Tests

Core, tests/ChatTests/Groups.hs, `/status updates recorded for the apps/`:
- alice and bob in a group;
  alice's events recorded by `recordItemEvent` and `recordStatusEvent`, a new recorder as `recordSndFileEvent`;
- bob sends "hi"; alice sends "hello"; the receipt of "hello" is awaited (`snd_rcvd ok complete`);
- written to tests/fixtures/api/updates/group-statuses.json;
- scripts/ci/README.md: the pattern in the list of recordings.

Kotlin desktopTest:
- ChatPositionTest, `statusOfSentRowNotLoadedKeepsTheScreen`:
  scrolled up, the status event of "hello" is replayed;
  the loaded items and the top row's position are unchanged.
  On master "hello" is appended and the list scrolls by 39.
- ChatItemUpdateTest, `statusReplacesLoadedItemAndPreview`:
  with "hello" loaded and the chat's last item, its status is replaced in both.

iOS, ChatItemUpdateTests:
- `testStatusOfItemNotLoadedInsertsNothing`: the items and the preview are unchanged;
  on master the item is inserted and becomes the preview.
- `testStatusReplacesLoadedItemAndPreview`.

## Measurement

android-perf, both devices, two passes each, with the KeepChatPosition markers of ep/keep-position-markers:
- master with the markers against the fix with the markers;
- reported per pass: scrolls by 39 dp, follows to the bottom, rows drawn after arrival, lag p50 and max.
