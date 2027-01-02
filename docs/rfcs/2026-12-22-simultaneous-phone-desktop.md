# Keep a desktop session open while chatting on the phone

[D42](https://github.com/simplex-chat/simplex-chat/blob/8ab9fdf1c40dc2757977e3ce9272e8b6f12f1e5c/plans/2026-12-14-calls-and-device-link/2-decisions.md#L80-L84) leaves simultaneous chat for a separate contribution. This RFC proposes a first step for Android and one desktop.

## The user problem

I am typing on a linked desktop when a message arrives on my phone. I want to open the notification, reply on the phone, and keep typing on the desktop. Both screens should show my reply once and agree on what I have read.

Today the Android connection screen asks me to disconnect before I can return to my chats. In the proposed device-link plan, [R24](https://github.com/simplex-chat/simplex-chat/blob/8ab9fdf1c40dc2757977e3ce9272e8b6f12f1e5c/plans/2026-12-14-calls-and-device-link/3-spec.md#L456-L459) ends the session when I open a message notification. For devices that support simultaneous chat, I propose keeping that session open. The phone should still show which desktop is connected and offer Disconnect from the session screen and persistent notification.

In [#444](https://github.com/simplex-chat/simplex-chat/issues/444), [a user](https://github.com/simplex-chat/simplex-chat/issues/444#issuecomment-5142185263) describes the interruption even when keeping the phone online is acceptable. The [link v2 discussion](https://github.com/simplex-chat/simplex-chat/issues/444#issuecomment-3077910656) suggests allowing concurrent use of the two interfaces. This proposal addresses that part of the issue. Independent offline devices and the [multi-device profile proposal](https://github.com/simplex-chat/simplex-chat/issues/5518) require different work.

## First change

Keep [R20's limit of one active desktop](https://github.com/simplex-chat/simplex-chat/blob/8ab9fdf1c40dc2757977e3ce9272e8b6f12f1e5c/plans/2026-12-14-calls-and-device-link/3-spec.md#L382-L386). The phone remains the sole owner of the database, messaging agent and connections to messaging servers. The desktop needs a live session to act on that profile.

Start with Android and one desktop. Keep the existing pairing, session lifetime and transport. Leave additional desktops, restart recovery and network discovery for separate decisions. Leave call ownership to Q22, which is still open.

### Opening a message notification

| State when the user taps | Proposed phone behavior |
| --- | --- |
| Both peers support simultaneous chat and the message belongs to the shared profile | Apply the usual app lock, then open the chat. Leave the desktop connected and its draft untouched. |
| The notification belongs to a different profile | Ask the user to disconnect before switching. Cancelling keeps the current profile and session. |
| Either peer lacks support | Keep the existing exclusive flow. With the proposed device link, follow R24. |
| The session ended while the phone was locked | Recheck the profile after unlock and open the chat locally. Never reconnect just because a notification was tapped. |

## How both screens stay current

In the [current controller](../../src/Simplex/Chat/Controller.hs), `toView_` sends an eligible event to the desktop queue or to the local queue. Reading the same queue twice would split the events. Instead, give each screen an independent, bounded queue and select the recipients before writing.

| What happened | What each screen receives |
| --- | --- |
| A contact sends a message | Both receive the event in the same order relative to other shared events. |
| I send, edit, delete, react or mark a chat read | The caller receives its command result. Both screens learn which state changed and refresh from the phone. |
| I open a chat on one screen | The other screen keeps its selected chat, scroll position and unsent draft. |
| A command fails | Only the caller receives the error. |
| A pairing prompt or platform purchase callback arrives | It stays on the phone. |
| A call is answered | Only the device handling the call receives its media signalling. |

On connection, subscribe before reading the initial state. Read the active profile, previews, unread counts and visible items in one transaction. Associate each refresh with its session, profile and revision. Reject late responses from a previous session or profile. If a newer change arrived during a refresh, refresh again. Reconcile by item ID so an optimistic send and its confirmed result cannot create duplicate rows. Reading state must never trigger a new change event.

## Failure cases and privacy

- A stalled desktop must not block the phone. On desktop queue overflow, invalidate the stream, refuse further commands on it and require a fresh snapshot when a session starts again. On local overflow, replace stale updates with a request to refresh.
- Disconnect or unlink must stop new remote commands immediately. Drain or cancel commands already admitted before changing profile. For the first version, require disconnection before switching profiles. A delayed callback from the old session must leave a replacement session alone.
- A linked desktop can see messages while the phone is in use. Make that access visible throughout the session. Opening a notification must still respect the phone's app lock. Keep pairing secrets, local file paths and platform callbacks off the shared event stream.
- Negotiate the capability on both ends. If either peer lacks it, retain today's exclusive session and user experience. A mixed-version pair must be able to connect without upgrading both apps together.

## How to establish that it works

1. Run a real core session with two receivers. Interleave incoming messages with sends, edits, deletes, reactions and read changes from both screens. Compare item IDs, content and unread counts once both screens have processed the events.
2. Pause each reader in turn, force overflow, disconnect during a command, then reconnect. Verify the surviving screen remains responsive and old events cannot reach the new session.
3. Record core responses in the [app fixtures](../../docs/contributing/TESTS.md#app-fixtures). Replay them in app tests for notification taps, stale replies, duplicate suppression and mixed-version fallback. Cover old phone with new desktop and new phone with old desktop. Check the existing iOS flow.
4. Compare idle traffic, battery use and time to converge against exclusive sessions on the same devices, including a large chat and a file transfer. Measure the cost of periodic refresh separately.

## Working prototype and open decisions

A [working Android and Linux prototype](https://github.com/Nicfox77/simplex-chat/blob/91f71d417cf2b77e9fd1f7666c538c493c49a15c/docs/rfcs/2026-11-06-simultaneous-device-ui.md) goes further. It permits several desktops and adds reconnect support. Its matching-version requirement and five-second idle refresh are limitations to address before adoption. The [remote tests](https://github.com/Nicfox77/simplex-chat/blob/91f71d417cf2b77e9fd1f7666c538c493c49a15c/tests/RemoteTests.hs#L317-L341) illustrate the scenarios.

Would the team accept keeping the session open on a phone notification tap when both peers support simultaneous chat? Should the first implementation target the current XRCP session or the device-link work in [#8544](https://github.com/simplex-chat/simplex-chat/pull/8544)?
