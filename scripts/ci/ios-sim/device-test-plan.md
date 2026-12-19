# Device test plan: Read more and the full-screen view

The app as the scripted smoke test leaves it: the profile "citester", without conversations.
The cases run in the order of the table and build on each other.

## Setup

- **The group:** "Compose" → "Create group".
  - `ui tap-value "Enter group name…"`, type `read more` and check the value.
  - Tap "Create group", then "Skip" if it shows.
  - Open the group's chat if it is not open.
- **The long message:** the 30 lines `line 1` to `line 30`, a newline after each but the last.
  Put it on the clipboard with one `ui clipboard` call; its argument is these 30 lines in one quoted string.
- **Sending it:**
  - tap the message field at the bottom (in `ui tree`: the text view next to the send button);
  - long-press it and tap "Paste";
  - tap the send button at the right end of the field.
- **"Read more" is a text of its own,** below the message's text, which ends with the time's transparent copy.
  `ui find "Read more"` gives its frame; tap at its left edge + 30 and its vertical centre with `ui tap-xy`.
- **The message's text is laid out whole and clipped,** so `ui find` may give the frame of its whole text.
  Judge the shown lines from a screenshot.
- **The message menu:** long-press the message's text.
  - `ui find "line 2"` gives the frame of the message's text;
  - long-press its centre with `ui long-press`.

| ID | Do | Expect |
|----|----|--------|
| RM1 | Create the group; send the long message | "line 1" to "line 16", the last fading; "Read more" below |
| RM1 | Look at the line of "Read more" | The time is its last element; "line 17" is not shown |
| RM2 | Note the y of `ui find "line 1"`; tap "Read more" | "line 1" to "line 30"; "Read more" is gone |
| RM2 | Look at the message again | Its text's top at the same y, within 2 points |
| RM3 | Open the message menu; tap "Full screen" | A screen "Sent message": "line 1" to "line 30" |
| RM3 | Look at the top right of the screen | A copy button |
| RM4 | Tap the copy button, then swipe the screen down | The chat of "read more" again, with the message as in RM2 |
| RM5 | Go back to the chat list and open "read more" again | Folded again: "Read more" shows, "line 17" does not |
| RM6 | Send `short`; long-press it | Its menu has "Copy" and no "Full screen" |
