# Read more for long messages: open questions

Paths as in [1-people.md](1-people.md). Each question starts with what master does today; the recommended option is first. Answered in [2-decisions.md](2-decisions.md): Q1 in D3, Q3 in D5. Q2 is replaced by Q6, and Q4 by Q5.

## Q5. The controls of a folded message

Today: messages are never folded (Kotlin `views/chat/item/FramedItemView.kt:488-532`; iOS `Shared/Views/Chat/ChatItem/FramedItemView.swift:422-458`). "Read more" is drawn only after a profile description, as a link (Kotlin `views/chat/ChatInfoView.kt:795-812`; iOS `Shared/Views/Chat/ChatItem/MsgContentView.swift:528-548`). A Markdown file is opened on a screen of its own, with a copy button in its bar (Kotlin `views/chat/item/MarkdownFileView.kt:85-111, 163-194`; iOS `Shared/Views/Chat/ChatItem/MarkdownFileView.swift:199-249`).

The situation: a long log or a long answer in a chat. People want to skim it, read all of it, copy it, or read its Markdown comfortably.

Decided: the fold shows the first 16 lines (D2), the 16th ending with "…" when the cut falls inside a line (D5); the control is on a line of its own below them, in the style of links, with the time on that line (D3); the default control shows the message in place (D4); a full-screen view with Copy is a second control, an icon, never the default (D6).

Open: the controls on the fold line; whether a tap shows the whole message or a part of it; how an extended message is folded again; where the full-screen icon is. Mockup [1-08](images/1-08-controls.svg): a row for each option, folded and after a tap on its first control, in both apps; the recommended option at full size in [1-07](images/1-07-in-place.svg).

| Option | What people get |
|---|---|
| A. "▼ More" and "↕ View" on the fold line, as in the owner's sketch. "▼ More" shows the whole message; at its end, "▲ Less" folds it again and "↕ View" opens the full-screen view. | Skim: the first 16 lines. Read all: one tap, in place. Copy: the message menu, or Copy in the full-screen view. Markdown: "↕ View". Both controls are where the fold ends, and after reading, at the end, where the reader is. |
| A′. As A, with "↕ View" first, the owner's second order. | As A, with the second option first, where the eye lands after the text. |
| B. "Read more", and a "↕" icon beside the time, on folded and extended messages. "Read more" shows the whole message; it is folded again when the chat is opened again. | The decided "Read more" stays. The icon has no word. An extended message cannot be folded again until the chat is opened again. |
| C. "▼ 16 more lines" and "↕ View": each tap shows 16 more lines; "▲ Less" when all are shown. | The chat grows by less than a screen at each tap. A message at today's limit takes about 29 taps, so "↕ View" is the way to read all of it. |
| D. "Read more", and a "↕" icon at the top right of the bubble, on folded and extended messages; "Show less" at the end of an extended message. | The full-screen view is opened from the top of a long extended message, without scrolling to its end. The first line is shortened to leave room for the icon. |
| E. "▼ More" shows the message in a box one screen tall, scrolled inside the bubble; "▲ Less" and "↕ View" below the box. | The chat grows by one screen at most. The message is scrolled inside the bubble while the chat is scrolled around it. |

Recommendation: A.

## Q6. Where the full-screen view is shown on desktop

Today: a whole text is shown on two screens. The profile description is shown on a screen of its own, without Copy; on desktop in the right panel, 388 dp wide (Kotlin `views/chat/item/TextItemView.kt:75-96`, `App.kt:448-453`, `ui/theme/Theme.kt:667`). A Markdown file is shown on a screen with a copy button in its bar; on desktop over the chat (Kotlin `views/chat/item/MarkdownFileView.kt:85-111`, `App.kt:445-447`). On Android both are full screen (`views/helpers/ModalView.kt:266-269`); on iOS both are sheets (`Shared/Views/Chat/ChatItem/MsgContentView.swift:457-482`, `Shared/Views/Chat/ChatItem/MarkdownFileView.swift:199-249`).

Decided: a full-screen view with the whole message and Copy, opened by its own control (D6).

In both options: titled "Received message", "Sent message" or "Saved message", the titles of item info (Kotlin `views/chat/ChatItemInfoView.kt:258`); the message drawn as in the chat; in the bar, the copy icon of the Markdown file viewer, where the wireframe of Q9 shows the word "Copy"; on Android full screen, on iOS a sheet. Mockup [1-04](images/1-04-viewer.svg).

| Option | What people get |
|---|---|
| A. On desktop over the chat, as a Markdown file. Mockup [1-05](images/1-05-viewer-desktop.svg), top. | The text is as wide as the chat, at least 590 dp (`ui/theme/Theme.kt:666`). The chat is hidden until the view is closed. |
| B. On desktop in the right panel, as the profile description and item info. Mockup [1-05](images/1-05-viewer-desktop.svg), bottom. | The chat is shown beside the text. The text is 388 dp wide, so a long message is wrapped into more lines than over the chat. |

Recommendation: A.
