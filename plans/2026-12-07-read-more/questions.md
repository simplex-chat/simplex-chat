# Read more for long messages: open questions

Paths as in [1-people.md](1-people.md). Each question starts with what master does today; the recommended option is first. Q1 is answered in [2-decisions.md](2-decisions.md) (D3); Q2 is replaced by Q4.

## Q3. The mark of the cut

Today: the teaser of a profile description ends with "…" both when its first line is cut and when the first line is whole and more lines follow (Kotlin `views/chat/ChatInfoView.kt:805`; iOS `Shared/Views/Chat/ChatItem/MsgContentView.swift:534`).

The owner, on Q1: "the problem is that you can avoid ... if the line is complete. But you can have a very very long line that would wrap 100 lines, rigth? what do you propose then?"

Decided: a line is 32 characters on phones and 80 on desktop (D2), so a long line wrapped over many lines counts as many lines, and a message of one such line is folded after its first 16 lines. "Read more" is on a line of its own below them (D3).

| Option | What people get |
|---|---|
| A. "…" at the end of the 16th line only when the cut falls inside a line; "Read more" on its own line below, as decided. Mockup [1-06](images/1-06-cut-mark.svg), column A. | A cut inside a line is marked. A message cut after a whole line ends as it is, as in [1-02](images/1-02-fold-options.svg), column A. |
| B. No mark. Mockup [1-06](images/1-06-cut-mark.svg), column B. | The 16th line can be cut in the middle of a sentence; the rest of the text is signalled only by "Read more" below it. |

Recommendation: A.

## Q4. What a tap on "Read more" does

Today: messages are never folded. A tap on "Read more" after a profile description shows the whole description on a screen of its own (Kotlin `views/chat/item/TextItemView.kt:75-96`; iOS `Shared/Views/Chat/ChatItem/MsgContentView.swift:441-443, 457-482`). Copy of a message is in its menu (Kotlin `views/chat/item/ChatItemView.kt:450-455`; iOS `Shared/Views/Chat/ChatView.swift:2671-2684`).

Decided: "A tap opens a viewer with the whole message and Copy" (D2). The owner, on the viewer: "sorry, what's the viewer? I assumed message would extend right in the chat."

| Option | What people get |
|---|---|
| A. The whole message is shown in place in the chat until the chat is closed. Mockup [1-07](images/1-07-in-place.svg), column A. | The message is read where it is, without another screen; Copy is in the message menu, as now. Until the chat is closed, the message is drawn at its whole length: about 15 screens of a phone at today's limit. |
| B. As A, with "Show less" at its end, which folds the message again. Mockup [1-07](images/1-07-in-place.svg), column B. | The message can also be folded again, from its end. |
| C. The viewer of the Q9 wireframe: a screen with the whole message and Copy, titled "Received message", "Sent message" or "Saved message"; on desktop over the chat or in the right panel. Mockups [1-04](images/1-04-viewer.svg) and [1-05](images/1-05-viewer-desktop.svg). | Another screen; the chat is unchanged when the viewer is closed. On desktop, where it is shown is asked again. |

Recommendation: A.
