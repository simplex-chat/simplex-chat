# Read more for long messages: open questions

Paths as in [1-people.md](1-people.md). Each question starts with what master does today; the recommended option is first.

## Q1. The end of the fold

Today: "Read more" is drawn only after a profile description: its first line, up to 100 characters, then "…" and "Read more" on the same line, in the style of links: link colour, underlined (Kotlin `views/chat/ChatInfoView.kt:795-812`, `model/ChatModel.kt:5531, 5540`; iOS `Shared/Views/Chat/ChatItem/MsgContentView.swift:528-548, 797-819`). In a message, the time is drawn at the end of its last line.

Decided: a long message is shown as its first 16 lines and "Read more" (D2). In the wireframe of that decision, "Read more" is drawn on a line of its own below the text.

| Option | What people get |
|---|---|
| A. "Read more" on a line of its own below the 16th line, in the style of links, as after a profile description; the time on that line. Mockup [1-02](images/1-02-fold-options.svg), column A. | The same "Read more" as in profiles. The 16th line is cut without a mark. |
| B. As A, without the underline, as in the wireframe. Mockup [1-02](images/1-02-fold-options.svg), column B. | The look of the wireframe, unlike every other link in messages. |
| C. "…" and "Read more" at the end of the 16th line, as after a profile description. Mockup [1-02](images/1-02-fold-options.svg), column C. | The cut is marked with "…". One line less only when the 16th line is short; otherwise the time, or "Read more" with it, is drawn on the line below, as in the mockup. |

Recommendation: A.

## Q2. Where the viewer is shown on desktop

Today: a whole text is shown on two screens. The profile description is shown on a screen of its own, titled "Description", without Copy; on desktop in the right panel, 388 dp wide (Kotlin `views/chat/item/TextItemView.kt:75-96`, `App.kt:448-453`, `ui/theme/Theme.kt:667`; iOS a sheet, `Shared/Views/Chat/ChatItem/MsgContentView.swift:457-482`). A Markdown file is shown on a screen titled with the file name, with a copy button in its bar; on desktop over the chat (Kotlin `views/chat/item/MarkdownFileView.kt:85-111, 163-194`, `App.kt:445-447`; iOS a sheet, `Shared/Views/Chat/ChatItem/MarkdownFileView.swift:199-249`). On Android both are full screen (`views/helpers/ModalView.kt:266-269`). In item info, the text is shown only for an edited message, as its versions (Kotlin `views/chat/ChatItemInfoView.kt:325-343`; iOS `Shared/Views/Chat/ChatItemInfoView.swift:255-266`; core `src/Simplex/Chat/Store/Messages.hs:2641-2646`), so item info is not used as the viewer.

Decided: a viewer with the whole message and Copy (D2). In the wireframe of that decision, the viewer is titled "Received message", with Copy at the right of its bar.

In both options: a screen titled "Received message", "Sent message" or "Saved message", the titles of item info (Kotlin `views/chat/ChatItemInfoView.kt:258`); the message drawn as in the chat, with its links and formatting; in the bar, the copy icon of the Markdown file viewer, where the wireframe shows the word "Copy". On Android it is full screen, on iOS a sheet. Mockup [1-04](images/1-04-viewer.svg).

| Option | What people get |
|---|---|
| A. On desktop over the chat, as a Markdown file. Mockup [1-05](images/1-05-viewer-desktop.svg), top. | The text is as wide as the chat, at least 590 dp (`ui/theme/Theme.kt:666`). The chat is hidden until the viewer is closed. |
| B. On desktop in the right panel, as the profile description and item info. Mockup [1-05](images/1-05-viewer-desktop.svg), bottom. | The chat is shown beside the text. The text is 388 dp wide, so a long message is wrapped into more lines than over the chat. |

Recommendation: A.
