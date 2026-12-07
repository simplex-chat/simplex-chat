# The chat stays in place, LIVE beside the time, the bell for unread: open questions

Q1 to Q7 are answered, each in a decision of [2-decisions.md](2-decisions.md): Q1 in D4, Q2 in D1, Q3 and Q5 in D3, Q4 and Q7 in D2, Q6 in D5; the rule for "at the bottom" was approved in item 38455 (D4). Q8, on live messages that end in a code block, is withdrawn: a rule outside the request was proposed in it.

Q9 to Q12 are open. Each is about the chat at the bottom (D4); D1 keeps the screen still after every change below it when the chat is not at the bottom.

## Q9. A newest message taller than the screen

- Open: by today's rule (D4), the chat is at the bottom while any part of the newest message is the lowest one visible. A live answer taller than the screen, read from its top, grows below the screen, and each growth moves the text being read up, on all platforms.
- A (recommended): at the bottom also requires the lower edge of the newest message to be on the screen, or less than one line of text below it; otherwise the top message on the screen stays in place. A long answer read from its top stays still while it is written; once its end is on the screen, the chat follows it.
- B: today's rule only. The text of a long answer moves up as the answer is written.

## Q10. Messages moved down and several new messages at once, at the bottom

- Open: D4 states that the chat follows new messages. The plan also follows a message moved down ("updated as new") and several new messages in one update. Today Android and desktop scroll to one new message, scroll 39 dp after two and do not scroll after more or after a message moved down; iOS follows a message moved down and scrolls only 34 pt after three or more new messages in one update.
- A (recommended): follow them, as one new message. At the bottom, the newest message stays in view, also when a board or a card of the Claude Code plugin moves down.
- B: as today on each platform. Three or more new messages at once, and on Android and desktop a message moved down, may end below the screen.

## Q11. When the selection stops, after changes during it

- Open: D4 states that the chat can move again when the selection stops, if it is at the bottom. While text is being selected, new messages below keep the screen still, so the newest message is no longer the lowest one visible when the selection stops. The plan scrolls to the newest message once at the stop when the chat was at the bottom at the first change during the selection and was not scrolled up during it.
- A (recommended): as planned. The chat returns to the newest message after a selection made at the bottom; a selection that scrolled up keeps its place, and a selection without a change does not scroll.
- B: the chat moves again only when the newest message is the lowest one visible at the stop. After a change during the selection, the chat stays where it is until the member scrolls down.

## Q12. Text still selected after the drag (desktop)

- Open: the chat moves again when the drag of a selection ends. The text stays selected after the drag, and only then is the Copy button shown; the scroll at the stop and each later new message at the bottom move the selected text with its Copy button, and the button is hidden once the message where the selection ends leaves the screen.
- A (recommended): the chat does not move while text is selected, until the selection is cleared by a click, by the Copy button or by switching the chat; then the chat moves again, as in Q11.
- B: as planned: the chat moves again when the drag ends. To copy, the member uses Ctrl+C or scrolls back to the selection.
