# The chat stays in place, LIVE beside the time, the bell for unread: decisions

The owner's decisions, each with the owner's words it is based on. They were made in the SimpleX group of the Claude Code session "cc" (items), and as answers to the questions of the plan's review pages: Q1 to Q7 on 2026-12-06, Q9 to Q12 on 2026-12-07. The request, item 37863:

> "ok. we need to send a subagent to stop screen jumping when new messages arrive. Users complained about it for ages, and it was like a feature, but everybody thinks it's a bug. Now, with jumping live messages it is horrible, and prevents text selection in messages on top.
>
> I also propose to put LIVE in flat layout to rhe right of time. Also, why bell stays there next to time? the idea was to show bell instead of unread circle, not to keep it forever there, at least that's how we use it everywhere. Why it stays in message? and also I assume in addition to circle? this consequences of priority and as new work need to be fixed. To summarize:
>
> - no jumping as new messages arrive or change size below the screen
> - LIVE to the right of time, so it doesn't use height in flat - also would reduce jumping
> - bell replaces circle for important, not in addition to circle. This is how it works in the list, right?"

## Position of the chat

### D1 (Q2). The screen stays still after changes below it
- Decision: when the chat is not at the bottom (D4), the screen stays still after every change below it: new messages, live growth, edits, a live message ending, messages moved down, reactions, images and files loading. After a change of a message on the screen, only the messages below it move.
- Date: 2026-12-06
- Place: item 37863; the answer to Q2
- Words: "no jumping as new messages arrive or change size below the screen"; "it was like a feature, but everybody thinks it's a bug". Q2, option A: "Every change below the screen (new messages, live growth, edits, a live message ending, messages moved down, reactions, images and files loading) keeps the screen still; a message on the screen that changes moves only the messages below it."
- Shapes: R1

### D4 (Q1). At the bottom, the chat follows new messages
- Decision: at the bottom, the chat follows new messages. At the bottom is today's rule: the newest or the second newest message is the lowest one visible. While text is being selected, the chat does not move. When the selection stops, the chat can move again if it is at the bottom.
- Date: 2026-12-06
- Place: the answer to Q1; item 38455
- Words: Q1, option B, note: "only not move while selecting. When selection stopped, it can move again if in the bottom. I was only talking about scrolling when bottom item is not in view (or not close - propose the rule)." Item 38455, to "Is today's rule right for "at the bottom"? Under it, the newest or second-newest message is the lowest one visible, and only then does the chat follow new messages.": "yes"
- Shapes: R1, R2

### D6 (Q9). At the bottom is today's rule only
- Decision: at the bottom is today's rule only (D4), also when the newest message is taller than the screen: the text of a long answer moves up as the answer is written.
- Date: 2026-12-07
- Place: the answer to Q9
- Words: Q9, option B: "Today's rule only." Note: "edge case, can stay as it is (which I assume today rule is)"
- Shapes: R2

### D7 (Q10). At the bottom, several new messages and moved messages are followed
- Decision: at the bottom, the chat follows several new messages at once and a message moved down, as one new message.
- Date: 2026-12-07
- Place: the answer to Q10
- Words: Q10, option A: "Follow them as one new message." Note: "yes, today's situation is a bug - you mean if several messages are added they can not shift the screen up while "at bottom"?"
- Shapes: R2

### D8 (Q11). When the selection stops, the chat scrolls to the newest message once
- Decision: when the selection stops, the chat scrolls to the newest message once, if it was at the bottom as the first message arrived during the selection and was not scrolled up meanwhile.
- Date: 2026-12-07
- Place: the answer to Q11
- Words: Q11, option A: "Scroll to the newest message once at the stop, when you were at the bottom as the first message arrived and didn't scroll up meanwhile." Note: "yes, while dragging, the scrolling is delayed, but it catches up when you release the mouse (so selection can scroll up). My interpretation of "selecting" is "dragging mouse", not "something is selected" - is it what you mean too?"
- Shapes: R2

### D9 (Q12). Selecting is the drag of the mouse
- Decision: on desktop, text is being selected while the mouse is dragged. The chat moves again when the drag ends; text that stays selected after the drag moves with the chat.
- Date: 2026-12-07
- Place: the answers to Q11 and Q12
- Words: Q12, option B: "Move again when the drag ends." Note: "aha, no, you had different recommendation. Selected text obv sshould move while at bottom, it was only disruptive while dragging." Q11, note: "My interpretation of "selecting" is "dragging mouse", not "something is selected""
- Shapes: R2

### D5 (Q6). Sending is unchanged
- Decision: when the member sends a message, the chat scrolls as today.
- Date: 2026-12-06
- Place: the answer to Q6
- Words: "Neither. When sending, the chat scrolls as now, to signal that sending happened."; "NOTHING should change when sending."
- Shapes: R10

## Live messages

### D2 (Q4, Q7). LIVE left of the time in the flat layout
- Decision: in the flat layout, LIVE is drawn left of the time, in the size and colour of the time, on the line of the time. In a live row whose time is hidden, LIVE is drawn alone at the row end.
- Date: 2026-12-06
- Place: item 37863; the answers to Q4 and Q7
- Words: "I also propose to put LIVE in flat layout to rhe right of time"; "LIVE to the right of time, so it doesn't use height in flat - also would reduce jumping". Q4, option A, LIVE in the size and colour of the time, note: "Why to the right of time, when I said several times that it should be to the left of time?" Q7, option A: LIVE alone at the row end when the time is hidden.
- Shapes: R4, R8

## Important messages

### D3 (Q3, Q5). The bell is drawn in the unread circle's place
- Decision: the bell is drawn in the place of the unread circle of a received important message: blue while unread, gray (the secondary colour) once read. The blue circle of a received normal message while it is unread, and nothing once it is read, stay as today. The delivery ticks of a sent message are drawn there, without the bell. The bell beside the time is removed. In flat rows, the bell is hidden with the time, as the circle. The chat list and the tag list are unchanged.
- Date: 2026-12-06
- Place: item 37863; the answers to Q3 and Q5; items 38347, 38395, 38399
- Words: "the idea was to show bell instead of unread circle, not to keep it forever there, at least that's how we use it everywhere"; "bell replaces circle for important, not in addition to circle". Q3, option A, note: "sent messages should not have bell at all."; "It only marks unread important messages. Sent can't be unread. So bell on messages should behave _exactly_ as blue circle, and used in place of circle, not in addition to it." Q5, option B, note: "Bell never was supposed to mean important on its own, it means "important AND unread"."; "it simply should behave as circle, and be in the same place as circle, but instead of circle. One IF." Item 38347: "yes, but chat list and tag list only show it on unread, right?" Item 38395: "That it's present in meta doesn't mean it should be present on message". Item 38399: "ok, maybe there is value in not completely hiding bell but making it gray when read then - what do you think? circle disappears, blue bell becomes gray. I am only annoyed that it 1) stays blue 2) has its own location"
- Shapes: R5, R6
