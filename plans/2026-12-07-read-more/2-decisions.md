# Read more for long messages: decisions

The owner's decisions, each with its date and place.

Some were made for the plan of long messages:
- that plan is `plans/2026-12-05-message-parts/2-decisions.md` on the branch `ep/message-parts`
  of `evgeny-simplex/simplex-chat`, and it is not built (D13);
- decisions here record its decisions:
  - D1 its D15;
  - D2 its D21;
  - D10 its D51 and D53;
  - D11 its D37 and D53;
  - D12 its D46;
  - D14 its D53.

## Scope

### D13. Apps only
- Decision: Read more and the full-screen view are built in the apps, without changes to the core.
  Long messages, sent in parts, are not built.
- Date: 2026-12-13
- Place: the SimpleX group of the Claude Code session.
- Shapes:
  - P1, R1 to R8;
  - part 1 section 6;
  - part 3.
- Note: it replaces the decision of the plan of long messages (its D37):
  - the core folds long texts;
  - "Read more" and the full-screen view load the whole text from the core.

### D17 (Q12). The types confirmed
- Decision: the types and signatures of section 1 of part 3 are confirmed, in both apps.
  The code follows them.
- Date: 2026-12-13
- Place: the decision page of this plan, Q12, option A.
- Shapes: part 3

## The fold

### D1. Read more
- Decision: long messages are folded in the chat, against abuse.
- Date: 2026-12-06
- Place: the SimpleX group of the Claude Code session; D15 of the plan of long messages.
- Shapes: P1, R1, R2, R3

### D2. Thresholds
- Decision:
  - a message over 24 lines is folded to its first 16 lines;
  - a line counts as 32 characters on phones and 80 on desktop;
  - in the terminal layout, a message over 500 lines is folded to its first 400;
  - these places use the first 1,000 characters of a message:
    - chat previews;
    - quotes;
    - the compose context;
    - notifications;
  - a live message is folded while it is updated;
  - the numbers are adjusted after a trial.
- Date: 2026-12-06
- Place: the SimpleX group of the Claude Code session.
  It is option A of Q9 of the plan of long messages, recorded there as D21.
- Shapes: P1, P2, R1, R4
- Note: option A also proposed a viewer for the whole message.
  The viewer was the plan author's proposal, and D4 and D6 replace it.
- Note: later decisions replace parts of it:
  - the numbers of the terminal layout are replaced by D12;
  - silent messages have their own numbers (D10);
  - the 1,000 characters are replaced by D15: those places stay as they are;
  - lines are the lines drawn, not 32 or 80 characters (D23).

### D3 (Q1). The control on a line of its own
- Decision: the control of the fold is drawn on a line of its own below the 16th line.
  It has the style of links, as "Read more" after a profile description. The time is on that line.
- Date: 2026-12-07
- Place: the decision page of this plan, Q1, option A.
- Shapes: R1, R2
- Note: the control on that line is "Read more" (D7).

### D15 (Q10). Changes of part 1 confirmed
- Decision:
  - these places stay as they are, without a cut to 1,000 characters:
    - chat previews;
    - quotes;
    - the compose context;
    - notifications;
  - lines are counted as drawn:
    - a line of a code block or a table row counts as one line;
    - a link counts as its shown text;
  - item info has no expand icon;
  - on desktop, a drag selection copies a folded message as it is shown, up to "…".
- Date: 2026-12-13
- Place: the decision page of this plan, Q10, option A.
- Shapes: R1, R8, part 1 section 3
- Note: R5, the cut to 1,000 characters of D2, is removed.
- Note: D23 replaces the counting of lines and the copy up to "…": a drag selection copies the hidden part too.

### D5 (Q3). The mark of the cut
- Decision: the 16th line ends with "…" only when the cut falls inside a line.
  A long line wrapped over many lines counts as many lines, of 32 or 80 characters each.
  So a message of one such line is folded.
- Date: 2026-12-07
- Place: the SimpleX group of the Claude Code session, item 40725; Q3, option A.
- Shapes: R1, R2
- Note: D23 replaces it: the last shown line fades, and no "…" is added.

### D10. Silent messages fold to 4 lines
- Decision: a message sent without notification, silent, is folded when it has over 8 lines, to its first 4.
  Normal and high-priority messages are folded over 24 lines to 16.
- Date: 2026-12-12; the 4 lines restated on 2026-12-13.
- Place:
  - the SimpleX group of the Claude Code session (D51 of the plan of long messages);
  - the decision page of that plan, Q31, option B (its D53);
  - the SimpleX group of the session on 2026-12-13.
- Shapes: R7
- Note: agents' messages in Claude Code sessions are sent silent.

### D19 (Q14). The typing dots of a folded live message
- Decision: a folded live message draws its typing dots at the end of its last shown line,
  before "Read more" on its own line.
  An unfolded live message draws them at the end of its text.
- Date: 2026-12-13
- Place: the decision page of this plan, a note on Q14, without an option.
- Shapes: R4, part 1 section 3
- Note: D23 replaces it: the dots of a folded live message follow "Read more".

### D12. The terminal layout folds as the classic one
- Decision: the terminal layout folds messages at the same numbers as the classic layout.
  A message of up to 500 lines is no longer shown whole there.
- Date: 2026-12-08
- Place: the SimpleX group of the Claude Code session, on line 1 of Q31 of the plan of long messages (its D46).
- Shapes: R2
- Note: it replaces the 500 and 400 lines of D2.

### D23. The fold clips the text as drawn
- Decision: the text of a message is laid out whole.
  When it is taller than 24 of its lines, 8 for a silent message, the height of its first 16 lines is shown, 4 silent.
  The last shown line fades out, and "Read more" follows on a line of its own, with the time.
  The text is not cut, and no "…" is added.
- Date: 2026-12-14
- Place: the SimpleX group of the Claude Code session, option A of the simpler fold.
- Shapes: R1, R2, R4, R7, R8, part 1 section 3
- Note: what changes for users:
  - the last shown line fades, in place of "…" (D5);
  - lines are the lines drawn, so wide screens fold later (D2, D15);
  - a heading or a code block can be clipped across its middle;
  - the typing dots of a folded live message follow "Read more" (D19);
  - on desktop, a drag selection copies the hidden part too (D15).
- Note: it replaces the estimate of lines by characters:
  32 or 80 characters a line, a code or table line as one, a link as its shown text.

### D24. iOS 15 folds by an estimate
- Decision: on iOS 15 the height of a message is estimated before it is drawn:
  its text as plain text in the body font, at the widest width that the text can have.
  The message is folded when the estimate is over 28 lines, 12 for a silent message;
  below that it is drawn whole.
  A folded message has the same 16 or 4 lines, fade and "Read more" as on later versions.
- Date: 2026-12-14
- Place: the SimpleX group of the Claude Code session, the owner's answer to the iOS 15 fallback.
- Shapes: R1, R2, R6, R8
- Note: what changes for users on iOS 15:
  - a message of 24 to about 28 drawn lines is drawn whole;
  - headings and bubbles narrower than the widest make the estimate lower, so such a message folds later;
  - long code lines and links make it higher: a message drawn in under 16 lines can get the fade and "Read more";
  - "Full screen" is in the menu of any fold candidate (D25) over 24 drawn lines, folded or not.
- Note: it replaces the whole message on iOS 15 of D23.

### D25. Fold candidates by line breaks and characters
- Decision: only a message whose line breaks plus characters / 16 are over 24, 8 for a silent message,
  is a fold candidate.
  A candidate is folded by its drawn height, as D23 and D24 state.
  Other messages are drawn as before Read more, with nothing added to their rows.
- Date: 2026-12-15
- Place: the SimpleX group of the Claude Code session, the owner's answer on the cost of the fold.
- Shapes: R1, R6, R7, R8, part 3 sections 6.1, 6.2 and 7
- Note: what changes for users: a message drawn over 24 lines with fewer line breaks and characters is drawn whole,
  without "Read more" and "Full screen", for example a paragraph of 300 characters in a bubble of 12 a line.

## Extending and the full-screen view

### D4. The fold extends in place
- Decision: the default control of a folded message shows the message in place in the chat, not on another screen.
- Date: 2026-12-07
- Place:
  - the decision page of this plan, on Q2 and Q4;
  - the SimpleX group of the Claude Code session, item 40725.
- Shapes: P1, R3
- Note: the whole message is shown, and it is folded again when the chat is opened again (D7).

### D14. The screen after Read more, search, captions
- Decision:
  - after "Read more", the part of the message on the screen stays where it is, and the rest appears below it;
  - search results are folded as other messages, so a match below the fold is shown after "Read more";
  - the full-screen view of a captioned image, video, file or link preview shows the caption's text.
- Date: 2026-12-12
- Place: the decision page of the plan of long messages, Q31, lines 4 to 6, option B (its D53).
- Shapes: R3, part 1 section 3

### D18 (Q13). A chat shorter than the window on Android and desktop
- Decision: on Android and desktop, while the chat is shorter than the window,
  "Read more" may move the part on the screen up, with the message above it.
  D14 holds in a chat longer than the window. iOS keeps the part in place.
- Date: 2026-12-13
- Place: the decision page of this plan, Q13, option A.
- Shapes: R3

### D6. A full-screen view as the second control
- Decision: a folded message can also be opened in a full-screen view, with the whole message and Copy.
  It is for large messages and Markdown.
  The view is opened by a control of its own, an icon, as the second option; it is never the default of the fold.
- Date: 2026-12-07
- Place: the SimpleX group of the Claude Code session, items 40725 and 40748.
- Shapes: R6
- Note: the control was the expand icon to the right of the time (D7, D9, D16).
  Since D21 and D22 it is the item "Full screen" in the message menu.
  On desktop the view is shown over the chat (D8).
- Note: Copy is also in the message menu, as now:
  - Kotlin `views/chat/item/ChatItemView.kt:452-455`;
  - iOS `Shared/Views/Chat/ChatView.swift:2666-2678`.

### D7 (Q5). "Read more", and an expand icon
- Decision:
  - the fold line has "Read more", which shows the whole message in place;
  - an expand icon beside the time opens the full-screen view;
  - the icon is shown on folded messages and on messages extended in place;
  - an extended message is folded again only when the chat is opened again;
  - the icon is diagonal, the common expand symbol, not a vertical arrow.
- Date: 2026-12-07
- Place: the decision page of this plan, Q5, option B, with the note on the diagonal icon.
- Shapes: R1, R2, R3, R6
- Note: the icon is to the right of the time since D9.
- Note: D22 drops the icon, and D21 puts the full-screen view in the message menu.

### D9 (Q11). The expand icon in the meta, to the right of the time
- Decision: the expand icon, which opens the full-screen view, is in the meta of the message.
  It is at the message's bottom right corner, to the right of the time.
- Date: 2026-12-13
- Place: the decision page of this plan, a note on Q11, without an option.
- Shapes: R1, R2, R3, R6, R7
- Note: it replaces two earlier places:
  - the top right corner, decided on 2026-12-12 for the plan of long messages (its D52);
  - the two places in that corner that Q11 offered.
- Note: D22 drops the icon.

### D16. The same expand icon in both apps
- Decision: both apps draw the same expand icon, as the icon of the Android app.
  Its arrows point up-right and down-left.
- Date: 2026-12-13
- Place: the decision page of this plan, a note on Q10.
- Shapes: R1
- Note: D20 replaces it for iOS, and D22 drops the icon.

### D20. The iOS expand icon is the system symbol mirrored
- Decision: iOS draws the SF Symbol `arrow.up.left.and.arrow.down.right` mirrored horizontally.
  Its arrows point up-right and down-left, as the arrows of the Android icon do.
  The symbol is exported from the SF Symbols app and mirrored into the app's custom symbol, not flipped at runtime.
- Date: 2026-12-14
- Place: the SimpleX group of the Claude Code session.
- Shapes: R1
- Note: it replaces D16 for iOS: the custom symbol no longer has the path of Material's icon.
- Note: D22 drops the icon on the same day, and the custom symbol is removed.

### D21. "Full screen" in the message menu
- Decision: the message menu of a folded message has the item "Full screen", which opens the full-screen view.
  The menu opens with a long press on phones and a right click on desktop.
- Date: 2026-12-14
- Place: the SimpleX group of the Claude Code session, option A.
- Shapes: R6
- Note: a message extended in place keeps the item, as the fold rule applies to it (part 3, section 6.3).

### D22. The expand icon dropped
- Decision: neither app draws an expand icon.
  The meta of a folded or extended message is drawn as the meta of any other message.
- Date: 2026-12-14
- Place: the SimpleX group of the Claude Code session, with D21.
- Shapes: R1, R3, R6, R7
- Note: it replaces D9, D16, D20 and the icon of D7.

### D8 (Q6). The full-screen view over the chat on desktop
- Decision: on desktop, the full-screen view is shown over the chat, as a Markdown file is.
- Date: 2026-12-07
- Place: the decision page of this plan, Q6, option A.
- Shapes: R6

## Item info

### D11. Item info folds
- Decision: item info shows each version of a long message folded, with "Read more".
- Date: 2026-12-08; confirmed on 2026-12-12.
- Place:
  - the decision page of this plan, a note on Q8 (D37 of the plan of long messages);
  - the decision page of that plan, Q31, line 2, option B (its D53).
- Shapes: R8
- Note: it replaces the statement of part 1 that item info shows every version whole.
