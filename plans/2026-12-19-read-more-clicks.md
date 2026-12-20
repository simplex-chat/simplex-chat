# Read more clicks that open nothing

## Problem

On desktop, a click on "Read more" sometimes leaves the message folded.

## Causes

Two causes were observed in desktop tests of the chat view with mouse input and traces of the click.

### The last letter

Run 50505699793 of evgeny-simplex/simplex-chat:

- A click on the right part of the last letter "e" reaches the text, and the click handler receives offset 9.
- The link covers offsets 0 to 8.
- `getOffsetForPosition` returns the caret position nearest to the pointer.
  It is 9 for the right half of the last letter.
- In the terminal layout, the centre of the "e" also gives 9.
- A touch click at the same place in the desktop test gives 9 too.
- Android computes the offset with `Layout.getOffsetForHorizontal`, which also returns the closest caret.
  No Android run observed it.

The trace of a click at 80% of the "e", abridged:

```
shouldConsume pos=Offset(79.5, 10.9) offset=9 consume=false
upOrCancel=Offset(79.5, 10.9)
tryAwaitRelease=true offset=9
click offset=9 modal=[] onReadMore=true
```

iOS has the same rule: `CTLineGetStringIndexForPosition` returns the caret index,
and `handleTextTaps` opens the link whose range contains it.
A tap at x 80.2 on an "e" from x 72.9 to x 82.1 gives index 9.

### Hidden pickers over the chat

Android and desktop compose two pickers over the messages:

- the menu of bot commands, in a chat whose bot or group has commands, such as the session groups of the Claude plugin;
- the member picker for mentions, in a group while the message field has text.

Each picker is a box of the chat's size that closes the picker on a click.
The box stays composed when the picker shows nothing, and then it takes the clicks on the messages under it.
This happens in four ways:

- The window is made taller after the picker is first composed.
  - While the picker is hidden, the box is moved down by `windowHeight()` of the window state, taken once.
  - The box then covers the bottom of the chat.
  - On Android the activity is recreated when its size changes, so this way is desktop only.
- The draft starts with "/" and then matches no command.
  - The menu keeps its box at the top of the chat, over the whole chat, with an empty list.
  - A draft that starts with a file path, such as "/tmp/a", does this in a chat with bot commands.
- The menu or the picker is closed, or its list emptied, during its opening slide of 350 ms.
  - The box rests between the top and the bottom of the chat until the picker next opens fully.
- The draft has a mention whose name matches no member: the picker keeps its box over the whole chat with an empty list.

Run 50586169902, a chat with bot commands, a window state of 600 dp in a window of 768 px:

```
case 'commands, window state 600 dp, answer at the bottom' node=Rect.fromLTRB(47.0, 682.0, 204.0, 704.0)
commands menu box click offsetY=600.0 maxHeightInPx=600.0
```

The same chat without commands opened the message.
iOS composes the menu only while it has commands, and the picker only while it has members to show.

### Outcomes kept

The same tests showed two other outcomes, which this change keeps:

- On desktop, a click while text is selected only clears the selection (D1).
- A click beside the text, between "Read more" and the time, does nothing (D2).

## Change

### The last letter

The click is mapped to the letter whose box contains the pointer:
the nearest caret, minus one when the letter before the caret contains the point.

- Android and desktop: `characterIndexAt` in `ClickableText`, used by:
  - the click;
  - the long press;
  - the check whether the text takes the press;
  - the hover cursor on desktop.
- iOS: `characterIndex(in:at:)`, used by `handleTextTaps`.

It applies to every link in message text:

- a click on the right half of a link's last letter opens the link;
- a click on the right half of the letter before a link no longer opens it.

```mermaid
flowchart LR
  P["pointer position"] --> C["nearest caret"]
  C --> B{"the letter before the caret contains the position"}
  B -- yes --> L["the letter before the caret"]
  B -- no --> A["the letter after the caret"]
  L --> N["the link of that letter"]
  A --> N
```

### Hidden pickers

Android and desktop compose the box of a picker only while it shows something, as iOS does:

- the menu only while it has commands to show;
- the member picker only while it has members to show, and is open or slides away.

```mermaid
stateDiagram-v2
  [*] --> Hidden
  Hidden --> Shown: commands or members to show
  Shown --> Hidden: closed, or nothing to show
  Shown --> Sliding: member picker closed
  Sliding --> Hidden: slide ends
  Hidden: Hidden, no box, clicks reach the messages
```

## Decisions

- D1 (Q1), 2026-12-19, in conversation: on desktop, a click while text is selected keeps clearing the selection only.
- D2 (Q2), 2026-12-20, in conversation: only the words "Read more" open the message, not the rest of their line.

## Tests

- Desktop: `ReadMoreTest.lastLetterOfReadMoreTakesClicks`, a mouse click at 80% of the last letter, in both layouts.
- iOS: `ReadMoreTests.testATapOnTheLastLetterOfReadMoreIsOnIt`, a tap at 80% of the last letter.
- Desktop: `ReadMoreTest.hiddenPickersTakeNoClicks`, a mouse click on "Read more" below a window state of 600 dp:
  - in a group with bot commands;
  - in a group with text in the message field.
- Desktop: `ReadMoreTest.emptyPickersTakeNoClicks`, a mouse click on "Read more":
  - in a group with bot commands, after the draft "/" showed the commands and the draft "/zzz" matched none;
  - in a group with the draft "@zzz", which matches no member.
- Desktop: `ReadMoreTest.linkAtLineStartTakesClicks`, a mouse click on the left of the first letter of a link
  that starts a line.

## Results

- Run 50506931267, the tests on master's code (b7362cbc9): both failed.
  - Desktop: "a click at Offset(79.5, 10.9), the last letter at Rect.fromLTRB(72.0, 0.0, 81.4, 21.9)
    expected:<1> but was:<0>".
  - iOS: `("9") is not equal to ("8")`.
- Run 50507021469, with the change (9dec1c6c3): passed.
  - Desktop: 577 tests, none failed.
  - iOS: unit tests and snapshots passed.
- Run 50592797634, the picker test on the code before its change (d740f1b31): failed.
  - "a click on Read more below the window height of 600 dp expected:<[commands, mentions]> but was:<[]>".
- Run 50592846343, with the change (864f05045): the desktop tests passed.
- Run 50603555468, all the desktop tests of this change on master's code (13db0cbe8): three failed.
  - `lastLetterOfReadMoreTakesClicks`, as above.
  - `hiddenPickersTakeNoClicks`, as above.
  - `emptyPickersTakeNoClicks`: "expected:<[commands, mentions]> but was:<[]>".
  - `linkAtLineStartTakesClicks` passed: master opens that link too.
- Run 50603548719, with the change (a78342c29): 580 desktop tests, none failed.

## Other conditions checked

Desktop tests of the chat view with the change of the last letter and mouse input, in the flat layout.
They ran in runs 50577854043 and 50588503479, in chats without bot commands.

A click on each letter of "Read more" opened the message.
Each letter was clicked at its left, centre and right, at the top, middle and bottom of the line.
81 of 81 points opened it in each of these messages:

- a plain text;
- a code block of 30 lines;
- a list of 30 items;
- an answer of a paragraph, a code block of 20 lines and a paragraph, folded inside the code block;
- an answer of two paragraphs, a code block of 8 lines and a paragraph of 15 lines;
- an answer of a paragraph, a list of 10 items and a paragraph of 15 lines;
- an answer of a paragraph and 26 lines with links;
- a plain text in the bubble layout.

These clicks opened it too:

- after an edit of the message just before the press;
- with an edit of the message between press and release;
- on a live message, edited every 100 ms while the pointer was over "Read more";
- with the window focus turned on at the press;
- after a message below was extended;
- with a live message below growing or folding between press and release;
- with an agent card below re-posted.

These clicks did not open it, as "Read more" was no longer under the pointer:

- the message moved to the bottom between hover and press;
- the message re-posted with a new id between hover and press;
- a live message below growing or folding between hover and press;
- the message re-posted with a new id between press and release: the click was cancelled.

The first click into the window while another app has focus was not observed: the test has no window of the system.
