# Read more clicks that open nothing

## Problem

On desktop, a click on "Read more" sometimes leaves the message folded.

## Cause

A desktop test of the chat view with mouse input and traces of the click
(evgeny-simplex/simplex-chat run 50505699793) showed it:

- A click on the right part of the last letter "e" reaches the text, and the click handler receives offset 9.
- The link covers offsets 0 to 8.
- `getOffsetForPosition` returns the caret position nearest to the pointer.
  It is 9 for the right half of the last letter.
- In the terminal layout, the centre of the "e" also gives 9.
- A touch click at the same place gives 9 too; Android runs the same Kotlin code.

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

The same test showed two other outcomes, which this change keeps:

- On desktop, a click while text is selected only clears the selection (D1).
- A click beside the text, between "Read more" and the time, does nothing (D2).

## Change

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

## Decisions

- D1 (Q1), 2026-12-19, in conversation: on desktop, a click while text is selected keeps clearing the selection only.
- D2 (Q2), 2026-12-20, in conversation: only the words "Read more" open the message, not the rest of their line.

## Tests

- Desktop: `ReadMoreTest.lastLetterOfReadMoreTakesClicks`, a mouse click at 80% of the last letter, in both layouts.
- iOS: `ReadMoreTests.testATapOnTheLastLetterOfReadMoreIsOnIt`, a tap at 80% of the last letter.

## Results

- Run 50506931267, the tests on master's code (b7362cbc9): both failed.
  - Desktop: "a click at Offset(79.5, 10.9), the last letter at Rect.fromLTRB(72.0, 0.0, 81.4, 21.9)
    expected:<1> but was:<0>".
  - iOS: `("9") is not equal to ("8")`.
- Run 50507021469, with the change (9dec1c6c3): passed.
  - Desktop: 577 tests, none failed.
  - iOS: unit tests and snapshots passed.

## Other conditions checked

A desktop test of the chat view with the change and mouse input, in run 50577854043.

A click on each letter of "Read more" opened the message.
Each letter was clicked at its left, centre and right, at the top, middle and bottom of the line:

- in the flat layout, 81 of 81 points under a plain text;
- in the flat layout, 81 of 81 points under a code block;
- in the flat layout, 81 of 81 points under a list;
- in the bubble layout, 81 of 81 points under a plain text.

These clicks in the flat layout opened it too:

- after an edit of the message just before the press;
- with an edit of the message between press and release;
- on a live message with typing dots, edited every 100 ms while the pointer was over "Read more";
- with the app's window focus state turned on at the press.

These clicks did not open it, as "Read more" was no longer under the pointer:

- the message moved to the bottom between hover and press:
  "Read more" moved 51 to 116 px, and the press fell on the message text;
- the message re-posted with a new id between hover and press: the same;
- the message re-posted with a new id between press and release: the click was cancelled.

The first click into the window while another app has focus was not observed: the test has no window of the system.