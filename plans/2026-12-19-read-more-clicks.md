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
- A click beside the text, between "Read more" and the time, does nothing (Q2).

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

## Questions

- Q2: should a click beside the text, up to the time, open the message?
  - Keep the text only (recommended): the hand cursor marks it, as for other links.
  - The whole line:
    - a larger target for touch;
    - a long press on the line opens the message menu;
    - the hand cursor covers the line.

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
