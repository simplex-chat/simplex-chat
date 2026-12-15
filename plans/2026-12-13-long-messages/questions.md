# Long messages: open questions

## Q14. Continuations within the edit time limit

- Open: whether a continuation of a new message is accepted only within the edit time limit of its message.
- Around it: D20 completes the item in place, without "edited" and without a notification.
- Option A, built (part 3, section 2.3): a continuation after the edit time limit is dropped.
  - The time is counted by broker times, from the head to the continuation.
  - A recipient who was offline longer than the limit still gets the whole message.
  - When the rest comes too late, the start stays, and the line of D9 follows the author's next message.
- Option B: continuations are applied whenever they arrive.
  - The text of a message can grow at any later time, without "edited".
- Recommendation: A.

## Answered

- Q1: D7.
- Q4: D9.
- Q5: D10.
- Q6: D11.
- Q7: D13.
- Q8: D14.
- Q10: D15.
- Q11: D16.
- Q12: D17 to D19.
- Q13: D20.

Closed by D8: Q2 and Q3.

Q9: the owner reviews the types in the committed code.
