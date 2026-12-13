# Long messages: open questions

Paths as in [1-people.md](1-people.md). Each question starts with what master does today; the recommended option is first. Answered: Q1 (D7). Q2, a text limit of 20,000 characters, is closed with Q1: the limit is two messages (D2, D7), as part 1, section 6 measures.

## Q4. A lost continuation

Today: a message is one message, so a message is received whole or not at all. The agent reports a gap in the messages of a connection as skipped messages (simplexmq `src/Simplex/Messaging/Agent.hs:4378-4380`, at the commit of `cabal.project`).

The case: the head is kept, and another message of its author in the same chat arrives before the continuation. If none arrives, the head stays kept, in every option.

| Option | The recipient sees | Work |
|---|---|---|
| A. The head, then a line in small font: "... (the rest was not received)" | The start of the text and the line; Copy, bots and Claude get the line too | Core, about 20 lines |
| B. The head, with a warning beside the time; a tap shows "Message part lost": "The end of this message didn't arrive." | The start of the text and the warning, as D39 and D47 of the earlier plan decided for lost parts | Core: a field of the item. Each app: the icon and the alert, about 60 lines |
| C. Nothing: the head is deleted | No message | Core, about 10 lines |

Mockups: [images/1-04-continuation-lost.svg](images/1-04-continuation-lost.svg). Recommendation: A.

## Q5. What older apps show

Today: an unknown event is reported as an error event, without an item (part 1, section 6), so an older app shows the head only.

| Option | Older apps see | Work |
|---|---|---|
| A. In every chat, the head ends with a line in small font: "... (long message, upgrade the app)"; a code block open at the cut is closed before it; new apps remove both | The start of the text and the line: small and grey from 6.5, with its marks before 6.5 | Core, about 40 lines |
| B. As A in groups and channels; to a contact whose app is older, the text is sent as 2 ordinary messages after "Send as 2 messages?", "**alice** uses an older app version.", with Cancel and Send | Groups as A; a contact gets the whole text in 2 messages | A, and in each app the alert, about 150 lines |
| C. The head as it is | The start of the text, cut without a mark | None |

A and B are the looks of D32, D35, D48 and D50 of the earlier plan. Mockups: [images/1-05-older-apps.svg](images/1-05-older-apps.svg), [images/1-06-older-contact.svg](images/1-06-older-contact.svg). Recommendation: A.

## Q3. An image with a long text

Today: an image preview is up to 14,000 bytes (`Library/Commands.hs:179-180`); about 1,300 Latin characters fit beside it. With a head and a continuation, 16,300 fit.

| Option | Beside an image | Work |
|---|---|---|
| A. The preview as today | Latin 16,300, Cyrillic 9,600, Chinese 7,800 characters | None |
| B. A preview of up to 10,000 bytes when the text does not fit beside a full one | Latin 20,200, Cyrillic 11,900, Chinese 9,900; the preview is less sharp until the image is received | Core, about 30 lines |

Recommendation: A.

## Q6. The types and signatures

Today: a message is one `x.msg.new` or `x.msg.update`.

The types and signatures of part 1, section 7: the number of continuations in the head, the event `x.msg.cont`, the sender's split, the recipient's kept head, and the error of D6.

| Option | Then |
|---|---|
| A. Confirmed | Part 3 is written on them |
| B. Changed as the owner notes | Part 1 is revised first |

Recommendation: A.
