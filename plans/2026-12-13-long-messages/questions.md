# Long messages: open questions

Paths as in [1-people.md](1-people.md). Each question starts with what master does today; the recommended option is first. Answered: Q1 (D7). Closed by D8: Q2, as the text limit is 20,000 characters; Q3, as 4 blocks hold 20,000 characters beside a full preview in Latin, Cyrillic, Arabic and mixed Chinese text (part 1, section 6), and a smaller preview does not make room for 20,000 emoji or Han characters.

## Q8. How many blocks a recipient accepts

Today: one block. D2: a recipient accepts more blocks than a sender sends, 4.

| Option | Then |
|---|---|
| A. 8 blocks, two times what is sent | A later release can send up to 8 to apps of this one. A head that announces more is shown as its head, as older apps show it. A kept head holds up to 7 continuations, about 108 KB. |
| B. 16 blocks | Room for a larger increase; a kept head holds up to 15 continuations, about 230 KB |
| C. 4 blocks, as sent | A later increase shows only heads in the apps of this release until they update |

Recommendation: A.

## Q7. How 20,000 characters are counted

Today: the core counts text in Unicode code points (`Data.Text`'s `length`).

| Option | Then |
|---|---|
| A. Unicode code points | An emoji of one code point counts 1, a flag 2, a family of three people 5. The core counts with `T.length`; the apps can count the same (Kotlin `codePointCount`, Swift `unicodeScalars.count`). |
| B. Characters as people see them, grapheme clusters | Every emoji counts 1. The core needs a Unicode segmentation library; its dependencies have `unicode-transforms` only, for normalization (`simplex-chat.cabal:726`). |

Either way, 20,000 emoji exceed 4 blocks: up to 15,400 are sent alone, 11,900 beside an image (part 1, section 6). Recommendation: A.

## Q4. A lost continuation

Today: a message is one block, so it is received whole or not at all. The agent reports a gap in the messages of a connection as skipped messages (simplexmq `src/Simplex/Messaging/Agent.hs:4378-4380`, at the commit of `cabal.project`).

The case: the head is kept, and another message of its author in the same chat arrives before the last continuation. If none arrives, the head stays kept, in every option.

| Option | The recipient sees | Work |
|---|---|---|
| A. The received text, then a line in small font: "... (the rest was not received)" | The start of the text and the line; Copy, bots and Claude get the line too | Core, about 20 lines |
| B. The received text, with a warning beside the time; a tap shows "Message part lost": "The end of this message didn't arrive." | The start of the text and the warning, as D39 and D47 of the earlier plan decided for lost parts | Core: a field of the item. Each app: the icon and the alert, about 60 lines |
| C. Nothing: the head is deleted | No message | Core, about 10 lines |

Mockups: [images/1-04-continuation-lost.svg](images/1-04-continuation-lost.svg). Recommendation: A.

## Q5. What older apps show

Today: an unknown event is reported as an error event, without an item (part 1, section 6), so an older app shows the head only.

| Option | Older apps see | Work |
|---|---|---|
| A. In every chat, the head ends with a line in small font: "... (long message, upgrade the app)"; a code block open at the cut is closed before it; new apps remove both | The start of the text and the line: small and grey from 6.5, with its marks before 6.5 | Core, about 40 lines |
| B. As A in groups and channels; to a contact whose app is older, the text is sent as ordinary messages, as many as it needs, after "Send as 3 messages?", "**alice** uses an older app version.", with Cancel and Send | Groups as A; a contact gets the whole text | A, and in each app the alert, about 150 lines |
| C. The head as it is | The start of the text, cut without a mark | None |

A and B are the looks of D32, D35, D48 and D50 of the earlier plan. Mockups: [images/1-05-older-apps.svg](images/1-05-older-apps.svg), [images/1-06-older-contact.svg](images/1-06-older-contact.svg). Recommendation: A.

## Q9. The types and signatures

It replaces Q6, as the types changed with D2 and D8.

Today: a message is one `x.msg.new` or `x.msg.update`.

Part 3, section 1: `MsgContinues` in the head, the event `x.msg.cont`, the limits, the sender's split, the recipient's kept head, signed continuations for history, and the error of D6.

| Option | Then |
|---|---|
| A. Confirmed | The code is written on them |
| B. Changed as the owner notes | Parts 1 and 3 are revised first |

Recommendation: A.
