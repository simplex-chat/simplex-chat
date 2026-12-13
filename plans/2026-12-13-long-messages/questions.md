# Long messages: open questions

Paths as in [1-people.md](1-people.md). Each question starts with what master does today; the recommended option is first. Answered: Q1 (D7), Q4 (D9), Q5 (D10), Q6 (D11). Closed by D8: Q2 and Q3.

## Q10. The look of the offer to send a text as a file

Today: a text over the limit is refused by the core; the apps show "Message is too large!", "Please reduce the message size and send again." on Android and desktop (Kotlin `model/SimpleXAPI.kt:1286-1296`), and "Error sending message" with the error on iOS (`Shared/Model/SimpleXAPI.swift:587-601, 648-654`). D12: the app offers to send the text as a file, after the image if there is one.

| Option | The look |
|---|---|
| A. An alert on Send: "Message is too large", "23,512 characters; a message has up to 20,000. Send the text as a file?", with Cancel and "Send as file". The file is Markdown, `message.md`, which the apps open in their Markdown viewer. With an image, the image is sent without a caption, then the file. Cancel keeps the composed message. | One alert in each app; the file has the whole text |
| B. As A; with an image, the image keeps the first paragraph of the text as its caption, up to 1,000 characters | The image is understood without opening the file; the text is in both |
| C. A button "Send as file" under the compose box while the text is over the limit, in place of the alert | Shown before Send; one more control in the compose box |

Mockups: [images/1-07-text-file.svg](images/1-07-text-file.svg). Built after the answer. Recommendation: A.

## Q8. How many blocks a recipient accepts

Today: one block. D2: a recipient accepts more blocks than a sender sends, 4.

| Option | Then |
|---|---|
| A. 8 blocks, two times what is sent | A later release can send up to 8 to apps of this one. A head that announces more is shown as its head, as older apps show it. A kept head holds up to 7 continuations, about 108 KB. |
| B. 16 blocks | Room for a larger increase; a kept head holds up to 15 continuations, about 230 KB |
| C. 4 blocks, as sent | A later increase shows only heads in the apps of this release until they update |

Built with A. Recommendation: A.

## Q7. How 20,000 characters are counted

Today: the core counts text in Unicode code points (`Data.Text`'s `length`).

| Option | Then |
|---|---|
| A. Unicode code points | An emoji of one code point counts 1, a flag 2, a family of three people 5. The core counts with `T.length`; the apps can count the same (Kotlin `codePointCount`, Swift `unicodeScalars.count`). |
| B. Characters as people see them, grapheme clusters | Every emoji counts 1. The core needs a Unicode segmentation library; its dependencies have `unicode-transforms` only, for normalization (`simplex-chat.cabal:726`). |

Either way, 20,000 emoji exceed 4 blocks: up to 15,400 are sent alone, 11,900 beside an image (part 1, section 6). Built with A. Recommendation: A.

## Q9. The changes of the types since D11

D11 confirmed the types of a head and one continuation sent, three received. Since then, with D2 and D8: the head's field is a record, `MsgContinues {continuations, olderAppsLength}`, so that new apps remove the line for older apps by its length; 3 continuations are sent and 7 received; `maxMsgTextLength = 20000`; `msgContVersion = VersionChat 23` (D11).

| Option | Then |
|---|---|
| A. Confirmed | The code continues on them |
| B. Changed as the owner notes | Parts 1 and 3 are revised first |

Recommendation: A.
