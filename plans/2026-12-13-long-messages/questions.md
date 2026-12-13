# Long messages: open questions

Paths as in [1-people.md](1-people.md). Each question starts with what master does today; the recommended option is first. Q1 is the principle; Q2 and Q3 apply under its option A. Characters are measured as in part 1, section 6.

## Q1. How a message over one message is sent

Today: a message is at most 15,602 bytes of JSON (`Protocol.hs:997-1000`), within one SMP block of 16,384 bytes. To a contact with post-quantum encryption, a message over 13,380 bytes is already sent compressed (`Library/Internal.hs:2557-2563, 2639-2649`). Every app since 5.7 reads a compressed message of up to 65,536 bytes (`Protocol.hs:1014-1015, 1092-1099`), about four times one message (D2).

| Option | What fits, in characters | Older apps and relays | Work |
|---|---|---|---|
| A. One compressed message: up to 31,204 bytes of JSON, sent when it compresses into one message | Text: Latin 30,500, Cyrillic 18,200, Chinese 14,000. Beside an image: Latin 10,200–16,500, Cyrillic 6,300–9,800, Chinese 2,900–6,800; to a contact, Latin 5,000–14,800. A text that does not compress: 20,600. | Every app since 5.7 shows it whole. A channel relay of an older version: the post is refused (D5, D6). A group admin of an older version does not forward it to members not yet connected to its author. | The core: about 12 functions, about 100 lines. The apps: the alert of D6, about 40 lines in each. Tests. |
| B. Two messages, in order: the second contains the rest of the text | Whatever the content: text as A; beside an image, Latin 16,400, Cyrillic 9,700, Chinese 7,800. | Older apps show the first message only, with a note to upgrade. | A new message type; a store of the first message until the second; relays, admins and history send both; each signed; about 5 times A. |

Recommendation: A.

## Q2. A text limit of 20,000 characters, under Q1 A

Today: the limit is the size of the message, so the text that fits depends on its script and on the attachment.

20,000 characters in bytes of JSON: Latin 20,500; a CI log 22,300; Cyrillic 34,200; Arabic 33,200; Chinese 47,300; Japanese 48,800; emoji 80,000. The limit of Q1 A is 31,204.

| Option | What fits |
|---|---|
| A. The limit of Q1 A only (D2) | Latin text of 20,000 characters and more, up to 30,500; Cyrillic up to 18,200; Chinese up to 14,000. |
| B. 20,000 characters, up to 65,536 bytes of JSON before compression | 20,000 characters of Latin, Cyrillic or Arabic text; Chinese up to 15,800 (13,400 to a contact); Japanese up to 19,000 (16,000 to a contact). A longer Latin text is refused. Cyrillic, Arabic and Chinese texts exceed two times one message, unlike D2. |

Recommendation: A.

## Q3. An image with a long text, under Q1 A

Today: an image preview is up to 14,000 bytes (`Library/Commands.hs:179-180`); about 1,300 Latin characters fit beside it.

| Option | What fits beside an image |
|---|---|
| A. The preview as today | As Q1 A: Latin 10,200–16,500 characters in groups and channels, 5,000–14,800 to a contact. |
| B. A smaller preview when the text does not fit beside it | 20,000 Latin characters: the preview is reduced to 9,400–10,500 bytes, to a contact 6,500–10,500, and is less sharp until the image is received. |

Recommendation: A.
