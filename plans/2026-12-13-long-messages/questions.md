# Long messages: open questions

Paths as in [1-people.md](1-people.md). Each question starts with what master does today; the recommended option is first. Answered: Q1 (D7), Q4 (D9), Q5 (D10), Q6 (D11), Q7 (D13), Q8 (D14), Q10 (D15). Closed by D8: Q2 and Q3. Q9: the owner reviews the types in the committed code.

## Q11. The alert's texts

Today: a text over the limit is refused by the core; the apps show "Message is too large!", "Please reduce the message size and send again." on Android and desktop (Kotlin `model/SimpleXAPI.kt:1286-1296`), and "Error sending message" with the error on iOS (`Shared/Model/SimpleXAPI.swift:587-601, 648-654`). D15: an alert on Send, with Cancel and Send as file.

| Option | Title | Text alone | Text with an image |
|---|---|---|---|
| A | Message is too long | Send the text as a file? | Send the image, and the text as a file? |
| B | Too long to send | You can send the text as a file instead. | You can send the image, and the text as a file. |
| C | Message is too long | Over 16,000 characters. Send the text as a file? | Over 16,000 characters. Send the image, and the text as a file? |

The buttons are Cancel and Send as file. A video or a file is named as such in place of the image. The alert shows on Send for a text over 16,000 characters, before anything is sent; a shorter text over 4 blocks, as emoji, gets today's alert.

Mockups: [images/1-08-file-alert-texts.svg](images/1-08-file-alert-texts.svg). Built with A; another answer changes only the texts. Recommendation: A.
