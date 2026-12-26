# Text and log files in the file viewer: implementation plan

Files named .txt and .log are opened from chats in the viewer of Markdown files, as text, in the Android, desktop and iOS apps.

## 1. Before

A tap on a received .txt or .log file:

```
Android    open/save menu
desktop    save dialog
iOS        share sheet
```

## 2. Files that qualify

By name and size only, as for Markdown files (plans/2026-10-11-markdown-file-viewer.md, section 1):

```
extension, case-insensitive    view
.md, .markdown                 formatted or text, as before
.txt, .log                     text only
```

```
size    file.fileSize <= MAX_MARKDOWN_VIEW_SIZE (1 MB)
```

Other files, and qualifying files over the limit: tap actions unchanged.

## 3. Tap

```mermaid
flowchart TD
  tap[Tap on a loaded file] --> size{size <= 1 MB}
  size -- no --> other[Tap action as before]
  size -- yes --> ext{extension}
  ext -- md, markdown --> md[Viewer: formatted view, switch to text view]
  ext -- txt, log --> txt[Viewer: text view, no switch]
  ext -- other --> other
```

- The file is not parsed as Markdown.
- The text view is the one of Markdown files: decoding, "?" for invalid UTF-8 and control characters, split of long lines, bidi warning, format character markers, Copy, Save.
- A file not yet received: reception starts on the tap, and the viewer is shown on completion, as for Markdown files.
- Android: "Open with" of `SaveOrOpenFileMenu` is not shown for qualifying files; "Share" in the item menu stays.
- Android: a tap on a sent qualifying file with a sending error or warning shows the error alert, as for Markdown files, instead of the open/save menu; "Save" in the item menu stays.

## 4. UTF-16 and byte order marks

A file that starts with a UTF-16 byte order mark is decoded as UTF-16, in both views and for Markdown files too; other files are decoded as UTF-8, as before.

```
FF FE    UTF-16, little-endian
FE FF    UTF-16, big-endian
```

The mark is not part of the text. Invalid code units are replaced with "?", and control characters as in UTF-8 files.

A UTF-8 file that starts with the byte order mark (EF BB BF, U+FEFF): the mark is not part of the text either, for Markdown files too. Before, the text view showed it as the marker `[U+FEFF]`, and the formatted view parsed the first line with the mark before it. Copy omits the mark; Save writes the original bytes.

```
Kotlin    decodedText: Charsets.UTF_16 decoder when hasUtf16Mark(bytes); a leading U+FEFF removed
iOS       decodedText: Unicode.UTF16.ForwardParser over utf16CodeUnits(data); decodedScalars is shared by both encodings; a leading U+FEFF removed
```

## 5. Code

Kotlin, `views/chat/item/MarkdownFileView.kt`:

```
isTextFile(file)            replaces isMarkdownFile: size and the four extensions
showTextFile(file)          replaces showMarkdownFile: markdownDocument for .md and .markdown, plainTextDocument for .txt and .log
plainTextDocument(bytes)    MarkdownDocument with formatted = null
```

`CIFileView.kt`: the two uses of `isMarkdownFile` and the use of `showMarkdownFile` are renamed.

iOS, `Shared/Views/Chat/ChatItem/MarkdownFileView.swift`:

```
isTextFile(file)      replaces isMarkdownFile
showTextFile(file)    replaces showMarkdownFile
formattedHTML(...)    the HTML of .md and .markdown files within the limits; nil for .txt and .log
```

`CIFileView.swift`: `openFile` uses the renamed functions.

## 6. Checks

1. Desktop test `CIFileViewTest.testTextAndLogFilesOpenAsText`: a click on notes.txt and on app.LOG shows the lines `# title` and `*text*` as written, without the view switch.
2. iOS tests `MarkdownFileTests.testTextAndLogFilesOpenInViewer`: .md, .markdown, .txt and .LOG qualify; .pdf and a .txt file over 1 MB do not; `testTextAndLogFilesAreNotFormatted`: HTML is made for .md, not for .txt and .LOG.
3. Markdown files: views and switch unchanged.
4. Desktop test `MarkdownFileViewTest.utf16FilesWithByteOrderMarkAreDecoded` and iOS test `MarkdownFileTests.testUTF16FilesWithByteOrderMarkAreDecoded`: the text of little-endian and big-endian UTF-16 files with a byte order mark, and of a UTF-8 file.
5. Desktop test `MarkdownFileViewTest.leadingByteOrderMarkIsNotPartOfTheText` and iOS test `MarkdownFileTests.testLeadingByteOrderMarkIsNotPartOfTheText`: a UTF-8 Markdown file with the mark before `# title` has the text `# title`, and its first block is a level 1 heading.
