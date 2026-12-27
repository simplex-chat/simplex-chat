# Local message translation

Phase 1: Android and desktop. Phase 2: iOS.

The detailed design is `plans/2026-10-02-offline-message-translation.md`. This plan states the decisions made on 2026-12-27 and the parts of that design they replace; where the two differ, this plan applies.

Code is referenced by function name; line numbers are those of master at `901ee9d5ac`.

## Problem

Users receive messages in languages they cannot read.
The only remedy today is to copy the text into an online translator, which gives the message text, the IP address and the language pair to a third party.

## Change

- Hold on a message (right click on desktop) → **Translate**, placed after **Copy**.
- The source language is detected on the device.
- The target language is the language of the app UI; English when the UI language has no translation model.
- The translation replaces the text in the message, under the line *Translated from Spanish · machine translation*. The menu item becomes **Show original**.
- Translation runs on the device. Message text is never sent anywhere, and translations are never stored.
- The first translation from a language asks to download its language pack, or to import it from files.
- Copy, Share, Forward, Reply, Edit and the full message view use the original text.

## Decisions

| Decision | Replaces in the detailed design |
|---|---|
| Engine: Bergamot with CLD2 on Android, desktop and iOS | D1, confirmed |
| Packs: Mozilla's model files, downloaded from Mozilla's CDN, or imported from files | D3, D4, D10; §3.2 steps 3–4; the mirror, onion and container parts of §3.3, §3.4, §3.8, §3.10, §3.11; PR 2 |
| Target language: the app UI language, without a setting | D6; the target picker and `translationTargetLanguage` in §3.7 and §3.8 |
| Text: the translated `formattedText` keeps the segment count of the original | the `Format` table and run handling of §3.6 |

## Acceptance

1. A received Spanish message, with the UI in English and the `es→en` pack installed, is shown in English after Translate, with the device offline.
2. With the UI in German, the same message is shown in German (`es→en`, then `en→de`).
3. With the UI in a language without an `en→X` pack in the catalogue, the message is shown in English.
4. Translate without the required pack opens the pack sheet; no network request is made before the user confirms the download.
5. Links, mentions, commands and code of the message are the same objects in the translation; a secret stays hidden and is never passed to the engine.
6. Show original restores the message; an edit of the message removes its translation.
7. Delete database, the self-destruct passcode, database import and migration leave no language pack on the device.
8. The item is absent on Android below API 28 and in the armeabi-v7a APK.

## Target language

| Platform | Source of the UI language |
|---|---|
| Android, desktop | `appPrefs.appLanguage`; when unset, the system locale (`defaultLocale`) |
| iOS | `Bundle.main.preferredLocalizations.first` (as `AppearanceSettings.swift`) |

- The UI language list of `LangSelector` (Appearance.kt) becomes a top-level value, used by the selector and by translation.
- A system locale outside that list gives English, as the UI does.
- UI codes are mapped to catalogue codes:
  - `in` → `id`
  - `iw` → `he`
  - `pt-BR` → `pt`
  - `zh-CN` → `zh`
- A target without an `en→target` catalogue entry gives English.
- A translation is made into the UI language at the time of the tap.

## Flow

```mermaid
sequenceDiagram
  participant U as User
  participant M as Message menu
  participant T as translateMessage
  participant E as Engine (other process)
  participant P as Pack sheet
  participant C as Mozilla CDN
  U->>M: hold on message, Translate
  M->>T: message text, formatted text, target language
  T->>T: split into runs; links, mentions, code, secrets stay out
  T->>E: detect language of the runs
  E-->>T: source language
  alt packs installed
    T->>E: translate runs (source→en, en→target)
    E-->>T: translated runs
    T-->>M: translation
    M-->>U: translated text with header
  else pack missing
    T-->>P: source language, missing packs
    U->>P: confirms download, or imports files
    P->>C: model files, through the SOCKS proxy when it is on
    C-->>P: files, checked against the hashes in the app
    P->>T: translate from the same source
  end
```

## Item state

```mermaid
stateDiagram-v2
  [*] --> Original
  Original --> InProgress: Translate
  InProgress --> Shown: translated
  InProgress --> Original: failed, pack missing, already in target
  Shown --> Original: Show original
  Shown --> Original: message edited
  Shown --> [*]: chat closed
  InProgress --> [*]: chat closed
```

```kotlin
sealed class ItemTranslation {
  object InProgress: ItemTranslation()
  class Shown(val source: TranslationLanguage, val sourceText: String, val formattedText: List<FormattedText>): ItemTranslation()
}
```

- `ChatItemsList` holds `translations: MutableState<Map<Long, ItemTranslation>>` beside `revealedItems`, with `remember`, so that translated text is absent from saved instance state.
- It is cleared with `revealedItems` in `NotifyChatListOnFinishingComposition`.
- `ItemContext` (TextSelection.kt) gains the item's translation state and the actions `translate(source)` and `showOriginal()`; it replaces `LocalItemTranslation` of §3.7.
- A `Shown` translation is displayed while `sourceText` equals the text of the item's message content.

## Text

Input: the text of the message content and `ChatItem.formattedText`.
The translated `formattedText` has the same length and order as the original, so that `ChatItem.markdownBlocks` ranges stay valid.

| Segment format | Treatment |
|---|---|
| none, `Bold`, `Italic`, `StrikeThrough`, `Small`, `Colored` | translated |
| `Uri`, `HyperLink`, `SimplexLink`, `SimplexName`, `ChainAddressLink`, `Email`, `Phone` | original object |
| `Mention`, `Command`, `Snippet`, `Modal`, `Escape`, `Markup`, `Unknown` | original object |
| `Secret` | original object, never passed to the engine |
| any segment inside a `MarkdownBlock.CodeBlock` | original object |

- The classification is one `when` over `Format` without `else`.
- A run is a sequence of adjacent translated segments. It is translated as one text; the result is stored in its first segment without format, and its other segments become empty.
- Whitespace at the edges of a run stays out of the engine: the leading whitespace is kept in the run's first segment and the trailing whitespace in its last segment, so that `stripFormattedTextLink` still finds the `\n` before a stripped link.
- Display: `CIMarkdownText` passes the translated text and `formattedText` with the item's `markdownBlocks` to `MarkdownText`, inside `key(shown)`.
- The menu item follows Copy and precedes Full screen.
- The Read more fold of a message is decided from its original text (`foldCandidate`), also while its translation is shown.
- The full message view (`showFullMessage`) shows the original.

## Packs

- A pack is the set of Mozilla's files of one direction to or from English:
  - model
  - vocabulary, or source and target vocabularies
  - shortlist
- The catalogue is compiled into the app. For each file of each direction:
  - from
  - to
  - role
  - URL
  - size
  - SHA-256 of the downloaded file
  - SHA-256 of the decompressed file
- `scripts/translation/gen-catalogue.py` generates the catalogue from Firefox Remote Settings records with a verified collection signature, by the selection rule of §3.2 step 1.
- Download: each file from its catalogue URL over HTTPS, through the SOCKS proxy of the network settings; with the proxy on and unusable, the download is refused. No redirects, no retries, a new client for each pack.
- A file is stored only when its size and both hashes equal the catalogue entry.
- Import: the user chooses the files of a direction; each is checked in the same way.
- Storage: `translation/<from>-<to>/` beside `wallpapers` in the assets folder, one file for each role, decompressed.
- The engine receives each file as a byte buffer.
- The confirmation before a download states:
  - the pack and its size;
  - that Mozilla's file server and the network provider see the IP address and which language pack is downloaded, when the SOCKS proxy is off;
  - that the file server sees which language pack is downloaded, when the proxy is on.
- PRIVACY.md states the download from Mozilla's file server.

## Steps

Each pull request builds and works alone; the menu item is enabled in the last one of its phase.

0. Spike, not merged. It measures the unknowns 1–8 and 12–14 of §3.12, and:
   - the `en→X` and `X→en` packs for each UI language;
   - decompression of Mozilla's files in the app;
   - rendering of a translated `formattedText` with empty segments in block layout.
1. `ci`: engine fork, builds for all targets, imported-symbol allowlist, fuzzing of the engine interface (PR 1).
2. `scripts`: catalogue generation.
3. `android, desktop`: download through the proxy (PR 3a, without mirror selection and the onion exception).
4. `android, desktop`: pack catalogue, install, import, delete, wipe on every database deletion path, backup exclusion (PR 3b).
5. `android, desktop`: text split and reassembly (PR 4a, with the table above).
6. `android`: engine service. `desktop`: engine helper. `translateMessage` (PR 4b, PR 4c).
7. `android, desktop`: menu item, display, header, pack sheet, selection (PR 5).
8. `android, desktop`: language packs in settings, privacy policy, enable (PR 6).
9. `ios`: PR 7–9.

## Tests

The tests of the detailed design, and:

- Unit: target language for every UI language, and for a system locale outside the list.
- Unit: the translated `formattedText` has the segment count of the original, for a message with a list, a table, a heading, a quote and a code block.
- Unit: a file with a wrong size, a wrong hash of the download and a wrong hash after decompression is not stored.
- App tests on recorded core responses: Translate and Show original on a text message, a message with a link and a secret, a message with block markdown, an edited message; no item on an emoji-only message, a deleted message and a live message.
- Manual: acceptance 1–8 on Android, Linux, macOS and Windows.
