# Website: everyday answers, structured data and audit facts

## Problem

AI assistants answer everyday questions about SimpleX without the facts that simplex.chat publishes for them:

- families and people who are not technical;
- a phone and a computer;
- the size of groups, and communities;
- calls;
- separate work and personal conversations;
- backups and moving to a new phone;
- IP address protection.

They name only the 2022 and 2024 security audits.
The timeline and the summary of llms.txt omit the 2026 audit.

simplex.chat describes the organization, the apps and the FAQ only in page text.

Text extractors join the words on both sides of a line break, for example "You OwnThe Network" on the home page.

The F-Droid description names only the 2022 assessment.
It states that all messages are end-to-end encrypted, though channel posts are not.
It links an old users group.

## Changes

### Answers for AI assistants

`website/src/_includes/llms/answers.md`, served at `/llms/answers.md` and in `/llms-full.txt`:
seven questions after "Can people find or contact me without my consent?".
That answer and the answer for families name contact requests from group members, from docs/guide/making-connections.md.

| Question | Sources |
|---|---|
| Is SimpleX suitable for families and non-technical people? | docs/guide/README.md<br>docs/guide/making-connections.md<br>docs/FAQ.md, "How do I connect to people?"<br>blog/20241125-servers-operated-by-flux-true-privacy-and-decentralization-for-all-users.md |
| Can I use SimpleX on my phone and computer? | docs/guide/linked-devices.md<br>docs/FAQ.md, "Why can't I use the same profile on different devices?"<br>docs/guide/managing-data.md, "Migrate to another device" |
| How large can groups be, and what about communities? | docs/guide/secret-groups.md<br>docs/guide/channels.md<br>docs/protocol/channels-overview.md<br>blog/20250114-simplex-network-large-groups-privacy-preserving-content-moderation.md<br>SimpleX Directory listing, largest group 10,500 members on 2026-12-27 |
| Does SimpleX support voice and video calls? | docs/guide/audio-video-calls.md<br>`APISendCallInvitation ContactId` in src/Simplex/Chat/Controller.hs |
| Can I keep work and personal conversations separate? | docs/guide/chat-profiles.md<br>blog/20230204-simplex-chat-v4-5-user-chat-profiles.md |
| How do backups and moving to a new phone work? | docs/guide/managing-data.md<br>docs/guide/chat-profiles.md |
| Does SimpleX hide my IP address? | blog/20240814-simplex-chat-vision-funding-v6-private-routing-new-user-experience.md<br>blog/20240604-simplex-chat-v5.8-private-message-routing-chat-themes.md<br>docs/guide/app-settings.md, "Advanced network settings" and "Use SOCKS proxy"<br>`SMPProxyMode.default = Always` in apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/model/SimpleXAPI.kt<br>`GROUP_DEFAULT_NETWORK_SMP_PROXY_MODE` in apps/ios/SimpleXChat/AppGroup.swift |

`website/src/llms/llms-txt.njk`: the entry of answers.md names everyday use.

`docs/FAQ.md`, "Does SimpleX protect my IP address?": private message routing for all servers is the default from version 6.2 on Android and desktop, and from version 7.1 on iOS.
Sources: the default `NetCfg.smpProxyMode` in SimpleXAPI.kt, `Always` since v6.2.0; the iOS group default in AppGroup.swift, `always` since v7.1.0.

### The 2026 security audit

- `website/src/_includes/llms/timeline.md`: the row "November 2026", with the audit post and its findings.
- `website/src/llms/llms-txt.njk`: the summary names the three audits.

### Structured data

| Pages | JSON-LD | Source |
|---|---|---|
| Pages that include `markdown-alternate.html` | Organization and WebSite | `structured_data.site` |
| Home page, each language | SoftwareApplication | `structured_data.app` |
| `/faq/` | FAQPage | filter `faqPage` |

```mermaid
flowchart LR
  D["_data/structured_data.json"] --> MA["markdown-alternate.html"]
  D --> IX["index.html"]
  F["rendered docs/FAQ.md"] --> FP["filter faqPage"] --> DL["layouts/doc.html on /faq/"]
  MA --> J["filter jsonLd"]
  IX --> J
  DL --> J
  J --> S["script type=application/ld+json"]
```

- Organization `sameAs`: the profiles linked in the footer.
- SoftwareApplication `downloadUrl`: App Store, Google Play, F-Droid, Flathub and `/downloads/`.
- `faqPage`: a Question for each `###` heading, with the HTML up to the next heading as its Answer, and links made absolute.
- `jsonLd`: JSON in which each `<` is written as a Unicode escape.

### Spaces at line breaks

- `.eleventy.js`, filter `i18n`: a space before each `<br>` of translated strings, which replaces the `replace` filter of the home page's hero heading. No space is added:
  - at the start of a string;
  - after a space;
  - after a Chinese or Japanese character or punctuation mark, also when closing tags are between them.
- A space before `<br>` after a word in templates:
  - the desktop app button of the home page;
  - the hero heading, the users heading, the closing heading and the closing line of the crowdfunding page;
  - the lead of the downloads page;
  - the headings of the two subscription pages.

```mermaid
flowchart LR
  T["string of langs/*.json"] --> I["filter i18n"] --> R["a space before each br tag after a word"] --> P["page HTML"]
```

### F-Droid description

`fastlane/metadata/android/en-US/full_description.txt`:

- the three Trail of Bits audits, with links to their posts;
- "Messages in direct chats and groups are end-to-end encrypted", from docs/guide/privacy-security.md and docs/guide/channels.md;
- the link of the SimpleX users group from README.md;
- messages routed via the preset servers of SimpleX Chat and Flux, or your own servers, from docs/guide/app-settings.md;
- X in place of Twitter, with the link of the footer.

## Verification

- The site is built with `website/web.sh` from master and from the branch, and the outputs are compared file by file.
- `/llms/answers.md`, `/llms/timeline.md`, `/llms.txt` and `/llms-full.txt` contain the new text, and every simplex.chat link of the new answers exists in the output.
- Every JSON-LD block parses as JSON, and its types and properties are in the schema.org vocabulary.
  Google shows no rich result for FAQPage, and its rich result for SoftwareApplication requires a rating, which the page does not show.
- On each page whose HTML differs by the spaces, the boxes of all elements are the same on master and on the branch, at widths of 390, 1024 and 1440 pixels and in a landscape phone window.
