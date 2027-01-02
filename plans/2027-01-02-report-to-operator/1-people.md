# Report a group or channel to its server operator

Part 1 of the plan, for people.
- Decisions: [2-decisions.md](2-decisions.md)
- Open questions: [questions.md](questions.md)
- Specification: [3-spec.md](3-spec.md)

File and line references are those of simplex-chat master cbd99fbd8 and simplexmq master ad705f555.

## 1. Problem

A person who finds illegal content in a public group or channel has no way to report it from the app.
Each server operator has a report page (`/report`, simplexmq `Web/Reports.hs:326-376`), but the person has to find
the page, copy the link of the group and open it in a browser, which connects to the operator's server from the
person's own address. Most people leave the group instead, and the operator never learns of the content.

The app already keeps the link the person joined through: `GroupInfo.viaGroupLinkUri` (`Types.hs:541`), written
when the group is created from a link (`Store/Groups.hs:907`, `Store/Direct.hs:194-195`, `Store/Shared.hs:1002-1030`)
and sent to the apps with the group when it is set (`tests/fixtures/api/links/channel-web-page.json:167`), which
ignore it today (no use of `viaGroupLinkUri` under `apps/`).

## 2. User stories

- U1. A member of a group, or a subscriber of a channel, joined through a link, who finds illegal content in it:
  reports the group or channel to the operators of the servers that host its links, the link joined through and
  the links in the group's description, from the group's information, without a browser or a support chat.
- U2. The same person, when a server has no report page or does not take the report: reports the links to
  SimpleX Chat privately, through the SimpleX network.
- U3. The same person, when a server belongs to no preset operator: sends the report to SimpleX Chat as well
  as to the operators, unless they turn it off, and SimpleX Chat learns what each server answered.
- U4. The same person, after sending: sees what the server answered, or how many servers took the report.
- U5. A person who routes the app through a SOCKS proxy or Tor: the report reaches the operators through that
  proxy, never from the person's own address, except on iOS 15 and 16 after a warning they accept.
- U6. SimpleX Chat's team, in its support group: sees one message per report, with the group's profile, every
  link with the server it went to and that server's answer, the reason and the comment (the support bot plan
  shows it).

## 3. Product surface

### 3.1 The information view today

The repository's own renderings, which the plan's pictures follow:
- iOS, an admin's view (the sample member is an admin, `ChatTypes.swift:3676`):
  [GroupChatInfoView-light-large.png](../../apps/ios/SimpleX%20Snapshots/References/GroupChatInfoView-light-large.png)
- desktop, a member's view (the sample member is a member, `ChatModel.kt:3316`):
  `GroupChatInfoView.PreviewGroupChatInfoLayout-light-font-100.png` in
  [the desktop snapshots](../../apps/multiplatform/common/src/desktopTest/snapshots)

![Today: the first section on iOS (admin) and desktop (member)](images/1-01-group-info-today.svg)

The first section of the view holds the rows that concern the group as a whole. On iOS
(`GroupChatInfoView.swift:142-155`) a group shows, in this order and each under its own condition:
- "Create group link" or "Group link" (`groupLinkButton`, lines 662-671): admins and owners
  (`canAddMembers`, `ChatTypes.swift:3113-3115`), not in business chats;
- "Chats with members" (`memberSupportButton`, lines 796-814): moderators and above, not in business chats;
- "Member reports" (`GroupReportsChatNavLink`, line 816): moderators and above (`canModerate`,
  `ChatTypes.swift:3117-3119`);
- "Chat with admins" (`UserSupportChatNavLink`, lines 764-794): active members below moderator when the group's
  "Member support" preference is on, which is the default (`Types/Preferences.hs:613`), and anyone with an open
  support chat (`showUserSupportChat`, lines 104-106).

A channel (`useRelays`, lines 108-140) shows "Channel link" for the owner, or the QR code with "Share link" and
"Share via chat" for others, then "Owners & subscribers" or "Owners", "Chats with members" and "Chat with admins"
under the same conditions, with a footer for subscribers (lines 136-139).

So a member or an observer, who is the person most likely to report, sees one row in that section, "Chat with
admins", or none. The Kotlin app renders the same rows from the same conditions (`GroupChatInfoView.kt:731-806`;
the row composables at lines 572-604, 1118-1132, 1144-1158 and 1339-1357) and draws the divider after the section
only when a row is shown (`anyTopSectionRowShow`, lines 731 and 803-805).

### 3.2 The report row

The information view of a group or channel gets one row, "Report group" or "Report channel", as the last row of
that first section, in both the group and the channel branch, beside "Chat with admins" and "Member reports" when
those are shown (D12). The row appears when the app knows the link the person joined through, or the description
has address, group or channel links (D11); whether business chats follow the same rule is Q15 (a customer's chat
is created by the same store function, with its business information, `createGroupViaLink'`,
`Store/Groups.hs:887-907`).

The row is built like its neighbours: on iOS a `NavigationLink` with a `Label` (as `groupLinkButton`, lines
662-671), on Kotlin a `SettingsActionItem` (`SettingsView.kt:393-399`, as `GroupLinkButton`,
`GroupChatInfoView.kt:1339-1347`). Its icon is `exclamationmark.octagon` on iOS and `ic_report` on Kotlin (the
icon exists, `DeveloperView.kt:74`): the neighbours use `flag` three times, so a flag would not tell the row apart.

![The information view with the report row](images/1-02-group-info-report-row.svg)

### 3.3 The form

The row opens the form the way "Group link" and "Welcome message" open theirs: pushed inside the information view
on iOS (`NavigationLink`, as lines 662-671), shown with `ModalManager.end.showCustomModal` on Kotlin
(`GroupChatInfoView.kt:156`). Its title is the row's text.

The form asks what the server's page asks (`reportForm`, simplexmq `Web/Reports.hs:860-876`), and no more:
- "Report to servers": the links of the group, one row each, the link itself. All of them are sent; there are no
  checkboxes (D9). The links of one server go to that server's page in one post (D8).
- "Reason": a drop-down with "Spam", "Content" and "Other", the page's words (D18), in the drop-down row the apps
  use for "Send receipts" and "Delete messages after" (`WrappedPicker`, `CustomTimePicker.swift:223-240`, used at
  `GroupChatInfoView.swift:978-989` and `ChatInfoView.swift:672-682`; `ExposedDropDownSettingRow`,
  `ExposedDropDownSettingRow.kt:156-171`, used at `GroupChatInfoView.kt:1163-1170`). Nothing is chosen at first,
  and "Send report" stays disabled until a reason is, as the page's radio buttons are required. The existing
  member-report reasons ("Spam", "Inappropriate content", …, `ChatTypes.swift:6298-6305`, `strings.xml:135-139`)
  stay as they are.
- "Comment": a text editor as the welcome message editor (`GroupWelcomeView.swift:72-109`,
  `WelcomeMessageView.kt:100-115`), with the footer "Comment too long" in red when it passes 1000 characters, the
  page's limit (`maxCommentLength`, `Web/Reports.hs:286-287`, checked at lines 775-776).
- "Also report to SimpleX Chat", a switch on by default (D10), with the footer "Sent privately as a message via
  one-time connection, using private message routing." The switch is absent when every link is on a preset
  operator's server (D16).
- "Send report", one button in its own section, as "Save and update group profile" (`GroupWelcomeView.swift:111-113`,
  `WelcomeMessageView.kt:165-171`).

![The report form](images/1-03-report-form.svg)

### 3.4 The answers

One alert ends the report (D13), shown with the apps' alert helpers (`showAlert`, `ShareSheet.swift:38-69`;
`AlertManager.shared.showAlertMsg` and `showAlertDialog`, `AlertManager.kt:135-269`):
- one server: its answer, read from the page's texts (D17): "Report sent", "Link already blocked", "Link not
  found", or, for a server that did not take the report, "Error sending report" with the page's text;
- several servers: "Report sent" with the number of servers that took it, or "Error sending report" with how many
  of them did.

When a server did not take the report, whichever operator runs it (D16), the alert "Error sending report" offers
the report to SimpleX Chat with the text of D5, and the buttons "Report" and "Cancel" (D5, D15).

![The fallback alert](images/1-04-fallback-alert.svg)

![Outcomes](images/1-05-outcomes.svg)

On iOS 15 and 16 with a SOCKS proxy set, "Send report" first shows the warning of D19, "SOCKS proxy not used",
with "Send" and "Cancel".

## 4. Flows

What the UI does and what the core does:

```mermaid
sequenceDiagram
  participant P as Person
  participant U as UI
  participant C as Core
  participant S as Each server: /report
  participant B as SimpleX Chat's bot
  P->>U: Report group
  U->>C: the group (existing): joined-through link, profile
  U->>C: parse the description (existing): its links and their hosts
  U->>P: form: links, reason, comment, Send report
  P->>U: Send report
  loop one post per server, with that server's links
    U->>S: POST /report (through the SOCKS proxy, when set)
    S-->>U: accepted, already blocked, not on this server, 429, 503, or no answer
  end
  alt every server took the report
    U->>P: Report sent: the answer, or the number of servers
  else a server did not take it
    U->>P: Error sending report, Report / Cancel
    P->>U: Report
    U->>C: the report: profile, each link with its server and answer, reason, comment
    C->>B: service request (one-time connection, private message routing)
    B-->>C: accepted
    C-->>U: ok
    U->>P: Report sent
  end
  opt Also report to SimpleX Chat is on
    U->>C: the same, after the servers' answers
  end
```

## 5. Principles and rules

- R1 (U1; D1, D3, D8, D9, D11, D12): the information view of a group or channel has the row "Report group" or
  "Report channel" as the last row of its first section, when the app knows the link the person joined through or
  the description has links. The report's links are the joined-through link, in its short form when the app has
  it, and the address, group and channel links in the group's description; all of them are sent.
- R2 (U1; D1, D2, D8, D18): the form asks exactly what the server's page asks: the links, a reason among Spam,
  Content and Other, and a comment of up to 1000 characters. One button sends the links of each server in one
  post to `/report` of that server, as the page's form does, with no Origin header, up to the page's limit of
  links per report.
- R3 (U5; D1, D19): each request is sent through the app's SOCKS proxy when one is set, and through Tor when the
  proxy is Tor. On iOS 15 and 16, where the app cannot apply the proxy, the person is warned and the requests go
  without it only when they accept.
- R4 (U4; D1, D2, D8, D13, D14, D17): the answers are read from the servers' pages. With one server, the alert
  states its answer: sent, link already blocked, link not found on this server, too many reports, reports not
  accepted now. With several, the alert says how many servers took the report. A server that gives any other
  answer, or none, or has no report page, did not take the report.
- R5 (U2; D5, D15, D16): when a server did not take the report, whichever operator runs it, the alert "Error
  sending report" shows the server's text when there is one and offers the report to SimpleX Chat with the text
  "Report group link to SimpleX Chat privately. The request is sent as a message via one-time connection, using
  private message routing" ("channel link" for a channel). "Report" sends it; "Cancel" keeps the form.
- R6 (U3; D4, D6, D10, D16): unless every link is on a preset operator's server, the form offers "Also report to
  SimpleX Chat", on by default. When it is on, the report goes to SimpleX Chat after the servers' answers,
  whatever they were.
- R7 (U2, U3, U6; D5, D6, D7, D8, D14, D15, D20): a report to SimpleX Chat is one message: the group's profile
  without its image; every link with the server it was posted to and that server's answer, "not found" and "too
  many reports" included; the reason and the comment. It goes from the app's core to the support bot's address,
  a constant of the core, as a service request: a one-time connection, routed through the person's own servers.
- R8 (U1, U5; D1): the apps open no browser and no web view for the report, and send no cookies; each request is
  a plain form post from the app.

## 6. System design

```mermaid
flowchart LR
  subgraph D["Person's device"]
    UI["App: group information, report form"]
    C["Core"]
  end
  UI -- "HTTPS POST /report per server<br/>(via SOCKS proxy or Tor, when set)" --> GS["Each link's server: report page"]
  C -- "group: links, profile (existing)" --> UI
  UI -- "profile, each link with its server and answer, reason, comment" --> C
  C -- "service request, private message routing" --> US["Person's SMP servers"]
  US -- "forwarded" --> BS["SimpleX Chat's SMP server: bot's address"]
  BS --> B["Support bot"]
  B -- "one message per report" --> G["Support group"]
  GS -. "operator reviews on /admin" .-> O["Server operator"]
```

The operators' pages receive the requests from the device, or from the proxy when one is set, so the report to
SimpleX Chat never goes that way: it travels as a message through the SimpleX network, where the servers of the
links and SimpleX Chat's server see only the person's own servers.

The UI has the form's data already: the group's joined-through link and profile come with the group
(`GroupInfo`), the description's links and their hosts from the markdown parser the apps call for every message
(`parseSimpleXMarkdown`), and the preset operators' domains from the operators the apps hold
(`ServerOperator.serverDomains`). The UI posts to each server (Q14), as the Kotlin app already fetches link
previews through the SOCKS proxy (`LinkPreviews.kt:50-91`), and hands the report to the core, which sends it to
SimpleX Chat the way it sends store requests (`sendServiceRequestTo`, `Library/Commands.hs:6569-6591`) and returns
the bot's answer.

## 7. Core types

None. The core gets one command, which forwards the report as a JSON object to the address of a new constant of
its configuration, with the existing types: `APISendLinkReport {userId :: UserId, report :: J.Object}`, answered by
`CRCmdOk` or a command error; `reportServiceAddress :: Maybe (ConnectTarget 'CMContact)`.

The apps build the report from what they hold and declare three things each:

```swift
enum LinkReportResult {
    case accepted
    case blocked(reason: BlockingReason)
    case notHosted
    case busy
    case tooManyReports
    case noReportPage
    case noResponse
    case failed(status: Int, text: String?)
}

struct LinkReport {
    var link: String
    var host: String
    var result: LinkReportResult
}

struct LinkReportRequest {
    var groupProfile: GroupProfile
    var reports: [LinkReport]
    var reason: ReportReason?
    var comment: String
    var appVersion: String
}
```

`LinkReport` says where a link was reported and with which answer; `LinkReportRequest` is the one message to
SimpleX Chat, shared with the support bot plan. `GroupProfile`, `BlockingReason` and `ReportReason` exist.
