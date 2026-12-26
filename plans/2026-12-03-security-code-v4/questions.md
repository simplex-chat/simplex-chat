# Verified handshake: the security code of version-4 connections, the apps: open questions

Principles first, then details. Until a question is answered, part 1 is based on its recommended option. The words of these questions are explained at the top of part 1. The threat model of the library plan is decided (D7). Q3, the release of this change, is moot: this change is in the first release (D8). The questions below are independent of one another.

```mermaid
flowchart TD
  q1["Q1. A control to move a working<br/>connection to version 4<br/>recommended: b, Upgrade security code"]
  q2["Q2. A line on the security code<br/>screen for the transcript code<br/>recommended: a, none"]
  q4["Q4. The code bound by badges<br/>and signed chat links<br/>recommended: a, current code"]
  q5["Q5. Which hidden parts are covered by<br/>the option in Developer tools, and its text<br/>recommended: a, version 4 only"]
```

![Security code screen: today, and options b of Q1 and Q2](images/1-02-code-screen-options.svg)

## Principles: what people see

### Q1. Whether people get a control to move a working connection to version 4
- Open: the apps show "Fix connection", with which encryption is renegotiated, only after decryption errors. Working encryption is renegotiated with `/sync @<contact> force=on` or `/sync #<group> @<member> force=on`, typed in Chat console of the iOS, Android and desktop apps, or in the terminal app. In the library plan, this question is referred to for its connections.
- Decisions around it: D6, version 3 and the current code are kept for existing connections until the user renegotiates the connection, and contacts verified with the current code are kept verified; the program's other option, automatic renegotiation of every connection, was not chosen; D10, two security codes are kept so that existing connections can be upgraded to the transcript code.
- Options:
  - a: the apps keep today's controls. Version 3 and the current code are kept for most existing contacts and members, for as long as their connections can be used. A connection is moved to version 4, with the transcript code, when it is repaired after decryption errors, or renegotiated in Chat console, between apps with version 4 on. People see today's screens.
  - b, recommended: an action "Upgrade security code" (text to be decided) on the security code screen of a version-3 connection whose contact's app has version 4 on, as in the mockup above. It is built in the first release with the rest of this change, and hidden until version 4 is on: it is shown only when this app has version 4 on and the contact's app sends version 4 as its maximum. The agent reads whether the contact's app has version 4 on from the maximum version in the contact's messages. On a tap, the app renegotiates working encryption; on each device where the connection was verified, the verification is cleared and "security code changed" is added; people compare the new code. A contact's app with version 4 off sends version 3 as its maximum in these messages, also after it had version 4 on (library plan R10), so the action is not shown for such a contact. A contact or member whose app returned to an earlier release can still send version 4, as in such releases the current version of the encryption is put in the headers of every message not sent with KEM on: the agent's own messages, delivery receipts among them, and messages sent with KEM off. The action can then be shown, and the renegotiation is made at version 3, with a new current code (library plan R14). People get a new control and its texts. For "Renegotiate encryption", an action kept off the apps' screens today, the apps have the warning "It may result in connection errors!".
- Recommendation: b, so that existing connections can be upgraded to the transcript code, as decided in D10; under a, most existing connections would stay at version 3.

### Q2. Whether the transcript code is marked on the security code screen
- Open: both devices of a connection show the same kind of code (R1, R2), and the apps can show on the screen which kind it is.
- Decisions around it: D4, two security codes for some time; D5, people with older and newer apps can still verify each other.
- Options:
  - a, recommended: the screen is kept as it is for both kinds. People compare and scan as today; the apps already show "E2E encryption: Quantum resistant" or "Standard" in contact info.
  - b: one line under a transcript code whose setup has post-quantum keys, such as "Post-quantum keys included" (text to be decided), as in the mockup above. People see on the screen when the code includes the post-quantum keys. The agent also returns whether the setup had them, a field added in the library plan under this option; the core sends the line's condition with the code, and a linked desktop of an earlier release shows the code without the line; the apps get one more text to translate.
  - c: one line under each kind of code, with a text for each. People see the kind of every code, the current code on most existing contacts too, which they change only by renegotiation (Q1). The core sends the kind with the code, with the consequences of b.
- Recommendation: a.

## Details: the recommended option is built until an answer is given

### Q4. The code to which badges and signed chat links are bound
- Open: badge presentations, owner signatures of shared chat links and badges of large files are bound to the current code today, in four functions of the core, used when sending and when receiving; a badge in an address request sent through the requester's invitation is bound to the code of that request.
- Decisions around it: D5, badges and similar data bound to the security code are still accepted between older and newer apps.
- Options:
  - a, recommended: the current code in every connection, of either version. One rule is applied to all connections, and apps of earlier releases check them as today.
  - b: the transcript code in version-4 connections, the current code in the others. Both apps of a version-4 connection support it; the core chooses the code by the version in each of the four functions, and two rules are documented in the protocol.
- Recommendation: a.

### Q5. Which hidden parts are covered by the option in Developer tools, and its place and text
- Open: two parts are hidden in the first release: version 4, and the refusal of version 3 for new connections (D8; R16). Which of them are covered by the option, its place and text, and whether it is kept in the release in which version 4 is turned on, are open. After a return to an earlier release, renegotiation is needed for the version-4 connections made with the option on, at their next ratchet step (part 1, section 5; library plan Q1). Mockup of options a and b: part 1, section 3.
- Decisions around it: D8, the whole change built and tested together, with parts of the UI or of the logic hidden in the first release, and an option in Developer tools to unhide hidden parts; which parts is asked here.
- Options:
  - a, recommended: only version 4 is covered by the option. It is one switch, "Use encryption version 4", in the section "Developer options", shown when "Show developer options" is on: on the screen "Developer tools" of the Android and desktop apps, and on the screen "Developer" of the iOS app. Its note: "For testing. New connections and repairs with apps that also use it are made with version 4 and its security code. All connections are kept when it is turned off." The terminal app and bots get the same setting as a command. The refusal is tested by the tests of the library: with it on, a tester's new connections with apps of earlier releases cannot be set up. The switch is removed in the release in which version 4 is turned on.
  - b: the refusal is covered too: as a, and a second switch, "Refuse version 3 for new connections", shown when the first is on. Testers see the refusals of the library plan's Q2 with older apps; one more text to translate.
  - c: as a, and the switch is kept in the release in which version 4 is turned on, to turn version 4 off for testing.
- Recommendation: a.
