# SimpleX MCP: join a group by a contact's invitation

## Problem

A person who adds the agent's contact to a group with Invite members in the SimpleX app can't get the agent into the group. In a Claude Code session, `list` leaves the group out; in `serve`, `list` shows it with `connected: false`, as a group that is still connecting. `connect` joins only by a link or a SimpleX name.

## Rule

- An invitation is a group whose membership has status `invited` and `invitedBy` a contact (`invitingContact`). `list` and `connect` use this predicate.
- The group of an invitation is given to the session that owns the inviting contact. At the core's event `receivedGroupInvitation {groupInfo, contact}`, the group's owner key is set with `claim` in the session for which `owns` holds for `contact`. When the contact has no owner, the owner key stays unset. In `serve`, every chat is the agent's, and no custom data is written at the event.
- The core emits `receivedGroupInvitation` when the invitation's group link ID differs from that of the contact's connection and `autoAcceptGroupInvitations` is off, the default of a new profile.
- The group of an invitation received before this version is given its owner when the inviter invites the same contact again with Invite members. The app offers a contact whose member status is `invited`, the inviter's core sends the same invitation, and the agent's core returns the same group and emits the event again.
- `list` shows an invitation with `connected: false` and `invited_by: "@C"`, the reference of the inviting contact.
- Unchanged:
  - `/list` in the session group shows an invitation as `#30  group Dev, not connected`;
  - `receive` of the contact marks the invitation's item read and skips it;
  - the card of `leave #N` is `I want to leave group NAME (#N).`
- `connect` with a target `#N` (`isChatRef`) reads that chat with `knownChat`, in place of `apiConnectPlan`. A channel whose name has only digits is reached as `#N.simplex`. `@N` and the other targets are planned by `apiConnectPlan`, as before. For `#N`:
  - a chat other than the session's: `No chat #N. list shows the agent's chats.`;
  - a group other than an invitation: `target: #N is not a group invitation; connect takes #N only of a group with invited_by in list.`;
  - an invitation: an action with the card of a group, `I want to connect to group NAME, as myself.` or `I want to connect to group NAME, incognito.`, the group's description and welcome lines, and `/'approve K' or /'reject K'`.
- The core sets the profile of an invitation when it receives it: the incognito profile of the contact's connection, or the agent's profile. `/_join` takes no profile. An `incognito` other than `isIncognito` of the group is refused before the card, NAME being the display name of the membership's profile:
  - `incognito: the invitation to #N is for your profile NAME; with incognito: false, connect joins #N as NAME.`
  - `incognito: the invitation to #N is for your incognito profile NAME; with incognito: true, connect joins #N as NAME.`
- `message` with an invitation is refused as for a group link: `message: #N is not a contact or business address with short link data, or its contact exists without a connection.`
- After the approval, `#N` is read again, and `/_join #N` (`APIJoinGroup`) is sent by `sendChatCmd`. `join` returns the response `userAcceptedGroupSent`; another response is thrown as `ChatCommandError`. The join is outside `connectPrepared`: after a failed join, the core sets the membership back to `invited`, and the chat is kept.
- The action is completed at `userJoinedGroup` of `#N`, as for a group link:
  - result: `{action, status: "done", chat: "#N", type, name, description, welcome, commands, known_as, role, connected, messages}`;
  - card: `I connected to group NAME, as myself.`; after `wait` without the connection, `I asked to connect to group NAME, as myself.`, and `list` shows `connected: true` once the host member connects.
- `leave #N` of an invitation deletes the group's chat with `apiDeleteChat(Group, N, full, notify)`, without `apiLeaveGroup`, as for every membership that is neither current nor pending. The core sends `x.grp.del` only for an active membership with the role owner, so the inviting contact is not notified.
- Approval: the join is a `connect` action. In mode `requests`, an approver approves its card; in mode `host`, Claude Code asks first, with the input that contains `incognito`. The group's name, description and welcome are written by its owners and shown as data, as for a group link.
- `User` is unchanged: `User.onEvent` handles the events of its own core, `ROOT/_user`, and joins only the session groups.
- Texts:
  - `target` of `connect`: `A SimpleX link (https://..., simplex:/...), a contact name such as @directory.simplex, a channel name such as #name.simplex, or #N of a group with invited_by in list, to join it by its invitation.`
  - `incognito` of `connect`, after its text: `For #N of a group with invited_by, the invitation's profile is used: pass incognito as list shows it for that group.`
  - `connectDescription`, after its first line: `With #N of a group with invited_by in list, it joins that group by its invitation.`
  - `invited_by` in `listOutput`: `Chat reference of the contact who invited you to this group, until you join it: connect with this group's chat as target joins it, and leave declines the invitation.`
  - `listDescription`, at its end: `A group with invited_by is an invitation: connect with its chat as target joins it.`
  - `leaveDescription`, its first line: `Deletes a contact, or leaves a group, business chat or channel, and deletes the chat with its messages; the contact or the group's members are notified. For a group with invited_by in list, it declines the invitation without a notification.`
  - `instructions`, the connect line: `connect joins a contact, group, channel or directory by a link or a SimpleX name, as your profile NAME or incognito with a new random name for that chat only; it joins a group you were invited to by the group's #N from list.`
- The core of the locked `simplex-chat` 7.1.4, `core-7.1.4.0`, has these steps at tag v7.1.4:
  - `processGroupInvitation` of `Subscriber.hs` refuses an invitation to a channel, creates the group with `createGroupInvitation`, and emits `receivedGroupInvitation` under the conditions above;
  - `createGroupInvitation` of `Store/Groups.hs` creates the membership with status `invited`, `invitedBy` the contact and the incognito profile of the contact's connection, and returns the existing group for the same connection request;
  - `APIAddMember` of `Commands.hs` sends the same invitation again to a contact whose member status is `invited`;
  - `APIJoinGroup` requires the membership `invited`, takes no profile, responds `userAcceptedGroupSent`, and sets both statuses back to `invited` after a failed join;
  - `APIDeleteChat` of a group sends `x.grp.del` only for an active membership with the role owner.

States of an invitation's group:

| Event | Membership | Owner key | `list` |
|---|---|---|---|
| `receivedGroupInvitation` from a contact of session S | `invited` | S | `connected: false`<br>`invited_by: "@C"` |
| `/_join #N` after the approval | `accepted` | S | `connected: false` |
| a failed join | `invited` | S | `connected: false`<br>`invited_by: "@C"` |
| `userJoinedGroup` | `connected` | S | `connected: true` |
| `leave #N` of an invitation | the chat is deleted | | |

```mermaid
stateDiagram-v2
  [*] --> invited: receivedGroupInvitation, owner key of the session of @C
  invited --> accepted: /_join #35;N after the approval
  accepted --> invited: the join fails
  accepted --> connected: userJoinedGroup
  invited --> [*]: leave #35;N, apiDeleteChat
```

```mermaid
sequenceDiagram
  participant D as Contact @C
  participant C as Core of Claude
  participant T as Tools of the session that owns @C
  participant A as Claude
  participant O as Owner
  D->>C: Invite members: group NAME
  C->>T: newChatItems: rcvGroupInvitation in @C
  C->>T: receivedGroupInvitation {groupInfo #35;N, contact @C}
  T->>C: claim: owner key of #35;N set to the session
  A->>T: list
  T-->>A: {chat: #35;N, invited_by: @C, connected: false}
  A->>T: connect {target: #35;N, incognito}
  T->>C: knownChat #35;N: invitingContact @C, isIncognito equal to incognito
  T->>O: I want to connect to group NAME, as myself. /'approve K' or /'reject K'
  O->>T: /approve K
  T->>C: knownChat #35;N again, then /_join #35;N
  C-->>T: userAcceptedGroupSent #35;N
  C->>D: acceptance of the invitation
  D->>C: connection of the host member
  C->>T: userJoinedGroup #35;N
  T->>O: card edited: I connected to group NAME, as myself.
  T-->>A: {action: K, status: done, chat: #35;N, role, connected: true, messages}
```

```mermaid
flowchart LR
  T["connect target"] --> R{"#35;N"}
  R -->|no| P["apiConnectPlan, as before"]
  R -->|yes| K{"a chat of the session"}
  K -->|no| E1["No chat #35;N. list shows the agent's chats."]
  K -->|yes| I{"invitingContact"}
  I -->|undefined| E2["target: #35;N is not a group invitation ..."]
  I -->|"@C"| G{"incognito equals isIncognito"}
  G -->|no| E3["incognito: the invitation to #35;N is for your ... profile NAME ..."]
  G -->|yes| J["action: card, approval, /_join #35;N"]
```

## Changes

- `src/tools.ts`:
  - `JoinMethod` with `invitation`; `JoinResponse` with `CR.UserAcceptedGroupSent`; `connRef` with its group;
  - `AgentTools.plan`: `#N` read by `knownChat` and planned by `invitationPlan`, before `apiConnectPlan`;
  - `invitationPlan`, after `classifyPlan`: the join of an invitation, and the refusals of another group and of another `incognito`;
  - `invitingContact`: the reference of the inviting contact of an invitation, for `listChats` and `invitationPlan`;
  - `AgentTools.join`: `invitation`, `/_join #N` by `sendChatCmd`, as `getChat` sends `/_get chat`;
  - `AgentTools.onEvent`: `receivedGroupInvitation` to `onGroupInvitation`, which claims the group when the session owns the contact;
  - `AgentTools.listChats`: `invited_by`; `listOutput`;
  - `connectSchema`, `connectDescription`, `listDescription`, `leaveDescription`, `instructions`; the import of `CC`.
- `spec/api.md`: 1.2, `target`, `incognito` and the tool errors; 1.6, `invited_by`; 1.7, the perform for an invitation; 4.1, the owner of an invitation's group.
- `spec/architecture.md`: the rows `tools-joinmethod`, `tools-classifyplan`, `tools-agenttools-givechat` and `tools-agenttools-onevent`; the owner rule of 8.5, with five points.
- `spec/flows.md`: the join methods of flow 3; flow 44, "A group invitation from a contact"; the plugin flows 17-44 in the header and the table of contents.
- `spec/README.md`: the plugin flows 17-44.
- `REFERENCE.md`: `connect`, `list` and `leave` in "What the agent sees"; a bullet in "Sessions and their groups".
- `TESTING.md`: check 25 after check 24; the stop of the service as item 26.

## Tests

`test/unit/sessions.test.ts`, "session groups":
- `receivedGroupInvitation` from `@12` of session 1, through `Hub.onEvent`: `list` of session 1 shows `#30` with `invited_by: "@12"`; session 2 lists nothing, and its `connect`, `receive` and `leave` of `#30` return `No chat #30. list shows the agent's chats.`; for an invitation from `@13`, a contact without owner, the owner key of its group stays unset.
- `connect #30` posts the card of the group; `/approve 1` sends `/_join #30`; `userJoinedGroup` of `#30` completes the call with `connected: true`, and the card is edited to `I connected to group Dev, as myself.` After `/reject` of `connect #32`, the commands lack `/_join #32`, and `leave #32` deletes the chat without `apiLeaveGroup`.

`test/unit/messages.test.ts`:
- "list": in `serve`, `#30`, invited by `@12`, has `invited_by`; `#31`, joined, and `#33`, invited through a member, are listed without it; no custom data is written at the event.
- "connect": `#31` and `#33` are refused with the `target:` error before `apiConnectPlan`; `#30` with `message` is refused; `#name.simplex` and `@12` are sent to `apiConnectPlan`.
- "connect": `incognito: true` for an invitation to the agent's profile, and `incognito` omitted for an incognito invitation, are refused with their texts, and no action is created.
- "connect": a join that the core refuses fails the action with the core's text, and the chat is kept.

`test/unit/tools.test.ts`: the texts of `target`, `incognito`, `connect`, `list`, `invited_by` and `leave`, and the connect line of the instructions.

`test/e2e/service.test.ts`: session 1 connects to Bob's address; Bob invites Claude to Dev with `apiAddMember`; `list` of session 1 shows Dev with `invited_by`; `connect` with `incognito: true` is refused; after `/approve`, Claude joins, the result has `connected: true`, and Bob's core lists Claude as an active member.
