# Questions

- Q1. Is the servers summary moved in the same pull request as the indicator?
  - The indicator holds three numbers; the summary holds records within records, lists, optional fields,
    server addresses and times, so it tests the generated classes on nested data.
  - A, recommended: both in this pull request.
    Users get the indicator updated as subscriptions change, and the summary refreshed by the core while it is open.
  - B: the indicator only.
    Users get the indicator updated as subscriptions change; the summary keeps its requests every second.
  - The indicator is built first either way.

- Q2. What does the shared text of the servers summary contain, step 2?
  - Today the share button of the summary encodes the app's own copy of the core's summary:
    on Android and desktop without the notification servers and without four statistics of each SMP server
    (`_ntfKey`, `_ntfKeyAttempts`, `_ntfKeyDeleted`, `_ntfKeyDeleteAttempts`), on iOS without the notification servers.
  - In the model, the apps read the summary from the core's memory into these types, field by field,
    so the types have to hold every field of the core's summary, or each app needs a list of fields to skip.
  - A, recommended: the app types gain the missing fields.
    Users who share the summary share also the notification servers and the four statistics; the screens are unchanged.
  - B: the shared text stays as today.
    Users see no change; the generator keeps a list of skipped fields per app, written by hand beside the app types.

- Q3. How do the apps turn the model on, a public option or an app-only command?
  - The core starts the model only for the apps' main start: the CLI, bots, the Node.js library,
    the notification and share extensions and the temporary database of a migration start the chat too.
  - A, recommended: an option of `/_start`, `model=on`, off by default,
    shown in the bot API docs and in the TypeScript and Python types. Bots are unaffected.
  - B: a separate command for the apps, left out of the bot API docs,
    sent after each start, with its own state across a stop and a start of the chat.
