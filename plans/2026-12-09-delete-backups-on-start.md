# Database copies deleted at each successful start

## Problem

The core copies both databases to `<prefix>_chat.db.bak` and `<prefix>_agent.db.bak` in three cases:

| Copy | Code |
|---|---|
| before migrations, when there are any to apply | simplexmq, Agent/Store/SQLite.hs, `mkBackup` |
| before an archive is imported | src/Simplex/Chat/Archive.hs, `importArchive` |
| before the passphrase changes | src/Simplex/Chat/Archive.hs, `sqlCipherExport` |

The apps delete them only at the first start after a passphrase change.
The copy that migrations make stays until the next migration replaces it: 1.55 GB with 1,000,000 messages.

## Change

Each start of the chat that reaches the end of the app's start function deletes both copies.
A start that fails keeps them.
A migration error returns before the start, so DatabaseErrorView still offers the restore.

| App | Start function | Deletion |
|---|---|---|
| Android, desktop | `ChatController.startChat`, model/SimpleXAPI.kt | after `apiStartChat` |
| iOS | `startChat`, Shared/Model/SimpleXAPI.swift | at the end |
| iOS | `DatabaseView.startChat`, a start from the database settings | after `apiStartChat` |

The flag that limited the deletion to a passphrase change is removed: `shouldDeleteDatabaseBackups` in both apps.
The starts of the iOS extensions and of the temporary database of a device migration delete nothing.

```mermaid
flowchart LR
  M["chatMigrateInit"] -->|"ok"| S["start function"]
  M -->|"migration error"| E["DatabaseErrorView<br>restore offered"]
  S -->|"throws"| K["copies kept"]
  S -->|"returns"| D["deleteDatabaseBackups"]
```

## Tests

The core test `start chat recorded for the apps` records the responses to the start commands
in tests/fixtures/api/database/start.json.
`/_network` is recorded under `/_network NET_CFG`, as each app sends its own configuration.
The tests replay it with `recorded` of RecordedApiTest (Kotlin) and RecordedAPITestCase (iOS),
passing the function that maps a `/_network` command to that key and the request left unanswered.

| Test | Start | Copies |
|---|---|---|
| DatabaseBackupsTest.kt, `startDeletesBackups` | `ChatController.startChat` on the recorded responses | deleted |
| DatabaseBackupsTest.kt, `failedStartKeepsBackups` | the same, `/_start` without a response | kept |
| DatabaseBackupsTests.swift, `testStartDeletesBackups` | `startChat` on the recorded responses | deleted |
| DatabaseBackupsTests.swift, `testFailedStartKeepsBackups` | the same, `/users` without a response | kept |
| DatabaseBackupsTests.swift, `testStartFromDatabaseViewDeletesBackups` | `DatabaseView.startChat` on the recorded responses | deleted |
| DatabaseBackupsTests.swift, `testFailedStartFromDatabaseViewKeepsBackups` | the same, `/_start` without a response | kept |

The desktop tests run with `XDG_DATA_HOME`, `XDG_CONFIG_HOME` and `AppData` in common/build,
so that they leave the app's own files unchanged.
The iOS start functions start the receive loop.
In the tests, `recvSimpleXMsgData` of SimpleXChat/API.swift replaces the core's receive function,
as `sendSimpleXCmdStr` replaces its command function.
Tear-down awaits the end of the loop, `ChatReceiver.receiveLoop`, before it restores the function.
`testStartDeletesBackups` awaits the end of the badge check that `startChat` starts,
before tear-down restores the command function.
