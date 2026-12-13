# Database copies deleted 7 days after they are made, and shown in the database settings

## Problem

The core copies both databases to `<prefix>_chat.db.bak` and `<prefix>_agent.db.bak` in three cases:

| Copy | Code |
|---|---|
| before migrations, when there are any to apply | simplexmq, Agent/Store/SQLite.hs, `mkBackup` |
| before an archive is imported | src/Simplex/Chat/Archive.hs, `importArchive` |
| before the passphrase changes | src/Simplex/Chat/Archive.hs, `sqlCipherExport` |

The apps delete them only at the first start after a passphrase change.
The copy that migrations make stays until the next migration replaces it: 1.55 GB with 1,000,000 messages.
Users do not see it.

## Change

### Deletion

Each start of the chat that reaches the end of the app's start function deletes the copies made more than 7 days ago.
A copy is dated by its file's modification time: `copyFile` of the directory package copies the content
and the permissions, not the times, so the time is when the copy was made.
A newer copy stays, so a migration that breaks data can still be undone within 7 days.
A start that fails keeps the copies.
A migration error returns before the start, so DatabaseErrorView still offers the restore.
The first start after a passphrase change deletes both copies at once, as before (`shouldDeleteDatabaseBackups`).

| App | Start function | Deletion |
|---|---|---|
| Android, desktop | `ChatController.startChat`, model/SimpleXAPI.kt | after `apiStartChat` |
| iOS | `startChat`, Shared/Model/SimpleXAPI.swift | at the end |
| iOS | `DatabaseView.startChat`, a start from the database settings | after `apiStartChat` |

`deleteDatabaseBackups` takes the time before which a copy is deleted, by default any time,
and `deleteOldDatabaseBackups` passes 7 days before now.
The starts of the iOS extensions and of the temporary database of a device migration delete nothing.

```mermaid
flowchart LR
  M["chatMigrateInit"] -->|"ok"| S["start function"]
  M -->|"migration error"| E["DatabaseErrorView<br>restore offered"]
  S -->|"throws"| K["copies kept"]
  S -->|"returns"| P{"passphrase<br>changed?"}
  P -->|"yes"| A["both copies deleted"]
  P -->|"no"| O{"copy made more<br>than 7 days ago?"}
  O -->|"yes"| D["copy deleted"]
  O -->|"no"| R["copy kept"]
```

### Database settings

While a copy exists, the screen "Database passphrase & export" in all apps shows the section
"Database backup" after the section "Chat database".
The screen "Chat data" is unchanged.

```mermaid
flowchart LR
  C["Chat data"] --> D["Database passphrase & export"]
  D --> S1["Chat database<br>passphrase, export, import, delete"]
  S1 --> S2["Database backup<br>while a copy exists"]
  S2 --> S3["Old database<br>iOS, while it exists"]
  S3 --> S4["Run chat"]
```

| Part | Text |
|---|---|
| row, red, disabled while an operation runs | Delete database backup |
| footer | Made on `<date>`, size `<size of both files>`. Deleted automatically after 7 days. |
| confirmation title | Delete database backup? |
| confirmation text | This backup is the way back if an app update breaks your data. |
| confirmation button | Delete (an existing string) |

The date is the later modification time of the two files.
The screen reads the files when it opens and again after the deletion, so the section goes.

| App | Screen | Preview |
|---|---|---|
| Android, desktop | `DatabaseManagementView` | `PreviewDatabaseManagementView`, the screen |
| iOS | `databaseManagementView` of `DatabaseView`, section `DatabaseBackupSection` | `DatabaseBackupSection_Previews`, the section |

## Tests

The core test `start chat recorded for the apps` records the responses to the start commands
in tests/fixtures/api/database/start.json.
`/_network` is recorded under `/_network NET_CFG`, as each app sends its own configuration.
The tests replay it with `recorded` of RecordedApiTest (Kotlin) and RecordedAPITestCase (iOS),
passing the function that maps a `/_network` command to that key and the request left unanswered.

| Test | Start | Copies made | Copies |
|---|---|---|---|
| DatabaseBackupsTest.kt, `startDeletesOldBackups` | `ChatController.startChat` on the recorded responses | 8 days ago | deleted |
| DatabaseBackupsTest.kt, `startKeepsRecentBackups` | the same | 6 days ago | kept |
| DatabaseBackupsTest.kt, `failedStartKeepsBackups` | the same, `/_start` without a response | 8 days ago | kept |
| DatabaseBackupsTests.swift, `testStartDeletesOldBackups` | `startChat` on the recorded responses | 8 days ago | deleted |
| DatabaseBackupsTests.swift, `testFailedStartKeepsBackups` | the same, `/users` without a response | 8 days ago | kept |
| DatabaseBackupsTests.swift, `testStartFromDatabaseViewDeletesOldBackups` | `DatabaseView.startChat` on the recorded responses | 8 days ago | deleted |
| DatabaseBackupsTests.swift, `testStartFromDatabaseViewKeepsRecentBackups` | the same | 6 days ago | kept |
| DatabaseBackupsTests.swift, `testFailedStartFromDatabaseViewKeepsBackups` | the same, `/_start` without a response | 8 days ago | kept |

The tests set the files' modification time.
The two previews are rendered by the snapshot tests of both apps.
The desktop snapshot test creates both copies, made at `previewDate`, so that the screen shows the section.

The desktop tests run with `XDG_DATA_HOME`, `XDG_CONFIG_HOME` and `AppData` in common/build,
so that they leave the app's own files unchanged.
The iOS start functions start the receive loop.
In the tests, `recvSimpleXMsgData` of SimpleXChat/API.swift replaces the core's receive function,
as `sendSimpleXCmdStr` replaces its command function.
Tear-down awaits the end of the loop, `ChatReceiver.receiveLoop`, before it restores the function.
`testStartDeletesOldBackups` awaits the end of the badge check that `startChat` starts,
before tear-down restores the command function.
