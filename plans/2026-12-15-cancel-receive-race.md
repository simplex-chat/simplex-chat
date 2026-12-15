# Events of a cancelled download

## Problem

`/fc` of a file being received holds the file lock
while it deletes the agent's download and removes the agent file ID from the file (`CancelFile`, Commands.hs).
The agent can still emit events of the download:
the progress of a chunk received during the cancel,
and of a chunk that the agent selected for download in a transaction that did not see the deletion.
An event is processed in the locks of the file's chat and of the file,
and the file is found by the event's agent file ID before the locks are taken (`processAgentMsgRcvFile`, Subscriber.hs).

- An event found after the agent file ID is removed reports `SERcvFileNotFoundXFTP`:
  the CLI prints `chat db error: SERcvFileNotFoundXFTP`, and the apps add it to the chat console.
- An event found before the removal and processed after it finds no user by the removed agent file ID:
  the agent file is deleted again, and the error is `CENoRcvFileUser`,
  which the CLI prints only at log level error,
  and the migration screens of the apps show as a failed download.

"cancel receiving file, repeat receive" expects one `SERcvFileNotFoundXFTP` after `/fc`.
It ran 200 times in each configuration, with traces of the agent's download and of the core,
in evgeny-simplex/simplex-chat runs 49479072620 and 49479076596.
Medians of the 200 runs:

| Configuration | Failed | Download of chunk 1 | Chunk 1 received after the cancel took the file lock | The cancel holds the file lock |
|---|---|---|---|---|
| PostgreSQL, simplexmq with TCP_NODELAY | 26 | 175 ms | 51 ms | 37.7 ms |
| PostgreSQL | 0 | 252 ms | 133 ms | 34.4 ms |
| SQLite, simplexmq with TCP_NODELAY | 0 | 153 ms | 45 ms | 3.8 ms |
| SQLite | 0 | 194 ms | 92 ms | 1.5 ms |

The last column counts the 176, 196, 198 and 200 runs whose cancel did not overlap the cancel of a parallel run.

In each failed run, the event of chunk 1 was found before the removal and reported `CENoRcvFileUser`.
In each of the 774 other runs, the event was not found.

With `SERcvFileNotFoundXFTP` reported in both cases (run 49486776032, PostgreSQL with TCP_NODELAY),
3 of 200 runs failed with two errors after `/fc`:
the event of chunk 1, and the event of chunk 2,
which the agent selected for download in a transaction that did not see the deletion.

## Change

The core reports no error for an event whose file is not found by its agent file ID;
it reports none for an event of a sent file in the same case either (`processAgentMsgSndFile`).
An event found before the removal and processed after it deletes the agent file again, as before, without an error.
The test expects no line after the cancel.

```mermaid
sequenceDiagram
  participant W as agent, download
  participant E as core, agent events
  participant C as core, /fc
  C->>C: file lock
  C->>W: delete the agent file
  W-->>E: RFPROG of a chunk received during the cancel
  E->>E: file found by the agent file ID
  C->>C: agent file ID removed, file lock released
  E->>E: chat and file locks
  E->>E: user not found by the agent file ID
  E->>W: delete the agent file
  Note over E: before: CENoRcvFileUser<br/>after: no error
  W-->>E: RFPROG of a chunk selected before the deletion was seen
  E->>E: file not found by the agent file ID
  Note over E: before: SERcvFileNotFoundXFTP<br/>after: no error
```

## Tests

- "cancel receiving file, repeat receive", 200 times with the traces,
  on PostgreSQL and SQLite, with simplexmq with TCP_NODELAY.
- The reduced build, with the file tests on SQLite and PostgreSQL.
