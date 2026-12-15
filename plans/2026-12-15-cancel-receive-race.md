# Error for a download event of a cancelled file

## Problem

`/fc` of a file being received holds the file lock
while it deletes the agent's download and removes the agent file ID from the file (`CancelFile`, Commands.hs).
An event of the agent's download is processed in the locks of the file's chat and of the file,
and the file is found by the event's agent file ID before the locks are taken (`processAgentMsgRcvFile`, Subscriber.hs).

An event emitted for a chunk received during the cancel is found before the agent file ID is removed,
and its locks are taken after.
The user is then looked up by the removed agent file ID and not found:
the agent file is deleted again, and the error is `CENoRcvFileUser`.
The CLI shows this error only at log level error,
and the migration screens of the apps show it as a failed download.
An event found after the removal reports `SERcvFileNotFoundXFTP`.

"cancel receiving file, repeat receive" waits for `SERcvFileNotFoundXFTP` after `/fc`.
It ran 200 times in each configuration, with traces of the agent's download and of the core,
in evgeny-simplex/simplex-chat runs 49479072620 and 49479076596:

Medians of the 200 runs:

| Configuration | Failed | Download of chunk 1 | Chunk 1 received after the cancel took the file lock | The cancel holds the file lock |
|---|---|---|---|---|
| PostgreSQL, simplexmq with TCP_NODELAY | 26 | 175 ms | 51 ms | 37.7 ms |
| PostgreSQL | 0 | 252 ms | 133 ms | 34.4 ms |
| SQLite, simplexmq with TCP_NODELAY | 0 | 153 ms | 45 ms | 3.8 ms |
| SQLite | 0 | 194 ms | 92 ms | 1.5 ms |

The last column counts the 176, 196, 198 and 200 runs whose cancel did not overlap the cancel of a parallel run.

In each failed run, the event of chunk 1 was found before the agent file ID was removed,
and the agent file was deleted a second time after the cancel.
In each of the 774 other runs, the event was not found.

## Change

An event whose user is not found by its agent file ID reports `SERcvFileNotFoundXFTP`,
as an event whose file is not found by it.
The second deletion of the agent file is kept.

```mermaid
sequenceDiagram
  participant W as agent, download
  participant E as core, agent events
  participant C as core, /fc
  C->>C: file lock
  C->>W: delete the agent file
  W-->>E: RFPROG of the chunk in flight
  E->>E: file found by the agent file ID
  C->>C: agent file ID removed, file lock released
  E->>E: chat and file locks
  E->>E: user not found by the agent file ID
  E->>W: delete the agent file
  Note over E: before: CENoRcvFileUser<br/>after: SERcvFileNotFoundXFTP
```

## Tests

- "cancel receiving file while a download event waits", new:
  the test holds bob's lock of the contact alice while bob receives test.pdf,
  and cancels the receipt after the agent completed the download.
  The event of chunk 1 is found before the cancel and waits for the lock;
  after the release, each of the three events reports `SERcvFileNotFoundXFTP`.
  On master-914, the event of chunk 1 reports `CENoRcvFileUser`, and the test fails.
- "cancel receiving file, repeat receive", 200 times with the traces, on PostgreSQL and SQLite,
  with simplexmq of master-914, which sets TCP_NODELAY.
- The reduced build, with the XFTP file tests on SQLite and PostgreSQL.
