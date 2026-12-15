# Events of a cancelled download

## Problem

While the core processes `/fc` of a file being received, it holds the file lock,
deletes the agent's download and removes the agent file ID from the file (`CancelFile`, Commands.hs).
The agent can still emit events of the download:
the progress of a chunk received during the cancel,
and of a chunk that the agent selected for download in a transaction that did not see the deletion.
An event is processed in the locks of the file's chat and of the file,
and the file is looked up by the event's agent file ID before the locks are acquired
(`processAgentMsgRcvFile`, Subscriber.hs).

- For an event looked up after the agent file ID is removed, the core reports `SERcvFileNotFoundXFTP`:
  the CLI prints `chat db error: SERcvFileNotFoundXFTP`, and the apps add it to the chat console.
- For an event looked up before the removal and processed after it, the core finds no user by the removed agent file ID:
  it deletes the agent file again and reports `CENoRcvFileUser`,
  which the CLI prints only at log level error,
  and which the migration screens of the apps show as a failed download.

"cancel receiving file, repeat receive" checks that one `SERcvFileNotFoundXFTP` follows `/fc`.
It ran 200 times in each configuration, with traces of the agent's download and of the core,
in evgeny-simplex/simplex-chat runs 49479072620 and 49479076596.
Medians of the 200 runs:

| Configuration | Failed | Download of chunk 1 | Chunk 1 received after the cancel acquired the file lock | The cancel holds the file lock |
|---|---|---|---|---|
| PostgreSQL, simplexmq with TCP_NODELAY | 26 | 175 ms | 51 ms | 37.7 ms |
| PostgreSQL | 0 | 252 ms | 133 ms | 34.4 ms |
| SQLite, simplexmq with TCP_NODELAY | 0 | 153 ms | 45 ms | 3.8 ms |
| SQLite | 0 | 194 ms | 92 ms | 1.5 ms |

The last column counts the 176, 196, 198 and 200 runs whose cancel did not overlap the cancel of a parallel run.
The race does not depend on TCP_NODELAY of simplexmq master-914, which only shortens the download:
master has the same code, and the test fails whenever a chunk completes while the cancel holds the file lock.

In each failed run, the core looked up the event of chunk 1 before the removal and reported `CENoRcvFileUser` for it.
In each of the 774 other runs, the core did not find the file of the event.

With `SERcvFileNotFoundXFTP` reported in both cases (run 49486776032, PostgreSQL with TCP_NODELAY),
3 of 200 runs failed with two errors after `/fc`:
one for the event of chunk 1, and one for the event of chunk 2,
which the agent selected for download in a transaction that did not see the deletion.

## Change

The core reports no error for an event whose file is not found by its agent file ID,
as for an event of a sent file in the same case (`processAgentMsgSndFile`).
For an event looked up before the removal and processed after it,
the core deletes the agent file again, as before, and reports no error.
The test checks that no line follows the cancel.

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

- "cancel receiving file, repeat receive", 200 times in each job, on PostgreSQL and SQLite:
  - with the traces, and simplexmq with the traces of evgeny-simplex/simplexmq
    e9a85753 (06cbad2c, the pin of master-914) and aa26e7b3 (c9bb99ff of simplexmq master-914, with TCP_NODELAY);
  - without the traces, with simplexmq c9bb99ff;
  - the test of this change on the core of master-914.
- The reduced build, with the file tests on SQLite and PostgreSQL.

## Results

Runs of evgeny-simplex/simplex-chat, failed of 200:

| Run | Core | simplexmq | PostgreSQL | SQLite |
|---|---|---|---|---|
| 49479076596, traces | master-914 | with TCP_NODELAY | 26 | 0 |
| 49479072620, traces | master-914 | without TCP_NODELAY | 0 | 0 |
| 49486776032, traces | `SERcvFileNotFoundXFTP` in both cases | with TCP_NODELAY | 3 | 0 |
| 49499675532, traces | this change | with TCP_NODELAY | 0 | 0 |
| 49499680327 | this change | c9bb99ff | 0 | 0 |
| 49499774160 | master-914, the test of this change | 06cbad2c | 199 | 200 |

- Run 49499675532, PostgreSQL: in 31 runs the core processed an event looked up before the removal of the agent file ID,
  in 3 runs two events, and in 166 runs one event whose file it did not find;
  SQLite: one event whose file it did not find, in each run.
- Run 49499774160: each of the 399 failures read `chat db error: SERcvFileNotFoundXFTP`
  in place of the next expected line.
- Reduced build 49499685028 at f2eb6e65c, the code of this change: the 58 file tests passed on SQLite and PostgreSQL.
  Its ios-sim job was not given a macOS runner.
