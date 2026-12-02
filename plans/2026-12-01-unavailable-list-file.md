# Names: changes of the unavailable list are kept and answered

Repository: simplex-chat/simplex-chat, apps/simplex-store-service, scripts/store-service.
Branch: `ab/name-check`, from `master`, with the name check and the report.

## Result

- `/unavailable` and `/available` change the list in the deployment of `compose.yml`, and answer when the
  file cannot be changed.
- Each entry added is a line of its own.
- The start logs the number of entries, or that the file does not exist.

## Change

```
/unavailable
  file            the entry appended, after a newline when the file does not end with one
  file gone       with entries in memory, refused
  append failed   the list in memory is unchanged; the reason is logged as an error;
                  answer: Nothing changed: the list's file could not be changed, the reason is in the service's log.

/available
  file            rewritten to <file>.new without the entry, then renamed over <file>
  write failed    as /unavailable

start
  file read       note: names: <n> entries in unavailable_file <path>
  no file         warning: names: unavailable_file <path> does not exist, the list is empty
  read failed     the start is stopped

compose.yml
  ./lists         mounted writable at /var/lib/simplex-store-service, made by Docker when absent

ini examples
  unavailable_file = /var/lib/simplex-store-service/unavailable.txt
```

A deployment with the list at another path is started as before. The move of a list from `config/`, also
into a folder that Docker created as root, is in the README, "Deployment".

```mermaid
flowchart LR
  add["/unavailable"] -->|"appended"| file["unavailable_file"]
  remove["/available"] -->|"file.new renamed"| file
  file -->|"changed"| mem["list in memory"]
  file -->|"not changed"| refused["answered: nothing changed"]
```

## Threat model

| Who | Can | Limited by |
|---|---|---|
| an operator | change the list | the commands of the console and of the managed group, as before |
| the service | write to its folders | `./lists` writable, `./config` read-only, so the ini and the keys stay unchanged |

## Code

```
StoreService.Names.Unavailable
  ListRefusal
    LRNotWritten
  readListFile    FilePath -> IO (Maybe Text)
```

## Tests

| Test | Module |
|---|---|
| an entry added after a file without a final newline is a line of its own | NamesOrdersTests |
| a removal that cannot be written, and an addition to a file gone since the start, are refused and change nothing | NamesOrdersTests |
| the start's log of an absent file and of the number of entries; a failed read | NamesOrdersTests |
| the answer of `//unavailable` when the file cannot be changed | GroupIntegrationTests |
