# Names: changes of the unavailable list are kept and answered

Repository: simplex-chat/simplex-chat, apps/simplex-store-service, scripts/store-service.
Branch: `ab/unavailable-list-write`, from `master`.

## Problem

- `compose.yml` mounts `./config` read-only at `/etc/simplex-store-service`, and the ini example places the
  list there. `/unavailable` and `/available` fail when they write the file: the group has no answer, the
  error is logged, and the name stays orderable.
- `/unavailable` appends to the file. After a file without a final newline, the new entry is joined to the
  last one, and at the next start the two are one other entry.

## Change

```
/unavailable, /available
  file            rewritten whole to <file>.new, one entry a line, then renamed over <file>
  write failed    the list in memory is unchanged; the reason is logged as an error;
                  answer: Nothing changed: the list could not be written, its reason is in the service's log.

compose.yml
  ./lists         mounted writable at /var/lib/simplex-store-service, made by Docker when absent

ini examples
  unavailable_file = /var/lib/simplex-store-service/unavailable.txt
```

A deployment with the list at another path is started as before.

```mermaid
flowchart LR
  cmd["/unavailable, /available"] --> new["file.new"]
  new -->|"renamed"| file["unavailable_file"]
  file --> mem["list in memory"]
  new -->|"not written"| refused["answered: nothing changed"]
```

## Code

```
StoreService.Names.Unavailable
  ListRefusal
    LRNotWritten
  rewriteList    FilePath -> ([Text] -> [Text]) -> IO ()
```

## Tests

| Test | Module |
|---|---|
| an entry added after a file without a final newline is a line of its own | NamesOrdersTests |
| an addition and a removal that cannot be written are refused and change nothing | NamesOrdersTests |
| the answer of `//unavailable` when the file cannot be written | GroupIntegrationTests |
