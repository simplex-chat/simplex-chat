# Names: operators are told of registered names on the unavailable list

Repository: simplex-chat/simplex-chat, apps/simplex-store-service.
Branch: `ab/report-unavailable-names`, from `master`.

## Result

The operators' group is told of each registered name that matches an entry of `[names] unavailable_file`
(#8349), whichever client of the contracts registered it.

## Report

Every hour, and at the start, with `unavailable_file` set:

```
labels      the names registered at the latest block, not expired, with their labels
listed      those whose label matches an entry of the list, by the comparison of an order
new         those absent from name_listed_reports
stored      new inserted, and rows not listed now deleted, in one transaction
message     logged as a warning, and posted in the managed group with [group]:
            names: registered on chain and on the unavailable list: alicebakery.simplex, bobsbakery.simplex
            one message for each 100 names
name        <label>.<tld> for a label that the store sells, else node 0x<namehash>
failure     a failed chain read is logged, and the next check is made in an hour
```

- Subnames are not checked.
- A name is reported once while it stays registered and listed, also over restarts.
- A name whose message could not be sent is not reported again.
- The report requires no `metrics_port`, and reads no records and no subnames: 3 reads for each name, at most
  16 at once.
- Nothing is done to the name.

```mermaid
stateDiagram-v2
  [*] --> unlisted
  unlisted --> listed: registered and matching an entry, reported
  listed --> listed: next checks and restarts
  listed --> unlisted: expired, ended, or its entry removed
```

## Schema

Migration `20261201_listed_reports`, SQLite and Postgres:

```
name_listed_reports
  node   BLOB, BYTEA on Postgres, PRIMARY KEY
```

## Code

```
StoreService.Names.Census
  registeredLabels    Contracts -> IO (Either ChainError [(Hex32, Text)])
                      namehash and label, the first part of registeredNames
  a label that is not UTF-8 is read with its other bytes replaced, in both

StoreService.Names.Store
  claimListedReports  DB.Connection -> Set Hex32 -> IO (Set Hex32)
                      the listed names not reported before

StoreService.Names.Worker
  reportListedNames   Worker -> IO ()
  runListedReports    Worker -> IO (), a names lane with unavailable_file
```

## Rollback

An earlier build does not start on the migrated database with `--yes-migrate`. Run once without it, it asks
to roll back `20261201_listed_reports`, and starts after `y`.

## Tests

| Test | Module |
|---|---|
| listed names reported once, also after a restart, by label or by node; an expired name and an unlisted one left out | NamesWorkerTests |
| an entry added later; an entry removed and added again | NamesWorkerTests |
| 150 listed names in two messages | NamesWorkerTests |
| a failed read logged, reporting nothing | NamesWorkerTests |
| the lane's report posted in the group at the start, without `metrics_port` | GroupIntegrationTests |
| the migration down and up | NamesStoreTests |
