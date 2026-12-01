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
name        <label>.<tld> for a label that the store sells, else label hash 0x<keccak256 of the label>,
            the name's token ID in the registrar
failure     a failed chain read is logged, and the next check is made in an hour
```

- Subnames are not checked.
- A name is reported once while the checks find it registered and listed, also over restarts.
- A name whose message was not sent, or not before an exit, is not reported again; the log has it.
- A name that is ended and registered again between two checks is not reported again. The README tells the
  operators to reserve a name on chain before its registration is ended.
- The report requires no `metrics_port`, and reads no records and no subnames: 3 reads for each name, at most
  16 at once.
- Nothing is done to the name.

```mermaid
stateDiagram-v2
  [*] --> unlisted
  unlisted --> listed: registered and matching an entry, reported
  listed --> listed: next checks and restarts
  listed --> unlisted: found expired, ended or without its entry at a check
```

## Schema

Migration `20261201_listed_reports`, SQLite and Postgres:

```
name_listed_reports
  label_hash   BLOB, BYTEA on Postgres, PRIMARY KEY
```

## Code

```
StoreService.Names.Census
  registeredLabels    Contracts -> IO (Either ChainError [(LabelHash, Text)])
                      the names of registeredNames
  labels of names and subnames are read with the bytes that are not UTF-8 replaced, in both

StoreService.Names.Store
  claimListedReports  DB.Connection -> Set LabelHash -> IO (Set LabelHash)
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
| listed names reported once, also after a restart, by label or by label hash; an expired name and an unlisted one left out | NamesWorkerTests |
| an entry added later; an entry removed and added again | NamesWorkerTests |
| 150 listed names in two messages | NamesWorkerTests |
| a failed read logged, reporting nothing | NamesWorkerTests |
| the lane's report posted in the group at the start, without `metrics_port` | GroupIntegrationTests |
| the migration down and up | NamesStoreTests |
| a label of a subname with bytes that are not UTF-8 | NamesSignatureTests |
