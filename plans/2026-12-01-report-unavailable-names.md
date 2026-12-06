# Names: operators are told of registered names on the unavailable list

Repository: simplex-chat/simplex-chat, apps/simplex-store-service.
Branch: `ab/name-check`, from `master`, with the name check and the list's file.

## Result

The operators' group is told of each registered name that matches an entry of `[names] unavailable_file`
(#8349), whichever client of the contracts registered it.

## Report

Every hour, and at the start, with `unavailable_file` set:

```
labels      the names registered at the latest block, not expired, with their labels;
            a name renewed in its grace period, after its expiry, is reported again
listed      those whose label matches an entry of the list as it is when the check starts,
            by the comparison of an order, with the disputeUntil of each at that block
new         those absent from name_listed_reports, or there with another dispute_until
stored      new inserted, and rows not listed now deleted, in one transaction
message     logged as a warning, and posted in the managed group with [group]:
            names: registered on chain and on the unavailable list: alicebakery.simplex, bobsbakery.simplex
            one message for each 100 names
name        <label>.<tld> for a label of at most 63 lower-case ASCII letters and digits joined by single hyphens,
            as SimpleX clients parse a label, else label hash 0x<keccak256 of the label>, the name's token ID in the registrar;
            followed by (disputeUntil <seconds>) for a registration with a dispute period
empty list  no chain reads; the stored names are deleted, as none is listed
failure     a failed check is logged, and the next check is made in an hour;
            the 3rd failed check in a row is also posted in the group
```

- Subnames are not checked.
- Each registration of a name is reported once while the checks find it listed, also over restarts. The
  registrar changes `disputeUntil` only in `unregister` and in a later registration.
- Each message is logged as a warning before it is posted, and its names are stored before both, so a name whose
  message fails or is interrupted by an exit is not reported again.
- The report requires no `metrics_port`, and reads no records and no subnames: 3 reads for each name and one
  more for each listed name, at most 16 at once.
- Nothing is done to the name.

```mermaid
stateDiagram-v2
  [*] --> unlisted
  unlisted --> listed: registered and matching an entry, reported
  listed --> listed: next checks and restarts
  listed --> listed: registered again, reported
  listed --> unlisted: found expired, ended or without its entry at a check
```

## Schema

Migration `20261206_listed_reports`, SQLite and Postgres:

```
name_listed_reports
  label_hash      BLOB, BYTEA on Postgres, PRIMARY KEY
  dispute_until   INTEGER, BIGINT on Postgres, NULL for a registration without a dispute period
```

## Code

```
StoreService.Names.Census
  listedNames         Contracts -> (Text -> Bool) -> IO (Either ChainError [ListedName])
                      the names of registeredNames whose label is listed
  labels of names are read with the bytes that are not UTF-8 replaced, also for the metrics

StoreService.Names.Store
  ListedRegistration
    lrLabelHash       LabelHash
    lrDisputeUntil    Maybe SystemSeconds
  ListedName
    lnRegistration    ListedRegistration
    lnLabel           Text
  claimListedReports  DB.Connection -> [ListedName] -> IO [ListedName]
                      the names whose registration was not reported before, in their order

StoreService.Names.Unavailable
  unavailableNow      Unavailable -> IO (Maybe (Text -> Bool)), the list as it is now, Nothing when empty

StoreService.Names.Label
  isClientLabel       SimplexTLD -> Text -> Bool, a label as SimpleX clients parse it, lower-case;
                      validLabel adds the store's lengths

StoreService.Names.Worker
  reportListedNames   Worker -> Int -> IO Int, the checks failed in a row before and after it
  listedCheckFailed   Worker -> (Text -> IO ()) -> Int -> Text -> IO Int, logged, and posted at the 3rd in a row
  runListedReports    Worker -> IO (), a names lane; an exception is a failed check, logged as an error
```

## Threat model

| Who | Can | Limited by |
|---|---|---|
| a registrant | put any text in a label, to be shown to the operators | a label other than lower-case ASCII letters and digits joined by single hyphens shown by its hash, so a shown name is the one clients resolve |
| a registrant | register many listed names, to flood the group | the rent of each name; one message for each 100 names |
| a registrant | stop the hourly check by a label that is not UTF-8 | such bytes replaced |
| the service's node | answer wrongly, or fail | a report is a notice, and nothing is done to a name; a failed read reports nothing, and the 3rd failed check in a row is posted in the group |
| the service's node | answer a huge `totalSupply`, so that the check reads without end | the node is trusted, as for every chain decision of the service |
| the operators | learn which registered names are listed | the labels are public on chain |

## Order

`20261125_invoice_address_proof` of #8344 is dated before `20261202_names_sale` of master and
`20261206_listed_reports`, so it is renamed to a date after the last migration when #8344 is merged: a service
does not start on a database where a later migration ran before it.

## Rollback

An earlier build does not start on the migrated database with `--yes-migrate`. Run once without it, it asks
to roll back `20261206_listed_reports`, and starts after `y`.

## Tests

| Test | Module |
|---|---|
| listed names reported once, also after a restart, by label or by label hash; a short label by its label, the same in capitals by its hash; an expired name and an unlisted one left out | NamesWorkerTests |
| a registration with a dispute period reported with its `disputeUntil` | NamesWorkerTests |
| no chain read while the list is empty; the list emptied, then an entry added again, reporting its names again | NamesWorkerTests |
| an entry added later; an entry removed and added again; a name registered again | NamesWorkerTests |
| 150 listed names in two messages | NamesWorkerTests |
| a failed read logged, reporting nothing; the 3rd failed check in a row posted; the next check reporting nothing again | NamesWorkerTests |
| the lane's report posted in the group at the start, without `metrics_port` | GroupIntegrationTests |
| the migration down and up | NamesStoreTests |
