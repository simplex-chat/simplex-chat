# Names: operators are told of registered names on the unavailable list

Repository: simplex-chat/simplex-chat, apps/simplex-store-service.
Branch: `ab/report-unavailable-names`, from `master`.

## Problem

The store refuses orders of names on the list of `[names] unavailable_file` (#8349), and `/unavailable`
answers the names it sold that match a new entry. A name registered with another client of the contracts is
absent from that answer, and the operators learn of it only from others.

## Report

Every hour, and at the start, with `unavailable_file` set:

```
labels      the names registered at the latest block, not expired, with their labels
listed      those whose label matches an entry of the list, by the comparison of an order
new         those not listed at the previous check
message     logged as a warning, and posted in the managed group with [group]:
            names: registered on chain and on the unavailable list: alicebakery.simplex, bobsbakery.simplex
            one message for each 100 names
name        <label>.<tld> for a label that the store sells, else node 0x<namehash>
failure     a failed chain read is logged; the listed names of the previous check are kept
```

- Subnames are not checked.
- A name is reported once while it stays registered and listed, and again after a restart.
- The report requires no `metrics_port`, and reads no records and no subnames.
- Nothing is done to the name.

```mermaid
stateDiagram-v2
  [*] --> unlisted
  unlisted --> listed: registered and matching an entry, reported
  listed --> listed: next checks
  listed --> unlisted: expired, ended, or its entry removed
  listed --> [*]: restart, reported again
```

## Code

```
StoreService.Names.Census
  registeredLabels   Contracts -> IO (Either ChainError [(ByteString, Text)])
                     namehash and label, the first part of registeredNames
  a label that is not UTF-8 is read with its other bytes replaced

StoreService.Names.Worker
  reportListedNames  TVar (Set ByteString) -> Worker -> IO ()
  runListedReports   Worker -> IO (), a names lane with unavailable_file
```

## Tests

| Test | Module |
|---|---|
| listed names reported once, by label or by node; an expired name and an unlisted one left out | NamesWorkerTests |
| an entry added later; an entry removed and added again | NamesWorkerTests |
| 150 listed names in two messages | NamesWorkerTests |
| a failed read logged, reporting nothing | NamesWorkerTests |
