# Subscription status from the core's model

## Problem

The subscription indicator in the chat list's title, and the servers summary it opens,
are refreshed by each app asking the core every second while they are shown.
Each answer reads all users from the database, counts the agent's subscriptions and is encoded as JSON;
the counts are then decoded and applied on the app's main thread.
The logic of what they show is written twice, in Kotlin and in Swift.

## User stories

- U1. A user with the chat list open sees the indicator change as soon as the subscriptions change:
  connected, connecting or disconnected.
- U2. A user who opens the servers summary sees each server's sessions, subscriptions and statistics,
  refreshed while the summary is open.
- U3. A user with hidden profiles sees no counts of those profiles, unless a hidden profile is the active one.

## Product surface

Unchanged: the indicator beside the title of the chat list, and the servers summary sheet with its server details,
on Android, desktop and iOS.

## Principles and rules

- R1 (U1). The indicator shows the totals of all users except hidden ones, the active user always included;
  the totals are updated when the agent's subscription state changes, without a request from the app (D2).
- R2 (U2). The servers summary is computed by the core once per second while it is open and the app is visible (D2).
- R3 (U3). The counts of a hidden user are left out, unless that user is active, as today.
- R4 (U1, U2). No database read is made for a refresh: the users are kept in memory beside the database;
  the active user's servers are read when the summary opens, when the active user changes and when the servers change;
  statistics stay saved in the database as today (D2).
- R5 (U1, U2). While a desktop controls a phone,
  the indicator and the summary of that phone keep today's requests to it.
- R6 (U1, U2). The state shown is held by the core in shared memory in two versions;
  the apps' main threads read it without calling into the core (D1).

## System design

```mermaid
flowchart TB
  subgraph core["Core (Haskell threads)"]
    agent["Agent's subscription state (STM)"]
    users["Users kept in memory"]
    writer["Model writer: the only writer"]
    action["Action thread"]
  end
  subgraph memory["Shared memory, owned by the core"]
    back["Back version"]
    swap(("Swap"))
    front["Front version"]
    queue["Action queue"]
  end
  subgraph app["App: main thread"]
    refl["Generated classes: Kotlin and Swift"]
    views["Indicator and servers summary, as today"]
  end
  agent --> writer
  users --> writer
  writer -->|"one batch per call"| back
  back --- swap --- front
  front -->|"read, no call into the core"| refl
  swap -->|"changed entries"| refl
  refl --> views
  views -->|"summary shown, app visible"| queue
  queue -->|"wake"| action
  action --> writer
```

- The writer waits in one STM transaction for a change of the totals, and writes them into the back version.
- The main thread exchanges the two versions on each wake,
  and notifies the generated classes of the changed entries; the views read the totals through those classes.
- The servers summary is written by the same writer, while the app reports the summary shown and the app visible.

## Core types

```haskell
data SubsTotal = SubsTotal
  { subs :: SMPServerSubs,
    hasSession :: Bool
  }

data ModelAction
  = ServersSummaryShown Bool
  | AppVisible Bool
```

The servers summary is today's `PresentedServersSummary` of src/Simplex/Chat/Stats.hs.
