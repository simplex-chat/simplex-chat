# Subscription indicator from the core's model

## Problem

The subscription indicator beside the chat list's title is refreshed by each app asking the core every second
while the list is shown.
Each answer reads all users from the database, counts the agent's subscriptions and is encoded as JSON;
the counts are then decoded and applied on the app's main thread.
Users see no change from this pull request.

## Rules

- R1. The indicator shows the totals of all users except hidden ones, the active user always included;
  the totals are updated when the agent's subscription state changes, without a request from the app (D2).
- R3. The counts of a hidden user are left out, unless that user is active, as today.
- R4. No database read is made for a refresh: the users' hidden flags are kept in memory beside the database (D2).
- R5. While a desktop controls a phone, the indicator of that phone keeps today's requests to it.
- R6. The state shown is held by the core in shared memory in two versions;
  the apps' main threads read it without calling into the core (D1).
