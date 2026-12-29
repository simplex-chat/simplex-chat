# Decisions

## State held by the core

- D1, 29 December 2026, in conversation.
  The state that the apps show, and its logic, are held by the core in shared C memory, not in the Haskell heap,
  and are read by the apps' native views through generated Kotlin and Swift classes, without JSON.
  The apps' commands for that state become actions that never block the main thread. Shapes R6.

## The subscription indicator

- D2, 29 December 2026, in conversation.
  The subscription indicator's state is kept in memory beside the database,
  so that it is not read from the database every second; statistics stay saved in the database. Shapes R1, R2, R4.
