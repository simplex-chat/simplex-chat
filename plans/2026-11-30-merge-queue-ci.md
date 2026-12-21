# CI for the merge queue

## Problem

Approved pull requests fall behind master and are updated by hand before they merge. Branch protection can require only named checks, so a list of the matrix's checks would be kept by hand.

## Decisions

- `build.yml` runs on every pull request; the changed scopes decide which jobs run, as `maybe-release` already computes them. The path filter is removed.
- `build.yml` runs in the merge queue of every protected branch (`merge_group`, `checks_requested`), as on a pull request ready for review: the full matrix, the whole test suite, the scopes of the queue commit's changes over its first parent.
- `branch`, which only the cache keys read, keeps its value for pull requests, pushes and dispatches; in a queue run it is the target's full ref, `merge_group.base_ref`, and the run restores the newest cache of its toolchain through the fallback key.
- The last job, `all-ok`, needs every other job, runs in every run, a cancelled one included (`if: always()`), and fails when one of them failed or was cancelled.
- `test_all_ok_needs_every_other_job_of_build_yml` keeps its `needs` complete.
- Branch protection of each protected branch, set by the owner after the merge:
  - require merge queue;
  - required check `all-ok`;
  - dismiss stale approvals;
  - require approval of the most recent reviewable push.

## Flow

```mermaid
sequenceDiagram
  participant A as Author
  participant G as GitHub
  participant C as build.yml
  A->>G: push to a pull request
  G->>C: pull_request run
  C-->>G: all-ok
  A->>G: approval, then Merge when ready
  G->>C: merge_group run on master and the queue ahead
  C-->>G: all-ok
  G->>G: squash merge into master
```

## Open

- A queue run whose tree equals the pull request's tested tree could reuse its result; not built.
