# Release script

- `python3 scripts/release.py beta | stable | stable new [android] [desktop] [ios]`
  writes the next version, build numbers and iOS core library names into the local files, and prints the commit subject.
- The apps are uploaded and processed, then committed and tagged by `python3 scripts/release.py tag`.
- The tag run records the build numbers in release.json of simplex-chat-test.

| Command | Last tags | Version | iOS | Tag |
|---|---|---|---|---|
| `beta` | v7.1.10 | 7.2-beta.0 | 7.2 | v7.2.0-beta.0 |
| `beta` | v7.2.0-beta.0 | 7.2-beta.1 | 7.2 | v7.2.0-beta.1 |
| `stable new` | v7.2.0-beta.3 | 7.2 | 7.2 | v7.2.0 |
| `stable` | v7.1.10 | 7.1.11 | 7.1.11 | v7.1.11 |

Build numbers: one above HEAD's, the working tree's and release.json's; Android also two above the last stable release's.

```mermaid
flowchart LR
  S[release.py beta] --> U[uploads processed] --> C[commit, release.py tag, push] --> R[tag run records numbers]
```
