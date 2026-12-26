# Release script

## Problem

A public release commit is written by hand: version names and build numbers in gradle.properties and project.pbxproj,
and the file names of the iOS core library.
Alphas build one above master's numbers and release.json's, so an alpha can take the numbers of a release made on stable.

## Decisions

- D1. A standalone script, outside the alpha release scripts, changes only local files:
  version names, build numbers and the iOS core library names. It commits nothing.
- D2. The apps are uploaded to the App Store and Google Play, and their processing is confirmed, before the commit.
- D3. The release commit and its tag follow the uploads;
  the tag run of build.yml records the release's build numbers in release.json of simplex-chat-test.
- D4. The script's commands:
  - `stable`: the version of the last stable release, its patch component one higher;
  - `beta`: the open beta's next beta number, or the first beta of the version after the last stable release;
  - `stable new`: the stable release of the open beta's version;
  - `tag`: the tag of the version of the release commit at HEAD, and a failure for any other commit.
- D5. iOS versions have no beta suffix, and versions have no trailing zero patch component.

## Versions

| Command | Last releases | Android and desktop | iOS | Tag |
|---|---|---|---|---|
| `beta` | v7.1.10 | 7.2-beta.0 | 7.2 | v7.2.0-beta.0 |
| `beta` | v7.1.10, v7.2.0-beta.0 | 7.2-beta.1 | 7.2 | v7.2.0-beta.1 |
| `stable new` | v7.1.10, v7.2.0-beta.3 | 7.2 | 7.2 | v7.2.0 |
| `stable` | v7.1.10, v7.2.0-beta.3 | 7.1.11 | 7.1.11 | v7.1.11 |
| `stable` | v7.2.0 | 7.2.1 | 7.2.1 | v7.2.1 |

The last releases are the `v*` tags of simplex-chat/simplex-chat.
A beta is open when its version is above the last stable release's.

## Build numbers

| Number | Value |
|---|---|
| Android | one above the highest of HEAD's, the working tree's and release.json's, and at least two above the last stable release's |
| desktop | one above the highest of HEAD's, the working tree's and release.json's |
| iOS | one above the highest of HEAD's, the working tree's and release.json's |

- The commands take the platforms to change, all three by default.
- A command run again before the commit raises the numbers of its platforms again, for an upload whose processing failed.
- The script prints the commit subject, as `7.2-beta.0: android 417, desktop 189, ios 387`,
  naming the platforms whose numbers differ from HEAD's.

## Sequence

```mermaid
sequenceDiagram
  participant R as Releaser
  participant S as scripts/release.py
  participant A as App Store, Google Play
  participant G as simplex-chat
  participant B as build.yml
  participant T as simplex-chat-test
  R->>S: beta, stable or stable new
  S->>G: v* tags read
  S->>T: release.json read
  S->>R: names, numbers, iOS core library names in local files; commit subject
  R->>A: uploads, processing confirmed
  R->>G: release commit
  R->>S: tag
  S->>R: tag of HEAD's version
  R->>G: commit and tag pushed
  G->>B: tag run
  B->>T: build numbers written to release.json, after approval in internal-release
```

## Changes

| File | Change |
|---|---|
| scripts/release.py | the commands |
| scripts/test_release.py | the commands in temporary git repositories, with the iOS scripts |
| scripts/ci/packages_release.py, scope-tests.sh, test_packages_release.py | scope `release` |
| .github/workflows/build.yml | job `release-numbers` on `v*` tags, in all-ok's needs |
| scripts/ci/internal-release/build-numbers.sh, test_internal_release.py | `bump` removed |
| docs/contributing/RELEASES.md, docs/CONTRIBUTING.md | app release |
| scripts/ci/README.md, docs/contributing/TESTS.md | scope `release`; the numbers of public releases; `v*` tags in the environment internal-release |

## Questions

- Q1. The script's name and language: scripts/release.py, in Python, as scripts/ci/packages_release.py.
- Q2. The platform arguments, and a second run before the commit raising the numbers of the named platforms.
- Q3. The `v*` tags admitted to the environment internal-release, for the job `release-numbers`,
  which waits for the approval there.
- Q4. The flatpak release entry of a stable release: written by hand, or copied by the script from the previous entry.
