# Reproducible Android builds of 7.1 releases

## Problem

For v7.1.5, scripts/simplex-chat-reproduce-builds-android.sh reports "Failed to verify simplex-aarch64.apk!" and stops before armv7a.

## Cause

The rebuilt APK and the released APK contain the same entries: name, CRC-32, size, compression and timestamp are equal for both architectures; the released APK adds only the v1 signature files in META-INF.

The ZIP padding of stored entries differs:

| APK | Padding of stored entries |
|---|---|
| released v7.1.5 | extra field 0xd935, as apksigner of build tools 35.0.0-rc1 and later writes it |
| rebuilt, after `repro-apk zipalign --page-size 16` | zero bytes |

`verify_apk` aligns with zero bytes for every release since #7196. The padding of the released aarch64 APKs:

| Release | Padding |
|---|---|
| v6.5.5<br>v6.5.6<br>v7.0.0 | zero bytes |
| v7.0.1 | 0xd935 |
| v7.0.2<br>v7.0.3<br>v7.0.4 | zero bytes |
| v7.1.0<br>v7.1.2<br>v7.1.3<br>v7.1.4<br>v7.1.5 | 0xd935 |

## Change

scripts/simplex-chat-reproduce-builds-android.sh, `verify_apk`: the padding of the released APK, as `repro-apk zipalignment` reports it, selects the alignment of the rebuilt APK.

| `files with apksigner padding` of the released APK | `repro-apk zipalign` |
|---|---|
| 0 | `--page-size 16` |
| 1 or more | `--page-size 16 --pad-like-apksigner` |

```mermaid
flowchart LR
  D["released APK"] -->|"repro-apk zipalignment"| P{"files with<br>apksigner padding"}
  P -->|"0"| Z["zipalign --page-size 16"]
  P -->|"1 or more"| A["zipalign --page-size 16<br>--pad-like-apksigner"]
  B["rebuilt APK"] --> Z
  B --> A
  Z --> C["apksigcopier copy"]
  A --> C
  C --> H["sha256 compared<br>with the released APK"]
```

## Verification

`verify_apk` of this branch, run with repro-apk 0.3.0, apksigcopier 1.1.1 and Python 3.12, the versions of Dockerfile.build, on the APKs of a run of the script against v7.1.5:

| APK | stable | this branch |
|---|---|---|
| v7.1.5 aarch64 | differs | reproduced |
| v7.1.5 armv7a | not reached | reproduced |
| zero-padded APK: the rebuilt aarch64 APK with the v7.1.5 signature, aligned as on stable | reproduced | reproduced |
