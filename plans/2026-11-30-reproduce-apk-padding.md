# Reproducible Android builds of releases with apksigner padding

## Problem

For v7.1.5, scripts/simplex-chat-reproduce-builds-android.sh reports "Failed to verify simplex-aarch64.apk!" and stops before armv7a.

## Cause

The entries of the rebuilt and the released APKs are equal in name, CRC-32, size, compression and timestamp, for both architectures. Only the v1 signature files in META-INF are added in the released APKs.

The padding of stored entries differs:

| APK | Padding of stored entries |
|---|---|
| released v7.1.5 | extra field 0xd935, as written by apksigner of build tools 35.0.0-rc1 and later ([apksigcopier README](https://github.com/obfusk/apksigcopier?tab=readme-ov-file#what-about-signatures-made-by-apksigner-from-build-tools--3500-rc1)) |
| rebuilt, after `repro-apk zipalign --page-size 16` | zero bytes |

The rebuilt APK is aligned by `verify_apk` with zero bytes since #7196; #6497 aligned it with 0xd935 padding. The padding of the released APKs, aarch64 and armv7a:

| Release | Padding |
|---|---|
| v6.5.0<br>v6.5.1 | 0xd935 |
| v6.5.2<br>v6.5.3<br>v6.5.4<br>v6.5.5<br>v6.5.6<br>v7.0.0 | zero bytes |
| v7.0.1 | 0xd935 |
| v7.0.2<br>v7.0.3<br>v7.0.4 | zero bytes |
| v7.1.0<br>v7.1.2<br>v7.1.3<br>v7.1.4<br>v7.1.5 | 0xd935 |

## Change

scripts/simplex-chat-reproduce-builds-android.sh, `verify_apk`: the alignment of the rebuilt APK is chosen by the padding of the released APK, as reported by `repro-apk zipalignment`.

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

`verify_apk` of stable and of this branch, run with repro-apk 0.3.0, apksigcopier 1.1.1 and Python 3.12, the versions of Dockerfile.build:

| Rebuilt APK | Released APK | stable | this branch |
|---|---|---|---|
| aarch64 of a run of the script against v7.1.5 | v7.1.5 aarch64 | differs | reproduced |
| armv7a of the same run | v7.1.5 armv7a | not reached | reproduced |
| v7.0.4 aarch64 without its v1 signature files, padded with 0xd935 | v7.0.4 aarch64 | reproduced | reproduced |
