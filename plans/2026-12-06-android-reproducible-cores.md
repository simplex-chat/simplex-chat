# Reproducible Android cores and APKs with GHC 9.14

## Problem

scripts/simplex-chat-reproduce-builds-android.sh (docs/REPRODUCE.md) verifies an Android release by building it again from its tag, and F-Droid builds each release from its tag. With GHC 9.14, the arm64 libsimplex.so of one derivation differs between builds on different runners:

| Run of android-emu in evgeny-simplex/simplex-chat | Runner | libsimplex.so sha256 |
|---|---|---|
| 46279026887 | Azure, northcentralus | 121314bf… |
| 46354721905 | Azure, eastus | 121314bf… |
| 46321443590 | AWS, us-east-1 | cb6e78c1… |

In all three runs the output path is `nqrrhwk32l3i…-simplex-chat-lib-simplex-chat-aarch64-unknown-linux-android-7.1.5.0`, and the same 193 derivations are built, the cross GHC among them.

scripts/android/build-android.sh builds the APKs that are compared with a release: in the container of Dockerfile.build for docs/REPRODUCE.md, and outside a container in F-Droid's recipe (fdroiddata, metadata/chat.simplex.app.yml). The APKs of the GitHub releases have the names that Gradle's task `compressApk` gives them, after scripts/android/compress-and-sign-apk.sh packs and signs them. With the same cores, an APK built outside the container in another time zone and locale differs from the others (run 47855861142 of the workflow apk-repro-probe):

| Build | Environment | arm64-v8a APK | armeabi-v7a APK |
|---|---|---|---|
| a | container of Dockerfile.build, 4 CPUs | 7224d574… | 41118ee4… |
| b | container on another runner, Docker's storage and the sources on ext4 with another hash seed, 2 CPUs | 7224d574… | 41118ee4… |
| c | runner, outside a container: its JDK and Android SDK, another directory | 7224d574… | 41118ee4… |
| d | as c, time zone Pacific/Auckland, locale en_US.UTF-8 | 52701290… | 2947f8a5… |

## Cause

The two libraries contain the same symbols with the same sizes; their sections have equal sizes, except `.text`, 8 bytes longer in cb6e78c1. The code of the libraries that simplex-chat depends on is placed in another order:

| Library | First libraries after simplex-chat's own code in `.text` |
|---|---|
| 121314bf… | uri-bytestring, email-validate, JuicyPixels-spng |
| cb6e78c1… | uuid, entropy, JuicyPixels-spng |

```mermaid
flowchart LR
  D["package.conf.d<br>in the build directory"] -->|"ghc-pkg recache:<br>readdir order"| C["package.cache"]
  C -->|"units read in this order:<br>FastString uniques"| U["unit ids"]
  U -->|"preload1 = nonDetKeysUniqMap ..."| P["preload units"]
  P -->|"-lHS... in this order"| L["lld: archive members<br>extracted in this order"]
  L --> S["libsimplex.so layout"]
```

- haskell.nix copies the `.conf` files of the dependencies into a package database in the build directory and runs `ghc-pkg recache` (builder/make-config-files.nix), which writes package.cache in the order that `getDirectoryContents` returns.
- On ext4, the entries of a large directory are returned in the order of their name hashes, computed with the hash seed of the file system. In the fixup phase of the derivation, its output files were listed in one order on both Azure runners and in another on the AWS runner.
- GHC 9.14 orders the packages it links by the uniques of their units (`preload1 = nonDetKeysUniqMap (...)` in `mkUnitState`, compiler/GHC/Unit/State.hs), and in this order they are passed to the linker by `linkDynLib`. GHC 9.6.3 kept them in a `Data.Map` ordered by unit id. GHC fixed this in a8aa18688d2a (#26838) by sorting the list; 9.14.1 and 9.14.2 do not have the fix.

In build d, the APK of Gradle equals that of build a (7788ddb4…, 9b53c067…). build-android.sh unzips it and packs its 1885 entries again; in build d they have the same contents, in another order and with the time 13:00 in place of 00:00:

```mermaid
flowchart LR
  G["APK of Gradle"] -->|"unzip, chmod,<br>touch @1764547200"| F["files"]
  F -->|"sort -z:<br>collation of the locale"| O["order of entries"]
  F -->|"zip: timestamp<br>in the local time zone"| T["entry times"]
  O --> A["release APK"]
  T --> A
```

## Change

1. simplex-chat/haskell.nix, branch `simplex` (simplex-chat/haskell.nix#10): a patch of GHC 9.14 for Android targets, overlays/patches/ghc/ghc-9.14-deterministic-preload-units.patch: the preload units are ordered by unit id, as in a8aa18688d2a. It applies to 9.14.1 and 9.14.2. The other compilers are unchanged: their outputs are not verified as reproducible, and the native GHC is taken from the cache.
2. flake.nix, flake.lock: haskell.nix with this patch.
3. android-emu, input `reproduce`, set by build.yml: each core is built again on another runner, with `/nix` and the build directories on an ext4 file system with another hash seed; the job `reproducible` fails when a file of the two core packages differs.

```mermaid
flowchart LR
  P["plan"] --> A["core<br>runner's disk"]
  P --> B["core-again<br>ext4, AGAIN_HASH_SEED"]
  P --> A7["core-armv7a"]
  P --> B7["core-armv7a-again"]
  A --> R["reproducible:<br>sha256 of each file"]
  B --> R
  A7 --> R
  B7 --> R
```

4. build.yml runs android-emu with `reproduce` where a released core can change:

| Event | android-emu runs | Cores built twice | Builds reused |
|---|---|---|---|
| tag `v*` | always | arm64, armv7a | of the same tag |
| push to master or stable of simplex-chat/simplex-chat | always | arm64, armv7a | of the same branch |
| pull request | for a change of PRIVACY.md, the Nix files, cabal.project or the android CI files | arm64, armv7a | of the same branch |
| pull request | for a change of `CORE_SOURCES` without these files | arm64 | of the same branch |
| merge queue | as for a pull request | as for a pull request | none: each queue commit has its own branch |

A build is reused only when the hash of the core's sources in its artifact name is unchanged. Each push has its own concurrency group, `android-emu-<ref>-<commit>`: a newer push neither cancels nor displaces its run.

```mermaid
flowchart LR
  T["tag v*"] -->|"always"| M["maybe-release:<br>android, core_changed"]
  P["push to master, stable"] -->|"always"| M
  Q["pull request, merge queue"] -->|"CORE_SOURCES, PRIVACY.md,<br>Nix files, android CI files changed"| M
  M -->|"android"| E["android-emu, reproduce:<br>arm64, armv7a"]
  M -->|"core_changed alone"| E1["android-emu, reproduce:<br>arm64"]
  E --> R["reproducible"]
  E1 --> R
  R --> A["all-ok"]
```

5. scripts/android/build-android.sh packs the APK with `LC_ALL=C` and `TZ=UTC`, as in the container.
6. android-emu, job `release-apk`, with `reproduce`: two builds, each in its own job, of the release APK of each ABI of the run in turn, by build-android.sh with the cores of the run in place of its `nix build`; a failed image build or Gradle step runs again after 5 and then 10 min; `reproducible` also compares the two APKs.

| Build | Core | Where | Time zone, locale | CPUs | Sources and Gradle's files |
|---|---|---|---|---|---|
| first | `core`, `core-armv7a` | container of Dockerfile.build | UTC, C | 4 | runner's disk |
| again | `core-again`, `core-armv7a-again` | runner, outside a container | Pacific/Auckland, en_US.UTF-8 | 2 | ext4, `AGAIN_HASH_SEED` |

7. scripts/android/compress-and-sign-apk.sh runs with `LC_ALL=C`. Gradle's task `compressApk` runs it with `JAVA_HOME` and `PATH` alone, so its `sort` already orders as in the C locale; called directly in another locale, it ordered the entries differently.
8. `release-apk` again, with both ABIs: after build-android.sh, `:android:assembleFossRelease` with `compression.level=5` and a test key passed as `android.injected.signing.*`, so that `compressApk` packs and signs `simplex.apk` and `simplex-armv7a.apk`. `reproducible` copies the signature of each to the APK of `first`, as scripts/simplex-chat-reproduce-builds-android.sh does (`repro-apk zipalign`, `apksigcopier copy`), and fails when the result differs from the signed APK.

```mermaid
flowchart LR
  A["core, core-armv7a"] --> F["release-apk first:<br>container, build-android.sh"]
  B["core-again, core-armv7a-again"] --> S["release-apk again:<br>runner, another time zone and locale,<br>build-android.sh"]
  S -->|"both ABIs"| C["compressApk:<br>simplex.apk, simplex-armv7a.apk,<br>test key"]
  A --> R["reproducible:<br>sha256 of each file"]
  B --> R
  F --> R
  S --> R
  F --> V["reproducible:<br>signature of compressApk copied<br>to the APK of first"]
  C --> V
```

## Verification

The workflow android-repro-probe of the branch ep/android-repro-probe builds each core of master-914 (GHC 9.14.1), of master-914 with the patch, and of master (GHC 9.6.3) on two runners, each with its store and build directories on ext4 with another hash seed, and then builds the last derivation again with its build directory on the file system of the other seed:

| Build | Seed of the store and build directories |
|---|---|
| runner 1 | seed 1 |
| runner 1, last derivation again | seed 2 |
| runner 2 | seed 2 |
| runner 2, last derivation again | seed 1 |

The change is verified when the patched cores are equal in all four builds of each ABI, and when android-emu with `reproduce` passes on this branch and fails with the haskell.nix of master-914.

The triggers are verified by two probe branches:

| Branch | Run of android-emu | Verified |
|---|---|---|
| ep/android-repro-push-probe | the push branch of build.yml's step "Check changes", then android-emu with `reproduce`, arm64 only, on each push to that branch | a second push while the first run is in progress runs to the end beside it, and reuses the cores of the first run |
| ep/android-repro-core-probe | the reduced build of a commit that changes one line of src alone (run 47823834310) | android-emu runs with `reproduce` and without `armv7a`, and compares the two arm64 builds |

The workflow apk-repro-probe of the branch ep/android-repro-apk-probe builds the APKs a, b, c and d of each ABI with the cores of android-emu run 47770356805. The APKs are verified when d equals a with build-android.sh of this branch (run 47862134899), when each APK of `compressApk` before its signature equals the APK of build-android.sh (run 47909492083), and when `release-apk` and `reproducible` pass in the build of this pull request.
