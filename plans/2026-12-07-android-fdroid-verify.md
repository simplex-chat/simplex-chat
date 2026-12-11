# F-Droid's build of a release verified against the released APKs

## Problem

F-Droid builds each Android release from its tag with its recipe (fdroiddata, metadata/chat.simplex.app.yml) and signs the APKs with its own key. F-Droid can publish the APKs signed by SimpleX, or both, only when its own build with the released signature copied to it verifies (fdroidserver `verify_apks`, `apk_implant_signatures`). For v7.1.6 the copy verifies for neither ABI:

| v7.1.6 | F-Droid's build | GitHub release | Difference |
|---|---|---|---|
| armeabi-v7a | versionCode 401 | simplex-armv7a.apk, versionCode 401 | none in the 1885 entries; the release pads its 1670 stored entries with apksigner's field 0xd935, which the copy does not reproduce |
| arm64-v8a | versionCode 402 | simplex-aarch64.apk, versionCode 401 | AndroidManifest.xml (the version code), classes3.dex and classes4.dex (the constant 401 or 402, and the checksums of their headers), assets/dexopt/baseline.prof (the CRC-32 of these two dex files); and the padding |

libsimplex.so of F-Droid's build equals that of the release for both ABIs (d6418854…, 785fcbe7…), although F-Droid's build compiled GHC and its bootstrap compilers with only cache.nixos.org.

## Cause

- fdroidserver names each build by its version code and checks the version code of the built APK, so two builds need two codes: the recipe builds armeabi-v7a with `android.version_code` and arm64-v8a with it plus one (`VercodeOperation` `%c` and `%c+1`), and build-android.sh writes the code it is given to gradle.properties.
- The code is compiled into the manifest and into the dex files: `BuildConfig.VERSION_CODE` of the android module, which AGP takes from the main output, and `BuildConfigCommon.ANDROID_VERSION_CODE` of the common module. One Gradle build compiles one set of dex files for the APKs of both ABIs.
- The release builds both ABIs in one Gradle build, with `android.version_code`.
- apksigner of build tools 35.0.0-rc1 and later pads stored entries with the field 0xd935 unless `--alignment-preserved` is passed; apksigcopier copies a signature without padding entries again.

```mermaid
flowchart LR
  G["android.version_code = V"] --> R["release, one Gradle build:<br>both APKs V, one set of dex files"]
  G --> F["fdroiddata: armeabi-v7a %c = V,<br>arm64-v8a %c+1 = V+1"]
  F --> B["build-android.sh -gs code:<br>one Gradle build per ABI"]
  B --> A["F-Droid's APKs:<br>armeabi-v7a V, arm64-v8a V+1,<br>each with its own dex files"]
```

A version code of the arm64-v8a output alone (`androidComponents.onVariants`) changes its manifest only: in probe run 47942877216 the arm64-v8a APK of one Gradle build had versionCode 402 and the constant 401 in classes3.dex, and the one of an arm64-v8a build alone had 402 in both.

## Change

1. The release builds twice: simplex-armv7a.apk in a Gradle build with `android.version_code` and simplex.apk in one with `-Pandroid.version_code=` that code plus one, as F-Droid builds them (apps/multiplatform/README.md). The recipe in fdroiddata is unchanged.
2. scripts/android/compress-and-sign-apk.sh: apksigner signs with `--alignment-preserved`, so the release keeps the zero padding of zipalign, as F-Droid's build has.
3. scripts/simplex-chat-reproduce-builds-android.sh builds each APK with the version code of the released APK (`apkanalyzer manifest version-code`), so it reproduces releases of both kinds.
4. android-emu, job `release-apk`: build-android.sh builds each ABI with its F-Droid code, and `again` runs `compressApk` once for each code.
5. android-emu, job `fdroid`, with `reproduce` and `armv7a`: fdroiddata's recipe (scripts/ci/android/fdroid/chat.simplex.app.yml) built by fdroidserver in F-Droid's build image, as fdroiddata's job `fdroid build` builds it, with the cores of the run in place of the recipe's `nix build`, then published as F-Droid publishes it, with the APKs of `compressApk` (test key) as the released APKs:

| Step | F-Droid's command | Fails when |
|---|---|---|
| build each ABI | `fdroid build --test --on-server` with `binary:` | the APK's version code differs from the entry's, or the copied signature does not verify |
| publish SimpleX-signed APKs only | `fdroid publish` with `binary:` | the copied signature does not verify |
| publish both signers | `fdroid signatures`, then `fdroid publish`, with the recipe without `binary:` and `AllowedAPKSigningKeys`, as fdroiddata has it; `fdroid update` removes from the index each APK signed by a key outside `AllowedAPKSigningKeys`, so fdroiddata omits the field or lists both keys | the signature implanted in F-Droid's build does not give the released APK byte for byte |

```mermaid
flowchart LR
  C["core, core-armv7a"] --> F["fdroid:<br>F-Droid's image, fdroidserver,<br>fdroiddata's recipe"]
  S["release-apk again:<br>compressApk with V and V+1, test key"] --> F
  F --> V["fdroid build, fdroid publish:<br>verified"]
```

## Verification

- The F-Droid builds and the GitHub assets of v7.1.6, compared entry by entry: the table of the problem.
- The workflow .github/workflows/fdroid-probe.yml of the branch ep/android-fdroid-probe runs on each push to that branch, with the cores of android-emu run 47770356805. In runs 47944500274, 47949491051 and 47953026169 it ran `release-apk`, the comparison of `reproducible` and `fdroid` with the branch checked out; in run 48276625135, at 789730b54, it ran `again` and `fdroid` with `refs/pull/8493/merge` of simplex-chat/simplex-chat checked out, b027da4, detached and shallow, as the pull request's run checks it out:

| Run | Release APKs | Signature copied to the build-android.sh APK | F-Droid |
|---|---|---|---|
| 47944500274 | one Gradle build, arm64-v8a output with the version code plus one | armeabi-v7a equal, arm64-v8a differs | armeabi-v7a verified |
| 47949491051 | two Gradle builds, 401 and 402 | both equal | both builds verified (41118ee4…, 30d95d83…, equal to the CI builds); both ways of publishing pass, and the released signature implanted in F-Droid's build gives the released APK byte for byte |
| 47953026169 | the same, with the scripts of this pull request | both equal | the same results |
| 48276625135 | `again` only, from the merge commit b027da4 | not compared | the same results |

- The cores built as build-android.sh configures Nix, with only Nix's default cache, on the branch ep/android-repro-nocache-probe: arm64 in run 47961877543, 166 min, libsimplex.so ae7699cc…; armv7a in run 48167942825, 246 min, 26c0ac33…; both equal to the cores built with cache.zw3rk.com. The runs kept the build logs and the hashes, not the libraries. F-Droid's builds of v7.1.6 compiled GHC 9.6.3 with the same Nix configuration; F-Droid builds a GHC 9.14 core first for the first stable tag with master-914's code.
- The build of this pull request runs android-emu with `reproduce` and `armv7a`; its job `fdroid` builds the merge commit that the pull request's run checks out, detached. In run 48304436398 it built 4b3e47e, the merge of e298cbabe into master-914: both builds verified, 41118ee4… and 30d95d83…, both ways of publishing passed, and both implanted APKs equal the signed ones.
