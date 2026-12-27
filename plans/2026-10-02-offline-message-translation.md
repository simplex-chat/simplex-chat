# Offline message translation

**Status:** detailed design, revision 4.11 of 2026-10-02. `plans/2026-12-27-local-message-translation.md` states the decisions made on 2026-12-27 and applies where the two differ. Decided there: D1, D3, D4, D6, D10. Pending: D2, D5, D7, D8, D9, D11.

Replaced by that plan:
- D3, D4, D10: packs are Mozilla's files from Mozilla's CDN; the mirror, the onion host and the 56 MiB containers are not built (§3.2 steps 3–4, parts of §3.3, §3.4, §3.8, §3.10, §3.11, PR 2).
- D6: the target language is the app UI language; the target picker and its preference are not built (§3.7, §3.8).
- The `Format` table and run handling of §3.6.

**Phases:** phase 1 is Android and Desktop; phase 2 is iOS.

> Read a message in a language you don't know — without anyone learning that you did.

Evidence labels:
- **[F code]** — read in this repo.
- **[F src]** — verified against the cited external source on 2026-10-02.
- **[F test]** — observed in a local experiment during review.
- **[I]** — inference; PR 0 must confirm it before anything is built on it.

Code is referenced by function name. Line numbers are hints from the working tree at `6e8628fe2`; they shift on `stable`, and the implementation branch re-anchors them in its spec updates.

---

## 1. Problem statement

Users receive messages in languages they cannot read: in groups, channels, business chats, and from contacts abroad. Today the only option is to copy the text into an online translator. That sends the full plaintext of a private message, plus the user's IP address and the language pair, to a third party. It undoes the end-to-end encryption that protected the message in transit.

**Requirement:** long-press a message (right-click on desktop) → **Translate** → the message is shown in a language of choice, **English by default**. Translation must be **fully offline**: no remote translation API, ever.

### Requirements, questioned

| Requirement | Kept? | Reason |
|---|---|---|
| Translate a message on demand | Yes | The request. |
| Target language selectable, default English | Yes | The request. |
| Offline translation | Yes, made **structural** (§3.9). The engine is built from source by us. A CI allowlist of imported symbols rejects network, process-spawn and dynamic-load symbols. The engine runs **outside the app process** on Android and Desktop; on Android it is also OS-sandboxed with no network. | A promise is not enough. |
| Model files must reach the device | Yes. This is the one unavoidable network event. It is explicit, user-initiated, proxied and disclosed, and there is a **fully offline alternative** (§3.4). | Weights cannot be computed on the device. |
| Store translations | **No** | It would be another plaintext copy at rest, plus a DB migration, for no user need. |
| Auto-translate chats, previews or notifications | **No (v1)** | Scope, CPU and battery; notifications run in a constrained context. |
| Translate outgoing messages | **No (v1)** | A different feature. |
| Haskell core changes | **None** | The core has no translation or language code [F code: `grep -rni translat src/` is empty]. |

---

## 2. Solution summary

1. **Engine.** Mozilla **Bergamot** (Marian NMT int8 student models, the engine behind Firefox's local translation) and **CLD2** for offline language detection. Both come through a SimpleX fork of DuckDuckGo's **translate-kit**, built from source, carrying the hardening patches in §3.1.
2. **Models.**
   - Mozilla's English-centric models, MPL-2.0. Translating into English needs **one** model per source language; other targets pivot through English (two models).
   - Each direction is published as **one raw container file**, padded with fixed-seed random bytes to a single size, **56 MiB** (D10). Its **SHA-256 is compiled into the app**, and the verified container is stored as is.
   - The download artifact and the import format are the same file.
3. **Acquisition.** Always user-initiated, per direction, in one of two ways:
   - **Download** from a SimpleX-operated mirror (clearnet + onion, chosen by the user's onion setting) through the user's SOCKS proxy. If the proxy is on but unusable, the download is refused.
   - **Import from file**, e.g. copied over USB or received in a SimpleX chat.
4. **Text pipeline.**
   - The message `FormattedText` is split at segments that must not change: links, SimpleX links, mentions, e-mails, phones, commands, code, and **secrets**.
   - Only the plain-text runs reach the engine, for both detection and translation. The original segments are re-inserted unchanged.
   - Model output therefore cannot create or alter a link, and cannot reveal a secret.
5. **UI.**
   - **Translate** sits in the message menu right after **Copy**. The translation replaces the bubble text under a header *"Translated from Spanish · machine translation"*. **Show original** is in the same menu.
   - State is an in-memory per-chat map next to `revealedItems`.
   - Settings → Privacy → More privacy → **Translate messages**: target language, installed packs, add/import.
6. **Isolation (D5).**
   - **Android:** an `isolatedProcess` service. It has no network and no app files; packs arrive as file descriptors.
   - **Desktop:** a helper subprocess speaking a framed stdin/stdout protocol. The JVM loads no engine code.
   - **iOS:** in-process. The residual risk is stated in §3.10.

### Decisions (proposed; each needs confirmation)

| # | Decision | Proposed | Main alternative (rejected because) |
|---|---|---|---|
| D1 | Engine | Bergamot + CLD2 via translate-kit, on all platforms | **Apple Translation on iOS:** Apple may collect the bundle ID and language pair, and the offline API without UI needs iOS 26 (the app targets 15). **ML Kit:** proprietary, Google telemetry, F-Droid-incompatible. **NLLB:** CC-BY-NC. **LLMs:** GB-scale. |
| D2 | Dependency form | Fork `duckduckgo/translate-kit` into the simplex-chat org, pin a commit, carry the §3.1 patches, build from source in our CI and the reproducible build | Prebuilt AAR from Maven Central: a 3-month-old project with 0 stars, no hardening patches, and F-Droid and reproducible builds need source builds. |
| D3 | Model distribution | (a) download from a SimpleX-operated mirror via the proxy: HTTPS on clearnet, HTTP over the onion service (the onion address authenticates the host; the pinned hash gives integrity); (b) import from file | **XFTP standalone download** (§3.4): needs a started chat and user plus a long-retention server, and the server links all downloads. **Mozilla/Google CDN direct:** IP and language go to Google Cloud. **Bundling:** GBs. |
| D4 | Mirror host | A host **operated by SimpleX** (not the `simplex.chat` website, which is GitHub Pages [F code: `website/src/CNAME`, `.github/workflows/web.yml`]), with a clearnet hostname and an onion address. Its hostname is visible in DNS/SNI to users without a proxy and marks them as translation users: a disclosed residual. PRIVACY.md is updated, including `:104`, which says `simplex.chat` is never accessed by the app. | **`simplex.chat` / GitHub Pages or GitHub Releases:** Microsoft sees IP and language, there is a 1 GB Pages limit, and no onion. **Mozilla's CDN:** Google Cloud. |
| D5 | Where the engine runs | Never in the app process on Android/Desktop (isolated service / helper subprocess); in-process on iOS | **In-process everywhere:** sender text would reach unfuzzed C++ in the process holding the DB keys; Marian `ABORT` kills the app; its Linux signal handlers would interfere with the JVM; a hang cannot be killed; a large model would share the heap with the Haskell core [I]. |
| D6 | Default target | English (as requested), user-changeable | App UI language |
| D7 | Formatting and segment splitting | v1 translates the plain runs between preserved segments and drops styling. Links, mentions, secrets and code are preserved exactly. **Limitation:** a mention or link in mid-sentence splits the sentence, and word order can suffer. | Bergamot HTML mode with empty placeholder tags: keeps sentences whole and keeps styling, but depends on unverified engine behaviour (PR 0, unknown 10). |
| D8 | Model variant | One per direction for all platforms, chosen deterministically by the selection rule in §3.2 step 1. The rule takes the Android record where variants differ (mobile-sized). | Desktop CJK `base`: a second catalogue to maintain. |
| D9 | Platform floor | Feature absent on Android API < 28 and when the process is not 64-bit ARM (armeabi-v7a APK or device) — no menu item, no settings row | Patching Marian's `glob`/`iconv` use and porting armv7 means carrying engine forks; upstream marks armv7 "deferred". |
| D10 | Container size | Every container padded to **56 MiB** (58,720,256 bytes) with fixed-seed random (incompressible) bytes, fetched by a fixed-length path `/<sha256>.pack`. CI fails if any direction doesn't fit. | **Unpadded:** sizes of 20–55 MB, unique per language, reveal it to anyone who sees the transfer size. Padding costs the smallest direction (en-ml, 20.8 MB) ≈ 38 MB extra. |
| D11 | Desktop helper sandboxing | v1 ships the helper as a separate process with core dumps disabled but no OS sandbox. The residual is in §3.10. Sandboxing (seccomp/network namespace, macOS sandbox profile, Windows restricted token) is the first follow-up. | Sandboxing in v1 adds three per-OS mechanisms to the first release. |

---

## 3. Detailed technical design

### 3.1 Engine — facts and fork patches

**Upstream and app facts**

- **translate-kit** [F src: GitHub API, README, source]:
  - Apache-2.0; created 2026-06-30; v0.2.1 on 2026-09-25; 0 stars.
  - Wraps Bergamot (`mozilla/translations/inference`, MPL-2.0) and CLD2. States that it "never touches the network".
  - Requires Android **minSdk 28** with NDK 28.2, or iOS 15+ / macOS 12+. All calls block.
  - **It ships no desktop build:** only an Android AAR and an Apple XCFramework; Linux x86_64 is a CI test build, and Windows is marked "future". The desktop helper is our build work (unknown 5).
- **App** [F code]:
  - Android: `minSdk 26`, NDK 23.1 for the module, ABIs `arm64-v8a` + `armeabi-v7a`. The `foss` flavor has no Google dependencies; the `google` flavor adds Play Billing, which depends on Play Services [F code: `android/build.gradle.kts`]. Neither has ML Kit.
  - Desktop targets: linux x86_64/aarch64, windows x86_64, mac x86_64/aarch64.
  - iOS 15.0.
- **Models** [F src]:
  - Licence MPL-2.0 (mozilla/translations README).
  - Planning numbers from Mozilla's unsigned `models.json` (2026-10-02): about 52 X→en and 54 en→X directions. The final set comes from signed Remote Settings v2, where one reviewer counted 53 + 53.
  - Model + vocab + shortlist takes 20.8 MB (en-ml) to 54.8 MB (ja-en, 54,769,181 bytes, verified from the gzip trailers).
  - Five directions have separate source and target vocabularies (en-ja, en-zh, en-zh_hant, zh_hant-en, en-ko Android).
  - COMET22 into English: 0.84–0.90.

**Fork patches** (each is confirmed or refuted in PR 0)

1. **Load from memory.** Use Bergamot's `TranslationModel(config, MemoryBundle)` from byte buffers, so the Android isolated process and the desktop helper never open a path (§3.9).
   - Each part is read by its catalogue (offset, length) directly into its own 256-byte-aligned `AlignedMemory`. Bergamot aborts on unaligned memory [F src: `translation_model.cpp`, via review].
   - Padding is never read, so it does not count against the RSS gate.
2. **No abort, no signal handlers.** In marian-fork, **remove the `setErrorHandlers()` call from `createLoggers`**; the function is a private static called unconditionally there [F src: `logging.cpp`, via review]. Set `setThrowExceptionOnAbort(true)` so `ABORT` becomes a returned error, not `std::abort()`.
3. **Validated UTF-8 into CLD2.** CLD2 receives validated UTF-8 bytes via `ExtDetectLanguageSummaryCheckUTF8`.
4. **Config from constants.** The engine config is generated from constants compiled into the app.
   - It has no file paths and **sets** `check-bytearray: true`.
   - It sets fixed `workspace`, `beam-size` and `max-length-factor`.
   - Only **`BlockingService`** is used, as translate-kit already does. `AsyncService` is never constructed: with throw-on-abort, an `ABORT` on its raw worker threads reaches `std::terminate`. `ThreadPool`'s constructor throws `MarianRuntimeException` when throw-on-abort is set [F src: `service.cpp`, `threadpool.h`, `logging.h`, via review].
5. **Serialised calls.** `translate` and `close` are serialised on the engine thread.
6. **Vendored dependencies with pinned hashes.**
   - PCRE2 ≥ 10.40, with JIT disabled.
   - The `browsermt/sentencepiece` fork (0.1.94) gets a backport of the CVE-2026-1260 fix. The CVE affects SentencePiece < 0.2.1 [F src: advisory, via review].

### 3.2 Pack catalogue — the trust root, compiled into the app

`scripts/translation/gen-catalogue.py` is run by maintainers. It produces the mirror files and the catalogue; for each direction it:
1. Fetches Firefox **Remote Settings v2** records and **verifies the collection signature** per the Remote Settings client spec (content-signature, p384ecdsa, certificate chain to Mozilla's root).
   - Remote Settings has one record per file (`fileType`: model, lex, vocab, srcvocab, trgvocab). The script groups records by (`sourceLanguage`, `targetLanguage`, `architecture`, `version`, `filter_expression`); each group is one variant. It then selects exactly one group per direction:
     1. drop groups whose `filter_expression` restricts them to a non-release channel (nightly);
     2. where the expression splits on `env.appinfo.OS == 'Android'`, take the Android group;
     3. otherwise prefer `base-memory`, then `tiny`, then `base`;
     4. then take the highest `version`, compared as versions (`3.0a1` exists), not as strings;
     5. **fail** on any remaining tie.
   - About 15 directions have two record groups: Android splits, version bumps, and architecture or nightly pairs. A review re-ran the rule and got 106 directions, no ties, with the largest being ja-en at 54,769,181 bytes. The over-56 MiB `base` variants are excluded by step 2 [F src: Remote Settings `translations-models-v2`, via review].
2. Downloads every file (model, vocab or source/target vocab, shortlist), decompresses zstd, and checks each `decompressedHash`. Mozilla's codes are mapped to ours (`zh-Hans`→`zh`, `zh-Hant`→`zh_hant`). Directions without a signed record are dropped.
3. Writes one raw container: the files concatenated in a fixed order, then padding bytes from a PRNG seeded per direction, to exactly 58,720,256 bytes.
4. Emits a catalogue entry:

```json
{ "from": "ja", "to": "en", "sha256": "…", "size": 58720256,
  "parts": [ { "role": "model", "offset": 0, "length": 43977787 },
             { "role": "vocab", "offset": 43977787, "length": 1443222 },
             { "role": "shortlist", "offset": 45421009, "length": 9348172 } ] }
```

**Properties of the catalogue:**
- **One hash pins every byte of a direction.** A compromised mirror can deny service but cannot change what loads. A model change requires an app release, which is intended.
- **Roles.** The roles `model`, `vocab`, `srcvocab`, `trgvocab` and `shortlist` form an exhaustive Kotlin `enum`.
- **Languages exist only as catalogue entries.** `class TranslationLanguage private constructor(val code: String)` is obtained via `TranslationCatalogue.language(code)`.
  - **Sources** offered in pickers: `en` plus every X with an X→en entry.
  - **Targets:** `en` plus every Y with an en→Y entry.
  - Display names come from `Locale.forLanguageTag(code).getDisplayLanguage(uiLocale)`, with an override for `zh_hant`.

### 3.3 Storage and lifecycle of installed packs

**Location:** `<assetsDir>/translation/<from>-<to>-<sha8>.pack`, where `assetsDir = wallpapersDir.parentFile` [F code: `Files.android.kt`, `Files.desktop.kt`].
- Android: `files/assets`. Desktop: `<dataDir>/simplex_v1_assets`.
- In remote-host mode, packs are always local; they are never resolved via `getWallpaperFilePath`.

**Database wipe paths**

- **Not exported or migrated:** `exportArchive` copies only `assets/wallpapers` [F code: `Archive.hs`].
- **One wipe function, called on every path:** `suspend fun wipeTranslation()`. In order, it:
  1. cancels in-flight installs and awaits them, with a bound of 2 s:
     - downloads via OkHttp `Call.cancel()`, which closes the socket immediately;
     - imports by closing their source stream and `.tmp` file from the wiping coroutine. A cloud-backed document provider may block reads in a way coroutine cancellation does not interrupt.

     After the bound it proceeds; the wipe-epoch check (below) means a late install cannot recreate packs. It never waits on network I/O, or on an in-flight engine call beyond unbind/kill, so a coerced self-destruct is not delayed by a slow Tor read;
  2. stops the engine (unbinds the Android service, kills the desktop helper). It then awaits, with a bound of 1 s, the desktop pack feeder closing its file. The feeder reads packs with `Files.newByteChannel`, never `FileInputStream`/`RandomAccessFile`: NIO opens with `FILE_SHARE_DELETE` on Windows, so no model stays in memory and no Windows file handle blocks deletion;
  3. deletes `translation/` **itself** and checks it is gone, retrying once after the feeder bound on failure;
  4. resets `translationTargetLanguage`.

  The app's own deletion is required. The core's `deleteStorage` cannot be relied on: its `assetsPath` is unset when the controller came from `chatInitControllerRemovingDatabases()` (the migration import path), and core `importArchive` never clears assets [F code: `Archive.hs`, `Core.kt`, `MigrateToDevice.kt`].
- **Where it is awaited:**
  - before **every** `apiDeleteStorage()`: `deleteChatAsync`, `DatabaseView.importArchive` (also reached from `MigrateToDevice`), and `MigrateToDevice.importArchive` [F code];
  - inside `deleteChatDatabaseFilesAndState()`, which becomes `suspend` (the three app callers already run in coroutines; the test caller in `ImageCacheTest.kt` is changed with it). That covers the self-destruct passcode and migration cleanup (`LocalAuthView.deleteStorageAndRestart`, `MigrateToDevice.cleanUpOnBack`). Those paths call it without `apiDeleteStorage`, and on Desktop they otherwise remove only `wallpapers` [F code].
- **Wipe epoch.** Before step 1, `wipeTranslation()` increments `packEpoch` under `packDirLock`.
  - Every install captures the epoch when it starts.
  - Creating `translation/`, creating `.tmp-*`, and the final `rename` each run under `packDirLock`, and only if the epoch is unchanged. If it changed, the install deletes its `.tmp` and returns `Cancelled` with no UI.
  - So an import whose source open blocks past the bound, or a download whose `Call` starts after the cancel sweep, cannot recreate a pack after a wipe.
- **Android backup and transfer.** This feature adds `res/xml/data_extraction_rules.xml` excluding `file` path `assets/translation/` from `<device-transfer>` and `<cloud-backup>`, referenced via `android:dataExtractionRules`.
- **Importing a database or migrating to a device therefore deletes packs.** This is documented in product docs.

**Install** (shared by download and import):
1. Check free space ≥ `size`.
2. Stream into `translation/.tmp-<random>`: the same directory, never `/tmp`. Hash while streaming, and abort as soon as the byte count exceeds `size`.
3. On mismatch, delete the temp file and return `PackError.Corrupted`.
4. `fsync` the file, `rename` it to its final name, then `fsync` the directory. The directory `fsync` is skipped on Windows, where `FileChannel.force` on a directory throws.

```kotlin
sealed class PackError {
  object InsufficientSpace: PackError()
  object ProxyUnavailable: PackError()     // SOCKS on but no proxy can be built → refused, never direct
  class Network(val message: String): PackError()
  object Corrupted: PackError()            // hash or size mismatch
  object NotALanguagePack: PackError()     // imported file matches no catalogue hash
  object Cancelled: PackError()
}
```

Each `PackError` except `Cancelled` maps to a fixed localized alert. Engine and network messages are never shown raw, because `showAlertMsg` parses HTML.

`Cancelled` shows nothing; the progress row is dismissed silently.
- An install checks its own cancel flag before mapping an `IOException`, so a cancelled `Call` (OkHttp's `IOException("Canceled")`) never becomes `Network`.
- A cancellation started by `wipeTranslation()` closes every pack sheet and progress row and shows no UI. Otherwise an alert on the post-wipe screen would reveal to a coercer that a pack was downloading.
- The same applies to translations. `translateMessage` captures `packEpoch` at start. If the epoch has changed when the engine call returns or fails (e.g. `EngineCrashed` after the wipe killed the engine), the result is dropped and no UI is shown.

**Invariant:** only `install` creates `<from>-<to>-<sha8>.pack`, so its existence means its bytes matched a hash pinned *in this build*.
- **On startup**, `.tmp-*` files and any `.pack` matching no current catalogue entry are removed.
- **On load**, the file size is checked. A missing or wrong-size pack is deleted, and `translateMessage` returns `PacksMissing`.
- **Delete** is a single `unlink`.

### 3.4 Acquiring packs

**Download (D3a, D4)**

- **Proxy setup.**
  - A structural commit extracts the proxy handling of `getLinkPreview` [F code: `LinkPreviews.kt`] into `proxyForCall()`, with its **current behaviour unchanged**. Link previews keep using it.
  - Pack downloads use a wrapper, `downloadProxy()`, which adds the fail-closed refusal and the empty-credential `Authenticator` below.
  - The extracted handling covers:
  - structured `appPrefs.networkProxy`;
  - `USERNAME` auth;
  - random per-call credentials for `NetworkProxyAuth.ISOLATE` (Tor stream isolation);
  - an `Authenticator` gated to the proxy host;
  - `previewMutex`, because `Authenticator.setDefault` is process-global.
- **Transport: OkHttp on both platforms.**
  - It is already a `desktopMain` dependency, and is on the Android classpath transitively via Coil 2.6.0 [F code: `common/build.gradle.kts`]; it is declared explicitly in the shared JVM dependencies.
  - OkHttp passes SOCKS targets **unresolved**, so DNS happens at the proxy [F src: OkHttp `RouteSelector`, via review].
  - Per download:
    - fresh `OkHttpClient` and `SSLContext` (no shared connection pool or TLS session resumption to link downloads);
    - `followRedirects(false)`, `followSslRedirects(false)`, `retryOnConnectionFailure(false)`;
    - `Accept-Encoding: identity`, and any `Content-Encoding` response is rejected;
    - `previewMutex` held **until the response headers are read**.
- **Mirror selection:**
  - **SOCKS off:** clearnet, whatever the onion setting. Turning SOCKS off keeps `hostMode` [F code: `NetworkAndServers.kt`, `getNetCfg`].
  - **SOCKS on:** `REQUIRED` or `PREFER` → onion; `NEVER` → clearnet [F code: `OnionHosts`].
  - **URL schemes.** Clearnet is HTTPS only. The onion mirror uses plain HTTP, which both platforms block by default (targetSdk 35 with no network security config; iOS ATS) [F code: `AndroidManifest.xml`, iOS plists]. So:
    - **Android:** `res/xml/network_security_config.xml` with `<domain-config cleartextTrafficPermitted="true">` for that single onion host (`includeSubdomains="false"`), referenced from `android:networkSecurityConfig`;
    - **iOS:** `NSAppTransportSecurity → NSExceptionDomains → <mirror>.onion → NSExceptionAllowsInsecureHTTPLoads`.
- **Fail closed** (`downloadProxy()`). If `networkUseSocksProxy` is on and no proxy can be built from `appPrefs.networkProxy` (port outside 1–65535), the download is refused with `PackError.ProxyUnavailable`. There is never a direct fallback. An undecodable preference is not a refusal case: it already decodes to localhost:9050 (ISOLATE), as for the core via `getNetCfg` [F code: `SimpleXAPI.kt`]. A blank host means localhost, as it does for the core (`toProxyString()` omits the host) and for link previews [F code: `NetworkAndServers.kt`, `SimpleXAPI.kt`, `LinkPreviews.kt`, via review].
- **Proxy credentials.** With `USERNAME` auth and empty or partial credentials (the supported "no credentials" mode), `downloadProxy()` installs the host-gated `Authenticator` returning the configured values, or `PasswordAuthentication("", charArrayOf())`, and the download proceeds.
- **Confirmation**, shown before any byte is sent (`AlertManager.shared.showAlertDialogButtonsColumn`):
  > **Download Spanish → English (56 MB, shown with the app's existing byte formatter)?**
  > Translation happens only on this device. *(With SOCKS off:)* To download, the SimpleX translation server and your network provider will see your IP address and that you are downloading a language pack; the server will know which language. *(With SOCKS on:)* The download goes through your SOCKS proxy: the server will know which language, but not your IP address. *(For a pivot route:)* Translating to Russian also needs English → Russian (56 MB).
  > [Download] [Import from file] [Cancel]
- **Progress.** Downloads show a progress row with **Cancel**, both in the `PacksMissing` sheet and in settings.
- **No implicit downloads.** Long-pressing a message never causes network activity; it can only offer the download behind this confirmation.

**Import from file (D3b) — the fully offline path**

- Offered in the `PacksMissing` sheet, in the download confirmation, and in settings → Add language, via `rememberFileChooserLauncher`.
- A file is installed only if its SHA-256 equals a catalogue entry; otherwise the result is `PackError.NotALanguagePack`.
- A pack received in a chat must be saved first (Save decrypts it), then imported. The settings footer advises deleting the saved copy afterwards. A one-tap install from the file item is [REC].

**XFTP as transport — considered, not chosen for v1** [F code]

- `APIDownloadStandaloneFile` needs an active user and a started chat (`withUser`).
- Downloads go to the servers the uploader chose, with `approvedRelays = True` (`receiveViaURI`).
- Files expire after 48 h by default.
- One shared recipient description lets the server link every download.
- Import from file already lets users move packs over SimpleX.

### 3.5 Translator API — one call

```kotlin
// commonMain/.../platform/Translator.kt
sealed class TranslationResult {
  class Translated(val source: TranslationLanguage, val target: TranslationLanguage,
                   val sourceText: String, val formattedText: List<FormattedText>): TranslationResult()
  class AlreadyInTarget(val language: TranslationLanguage): TranslationResult()
  class SourceUndetected(val candidates: List<TranslationLanguage>): TranslationResult()
  class SourceUnsupported(val detected: String): TranslationResult()
  class PacksMissing(val source: TranslationLanguage, val directions: List<PackDirection>): TranslationResult()  // PackDirection = one catalogue entry (from, to, sha256, size, parts)
  class Failed(val error: TranslationError): TranslationResult()
}

sealed class TranslationError {
  object TooLong: TranslationError()
  object TimedOut: TranslationError()
  object EngineCrashed: TranslationError()
  object EngineFailed: TranslationError()     // engine returned an error; detail goes to the log only
}

suspend fun translateMessage(text: String, formattedText: List<FormattedText>?,
                             target: TranslationLanguage, source: TranslationLanguage? = null): TranslationResult
```

**What `translateMessage` does:**
1. Split the text into runs (§3.6).
2. Runs totalling over 16,000 characters → `TooLong`; this is the same measure as `hasTranslatableText`. Encoded messages are ≤ 15,602 bytes; received compressed messages decompress to at most 65,536 bytes, and only a modified sender gets near that [F code: `Protocol.hs`].
3. Identify the source: the given one, or CLD2 over the **runs only** (secrets are never seen).
   - CLD2 codes are normalised to catalogue codes before any comparison: `iw`→`he`, `no`→`nb`, `zh-Hant`→`zh_hant`. Any other code passes through unchanged [F src: CLD2 `generated_language.cc`; translate-kit `language_detector.cpp` returns codes unmapped, via review].
   - PR 4c tests every source code in the generated catalogue, plus `no`→`nb`. `nn`, `be` and `az`→en exist only as nightly-only groups, which §3.2 drops, so they are not in the catalogue.
   - Not reliable → `SourceUndetected`.
   - Source equals target → `AlreadyInTarget`. This is checked before support, because a target-only language can still be "already in target".
4. A source X ≠ en with no X→en entry → `SourceUnsupported`.
5. Choose the route:
   - `from == en` → `[en→to]`
   - `to == en` → `[from→en]`
   - otherwise → `[from→en, en→to]`
6. Any direction not installed, or failing the load-time size check (deleted) → `PacksMissing`.
7. Translate the runs through each hop, then reassemble.

**Engine boundary**

- commonMain declares `interface TranslationEngine { detect; translate }` with a platform `actual`. There is no JNI in commonMain.
- **Android:** a bound `TranslatorService` (§3.9).
- **Desktop:** a `simplex-translator` helper executable built from the same C ABI.
  - Packaging: next to `libapp-lib`, keeping its executable bit in deb/AppImage/msi/dmg; codesigned and notarized with the hardened runtime on macOS.
  - Protocol: length-prefixed messages on stdin/stdout; stderr discarded (`Redirect.DISCARD`).
  - On Windows, `main` calls `_setmode(_fileno(stdin|stdout), _O_BINARY)` before any I/O. Text mode would stop at `0x1A` and rewrite `\r\n` in the random pack bytes; PR 4c tests a container containing both.
- **Requests are queued:** one engine thread behind a `Mutex`. A queued item's header shows "Translating…".
- **Model cache:** up to two directions (one pivot) stay loaded. They unload on the engine thread after 2 minutes idle, and immediately on `wipeTranslation()`.

### 3.6 Text pipeline — links and secrets never reach the engine

**Input:** the message content text `mc.text` (`mc = ci.content.msgContent`) plus `ci.formattedText`. **Not** `ci.text`: for caption-less files, images, videos and voice messages that returns the file name or "Voice message (0:12)" [F code: `ChatItem.text`]. Of those items, only live ones render `CIMarkdownText`, and live items have no Translate item.

An **exhaustive `when` over `Format` with no `else`** (the style of the existing `Format.style`) classifies each segment:

| Format | Treatment |
|---|---|
| `null`, `Bold`, `Italic`, `StrikeThrough`, `Small`, `Colored` | **Translatable.** The text joins the current run; styling is dropped in v1 (D7). |
| `Uri`, `HyperLink`, `SimplexLink`, `SimplexName`, `Email`, `Phone` | **Preserved:** the original `FormattedText` object is re-inserted. |
| `Mention`, `Command`, `Snippet`, `Modal`, `Unknown` | **Preserved.** |
| `Secret` | **Preserved, never sent to the engine** (neither detection nor translation). |

**Run handling**
- Whitespace at run edges stays out of the engine and is re-attached unchanged, so `stripTextLink`'s `"\n$link"` match keeps working. `stripFormattedTextLink` matches the last segment and the `Markup` segment or the final `\n` of the plain segment before it; the segment rule of the 2026-12-27 plan keeps both.
- Model output is cleaned of bidi controls (U+202A–202E, U+2066–2069, U+200E/F). It is rendered as `FormattedText(text, format = null)`, which `MarkdownText` appends as plain, non-clickable text [F code: `TextItemView.kt`]. Model output is never parsed as markdown.

**`hasTranslatableText(mc, formattedText)`** is a pure predicate that decides whether the menu item exists. It requires all of:
- some run contains a letter;
- the text is not `isShortEmoji`;
- the runs total ≤ 16,000 characters.

So emoji-only, link-only, over-long and caption-less items never get the item.

**Tests:** the pure functions (`segmentRuns`, `reassemble`, `route`, `hasTranslatableText`) live in commonMain with `commonTest` tests. A CI fuzz target covers `segmentRuns` → engine (PR 4c).

### 3.7 UI — Android & Desktop

**State**
- `ChatItemsList` holds `translations = remember { mutableStateOf(mapOf<Long, ItemTranslation>()) }` next to `revealedItems` [F code: `ChatView.kt`].
  - `sealed class ItemTranslation { object InProgress; class Shown(val result: TranslationResult.Translated) }`.
  - Plain `remember` (unlike `revealedItems`, which is `rememberSaveable`), so translated plaintext never enters the saved-instance `Bundle`. A translation disappears on Android rotation.
  - Cleared in `NotifyChatListOnFinishingComposition`'s `LaunchedEffect(chatInfo.id)` next to `revealedItems`; that function gains a parameter.
- **Per item:** `LocalItemTranslation` provides an `ItemTranslationHandle(value: State<ItemTranslation?>, translate(source: TranslationLanguage?), showOriginal())`.
  - It is provided where `LocalItemContext` is provided.
  - `value` is a `derivedStateOf`, like `isRevealed`.
  - It reaches the 9 `CIMarkdownText` call sites and `MsgContentItemDropdownMenu`.
- **Writing results:** `translate` runs in `ChatItemsList`'s `rememberCoroutineScope()`. A result is written only if the chat id is unchanged, and `InProgress` is removed in `finally`.
- **Shown rule** (used by the menu, the display and selection): `shown = t is Shown && t.result.sourceText == mc.text`. An edit or a received live update makes a translation stale, and it stops showing.

**Menu.** In `MsgContentItemDropdownMenu`, right after Copy, inside the existing branch where `cItem.content.msgContent != null`:

```kotlin
val mc = cItem.content.msgContent
if (mc != null && translationAvailable && cItem.meta.itemDeleted == null && !cItem.meta.isLive
    && translation.value.value !is ItemTranslation.InProgress && hasTranslatableText(mc, cItem.formattedText)) {
  if (shown) ItemAction(stringResource(MR.strings.show_original), painterResource(MR.images.ic_translate), onClick = { translation.showOriginal(); showMenu.value = false })
  else ItemAction(stringResource(MR.strings.translate_verb), painterResource(MR.images.ic_translate), onClick = { translation.translate(null); showMenu.value = false })
}
```

- `translationAvailable` uses **static checks only**. On Android: API ≥ 28, a 64-bit process (`Process.is64Bit()`), and a build flag (`BuildConfigCommon`) set only when the engine `.so` is packaged. On desktop: a desktop target with the helper present.
  - The engine `.so` is packaged only in the arm64-v8a split, so a 64-bit process implies it is present in builds that set the flag. A build without the engine, e.g. if F-Droid cannot build it (unknown 8), leaves the flag unset.
  - `nativeLibraryDir` is not probed: it is empty when `extractNativeLibs=false`, the default unless `compression.level` ≠ 0 [F code: `android/build.gradle.kts`]. The engine is never started at launch; an engine failure is reported on first use. It stays `false` until PR 6.
- `ic_translate.svg` exists [F code].
- Reports have their own menu branch and get no Translate. Moderators can still translate the reported message itself (residual in §3.10).

**Display**
- In `CIMarkdownText`, when `shown`, pass `result.formattedText` and its joined text. `MarkdownText` is wrapped in `key(shown)`, which resets `showSecrets` (keyed by segment index [F code: `TextItemView.kt`]).
- **Header:** a new one-line composable reads *"Translated from Spanish · machine translation"*, with button semantics; tapping it opens the source picker. `FramedItemHeader` is local to `FramedItemView` and not clickable [F code].
- While `InProgress`, the original stays visible and the header shows "Translating…".
- Right-to-left needs nothing, because `MarkdownText` derives direction from its text [F code].

**Desktop text selection:** a translated item is excluded twice.
1. `CIMarkdownText` passes `selectionIndex = -1` to `setupItemSelection`, an existing sentinel.
2. `SelectionHandler` (created in `ChatItemsList`) gains the `translations` state, and `getSelectedCopiedText` skips items whose shown rule holds [F code: `TextSelection.kt`].

Otherwise an interior translated item would be copied as its original text with no highlight — the bug class fixed in `plans/2026-05-20-fix-copy-non-msg-items.md`.

**Copy, Share, Forward, Reply** act on the original. Rule: *a translation is a view; every action acts on the message.*

**Result handling** — every variant has a UI:

| Result | UI |
|---|---|
| `Translated` | Shown in the bubble. |
| `AlreadyInTarget` | Alert "Message is already in English" with **Translate from…** (picker). |
| `SourceUndetected` | Source picker, with candidates first. |
| `SourceUnsupported` | Alert "Translating from this language is not available" with **Translate from…** (picker). |
| `PacksMissing` | Sheet: *"Detected: Spanish ▾ — needs the Spanish → English language pack (56 MB)"*. For a pivot route it lists both packs and the total. The source can be changed **before** any download is offered. Options: Download (§3.4) with progress and Cancel / Import / Cancel. After installation, or immediately when the chosen source's packs are already installed, the sheet calls `translation.translate(<sheet source>)` for that item. There is no new detection, so a corrected source is never lost. |
| `Failed(e)` | `AlertManager.shared.showAlertMsg(generalGetString(MR.strings.translation_failed), generalGetString(<fixed string per e>))`. |

**Settings.** `TranslationSettingsView`, opened via `ModalManager.start.showModalCloseable` from **More privacy → Chats** (`MorePrivacyView`), next to `privacyVerifySimplexNames` [F code: `PrivacySettings.kt`]. It contains:
- **Translate to:** an `ExposedDropDownSettingRow` over catalogue targets, as in the app-language picker [F code: `Appearance.kt`]. Default English.
- **Language packs:** installed directions with delete, plus *Delete all*.
- **Add language:** download (with progress and Cancel) or import.
- **Footer**, which states:
  - translation is fully offline;
  - it is better to **install packs in advance rather than right after receiving a message**;
  - packs and the target language are **device-wide and visible from every profile, including hidden ones**;
  - delete a pack file saved from a chat once it is imported.

The only preference is `translationTargetLanguage = mkStrPreference(SHARED_PREFS_TRANSLATION_TARGET_LANGUAGE, "en")`; installed state is the filesystem.
- It is read through `TranslationCatalogue.language(pref) ?: language("en")`.
- A value missing from the current catalogue is reset to `en` on startup, alongside the stale-`.pack` cleanup. It is not added to settings export (precedent: `privacyVerifySimplexNames`).

### 3.8 UI — iOS (phase 2)

- **Menu:** in `menu(_:_:live:fullScreen:)`, after `copyButton`, with the same conditions as Kotlin: `hasTranslatableText`, not deleted, not live, not in progress. These are not `copyButton`'s conditions, which would allow a text-less image.
- **State:**
  - `@State var translatedItems` sits beside `revealedItems` and is cleared wherever `revealedItems` is cleared.
  - Rows are re-measured on hash change, width change or `forceReloadVisible` [F code: `EndlessScrollView.swift`]. `genHash` folds only the *neighbours'* revealed state [F code: `ChatItemsMerger.swift`], so copying the `revealedItems` pattern would leave a translated row un-measured.
  - Instead, the item's **own** translation-state token is folded into its hash: `none` | `inProgress` | `shown(<source code>, <translated text>.hashValue)`. This makes "Translating…" appear, and a re-translation from a corrected source re-renders even when the text length is unchanged:
    - `MergedItems.create` gains a `translatedItems` parameter at every call site that passes `revealedItems` (`[]` where `[]` is passed today) [F code: `ChatItemsMerger.swift`].
    - `ChatView` adds `.onChange(of: translatedItems)` to rebuild merged items, mirroring the existing `revealedItems` trigger [F code: `ChatView.swift`].
- **Display:**
  - `ciMsgContentView` receives the translated `formattedText` **and** the translated joined `text`. `isRightToLeft` and, in block layout, the count of trailing empty lines are computed from `text` [F code: `FramedItemView.swift`, `MsgContentView.swift`].
  - `.id(shown)` resets `showSecrets`.
  - The header matches Android.
- **Settings:**
  - Placed in the `morePrivacyView()` Chats section.
  - `DEFAULT_TRANSLATION_TARGET_LANGUAGE` is registered in `appDefaults` and not added to `AppSettings`.
  - Uses `WrappedPicker`, `.fileImporter`, and `MigrateFromDevice.largeProgressView`.
- **Storage and wipe:**
  - Packs live at `getWallpaperDirectory().deletingLastPathComponent()/translation/`, i.e. `<app group | legacy Documents>/assets/translation`, inside the core's assets folder [F code: `FileUtils.swift`].
  - `excludeAppDataFromBackup()` sets `isExcludedFromBackup` on the app-group container and on Documents, which contain `translation/` [F code: `FileUtils.swift`].
  - `wipeTranslation()`, `deleteAppDatabaseAndFiles()` and `removeLegacyDatabaseAndFiles()` all also delete `getDocumentsDirectory()/assets/translation`. Legacy-mode packs therefore survive neither a later wipe nor the user-initiated legacy cleanup [F code: `FileUtils.swift`, `DatabaseView.swift`].
  - `deleteAppDatabaseAndFiles()` lives in the SimpleXChat framework, which the NSE and Share Extension also link [F code: `SimpleXChat/FileUtils.swift`]. It therefore only deletes `translation/` and removes the defaults key; the key's constant is defined in SimpleXChat.
  - Unloading the engine and cancelling installs happens in the app target via `wipeTranslation()`, which also deletes `translation/` explicitly; core `deleteStorage` is not relied on (§3.3). It is awaited:
    - before each `deleteAppDatabaseAndFiles()` call: self-destruct `LocalAuthView.swift`, `DatabaseView.swift`, `MigrateToDevice.swift`;
    - before **every** `apiDeleteStorage()`: database import and delete in `DatabaseView.swift`, and migration in `MigrateToDevice.swift` [F code].

    This matches Android/Desktop.
- **Engine:** in-process via translate-kit's Swift package, built from our fork; linked into the app target only.
- **Download:**
  - iOS 17+: `URLSessionConfiguration.proxyConfigurations` with SOCKS and `allowFailover = false` [I: DNS at the proxy, onion reachability and fail-closed behaviour are measured before PR 7 (unknown 6)].
  - Below iOS 17 with a proxy on: import only. Apple's docs list the `kCFNetworkProxiesSOCKS*` keys as macOS-only, `proxyConfigurations` is iOS 17+, and forum thread 705504 shows `connectionProxyDictionary` fails open, so it is not used on any iOS version [F src, via review].
  - If unknown 6 shows iOS resolves the hostname locally, iOS is import-only whenever the proxy is on.
  - Mirror selection and the confirmation text are the same as §3.4.
  - **Proxy settings on iOS.** The proxy is on iff `getNetCfg().socksProxy != nil`.
    - The endpoint and auth come from `networkProxyDefault`, built via `ProxyConfiguration(socksv5Proxy:)`.
    - `.isolate` gets fresh random credentials per download via `applyCredential`; `.username` gets the configured values.
    - The onion mode comes from `networkUseOnionHostsGroupDefault`.
    - If the proxy is on but `networkProxyDefault` is not `valid`, the download is refused (`ProxyUnavailable`) [F code: `AdvancedNetworkSettings.swift`, `SettingsView.swift`, `APITypes.swift`, via review].
  - Per download, matching §3.4: a new `URLSession` from `URLSessionConfiguration.ephemeral` with `urlCache = nil`, `httpCookieStorage = nil`, `httpShouldSetCookies = false`; a delegate whose `willPerformHTTPRedirection` completes with `nil`; `Accept-Encoding: identity` set explicitly, rejecting any `Content-Encoding` response; streamed with the §3.3 byte-count abort.

### 3.9 Isolation and the offline guarantee

1. **CI, all platforms: imported-symbol allowlist, one per binary.** CI inspects each binary (`llvm-nm -D` / `objdump -p` / `otool -IV`) and fails on any import outside its allowlist.
   - **Engine library:** libc memory/string/math/thread/file-read primitives, libc++, and `write`/`fwrite`. Marian logs to stderr; the helper discards it, and on Android it goes nowhere useful. On the Android target the library also needs `sigaction` and `_exit` (see "No tombstones" below).
   - **Desktop helper:** the engine set plus `read`/`write` on fds 0–2, `prctl`, `setrlimit`, `exit`/`_exit`, and on Windows `_setmode`, `_fileno`, `SetErrorMode`, `SetUnhandledExceptionFilter`, `WerSetFlags`, `TerminateProcess`, `GetCurrentProcess`. Toolchain-runtime imports are measured in PR 0 (unknown 13); any exception is named per target as a (module, symbol) pair, never a wildcard.
   - **Never allowed, in any binary:** sockets, DNS, `popen`/`system`/`exec*`/`fork`/`posix_spawn`, `dlopen`/`dlsym`/`LoadLibrary`/`GetProcAddress`, raw `syscall`, `CreateProcess`, CFNetwork and NSURLSession.
2. **Android: `TranslatorService`**, with `android:isolatedProcess="true"`, `android:process=":translator"`, `exported="false"`.
   - **What the isolated process cannot do:** no INET sockets or DNS; no starting activities, broadcasts, providers or services [F src: AOSP/SELinux policy, via review].
   - **AIDL input:** only one `ParcelFileDescriptor` per pack, plus catalogue offsets. Each fd must pass `fstat` as `S_ISREG` with the catalogue size, and its parts are then **read** by catalogue (offset, length) into aligned buffers, never the padding (patch 1). Re-opening `/proc/self/fd/N` is denied by SELinux, DAC and MLS [F src: via review].
   - **`SimplexApp.onCreate` guard:** its **first statement after `super.onCreate()`** returns when `android.os.Process.isIsolated()` is true (API 28; the feature is absent below 28). It does not depend on the process name, which on API 29+ is `<package>:translator:<service class>` for an isolated service [F src: AOSP `ServiceRecord`/`ActiveServices`, via review]. This must come before `ProcessPhoenix.isPhoenixProcess`, which calls `getRunningAppProcesses()`. That throws `SecurityException` in an isolated process: `ActivityManagerService` calls `enforceNotIsolatedCaller` [F src: AOSP, via review]. Providers in the merged manifest do not run in `:translator` [F code, via review].
   - **No tombstones.** The engine library's JNI entry first installs `sigaction` handlers for SIGSEGV, SIGBUS, SIGILL, SIGFPE, SIGABRT, SIGTRAP and SIGSYS, each calling `_exit(1)`.
     - They replace the debuggerd handler bionic installs; ART's signal chain still runs first, and bionic's per-thread alternate stack covers stack overflow [I: unknown 14].
     - Debuggerd tombstones include register-adjacent memory and stack, which can hold message fragments, and they live outside every wipe path.
     - The app sees a dead binder → `EngineCrashed`.
   - **No common app code in `:translator`.** Code running there must not touch `androidAppContext`, `appPrefs`, `generalGetString` or the common `Log`, all of which are uninitialised there because the guard returns first [F code: `AppCommon.android.kt`, `Log.android.kt`, via review]. It does no logging, so no message text reaches logcat.
   - **Limits:** results are length-capped. On timeout the app calls `unbindService`, and ActivityManager kills the isolated process; the result is `TimedOut` or `EngineCrashed`.
3. **Desktop: `simplex-translator` subprocess.**
   - Crash, OOM and timeout isolation: the parent kills the child.
   - Pack byte ranges are streamed over stdin, so the helper needs no file access.
   - **No core dumps:** `main` first calls `prctl(PR_SET_DUMPABLE, 0)` and `setrlimit(RLIMIT_CORE, 0)` on Linux; on macOS, `setrlimit(RLIMIT_CORE, 0)`; on Windows, `SetErrorMode(SEM_NOGPFAULTERRORBOX)`, `WerSetFlags(WER_FAULT_REPORTING_FLAG_NOHEAP)`, and a `SetUnhandledExceptionFilter` that calls `TerminateProcess` immediately. These settings are per-process and persist nothing; `WerAddExcludedApplication` is not used, because it writes a registry value that survives a wipe. A crash therefore can't write message plaintext to `systemd-coredump`/WER, outside the app's data.
   - No OS sandbox in v1 (D11).
4. **iOS: in-process**, with the full fork (patches 1–6).

### 3.10 Threat model

| Adversary / failure | Can do | Mitigation | Residual |
|---|---|---|---|
| **Message sender** | Craft text (≤ 64 KB decompressed) to crash, hang or exhaust the engine | 16,000-char cap; output length cap; fork patches 2–6; engine outside the app process on Android/Desktop, killed on timeout; fuzzing in CI | **iOS:** in-process native parsing. **Desktop:** an engine memory bug becomes code execution as the user, with network and file access, until the helper is sandboxed (D11). On every platform the user must tap Translate. |
| **Message sender** | Make the translation show a link or text not in the original | Links, mentions and SimpleX links re-inserted from the original; output plain, non-clickable, bidi-stripped; "machine translation" header; original one tap away | Mistranslation. |
| **Message sender** | Steer the translation (offline trial and error against public, deterministic models) to mislead or frame | "Machine translation" label; actions always use the original | Moderators may act on a steered translation of a reported message. Accepted, disclosed. |
| **Message sender** | Get a secret revealed or its language inferred | Secrets never reach detection or translation; `key(shown)` resets reveal state | — |
| **Mirror host** | Serve tampered or oversized files; link downloads | Container hash pinned in the binary; byte-count abort; no redirects or retries; fresh client and TLS context per download; Tor stream isolation | Knows which language was downloaded (disclosed). |
| **Network observer** (ISP, Wi-Fi) | Learn that a pack was downloaded, which one, and when | SOCKS honoured and fail-closed, DNS at the proxy (iOS pending unknown 6, otherwise import-only with a proxy); onion mirror per onion setting; identical incompressible size; fixed-length URL path | Without a proxy: the mirror's hostname in DNS/SNI marks a translation-pack download (disclosed). |
| **Timing correlation** | "Got a Farsi message, then downloaded fa→en" | Downloads only on explicit consent; the footer recommends installing in advance | Accepted, disclosed. |
| **Device seizure / coercion** | See installed packs, i.e. which languages are read | Packs deleted by every wipe path on every platform, including self-destruct; translations never stored or kept in saved state; hidden-profile disclosure | Packs persist until deleted; filesystem timestamps record install time. |
| **Crash artefacts** | Recover message plaintext from an engine crash dump | Desktop helper disables core dumps, and WER heap capture per process; the Android engine replaces the crash handler with `_exit(1)`, so no tombstone is written (§3.9 item 2, unknown 14) | iOS crash reports (in-process) may include engine memory. **Android:** a crash the handler cannot catch still writes a tombstone (stack and register-adjacent memory) in `/data/tombstones`, outside every wipe path. On Windows, fail-fast and stack-overflow crashes bypass the filter, and WER may keep a heap-less minidump. |
| **Supply chain** | Malicious or vulnerable native code | Fork with pinned commit and vendored hashed dependencies, built from source in CI and in the reproducible build; symbol allowlist; out-of-process engine on Android/Desktop; only signature-verified, pinned models are parsed | iOS in-process; Desktop unsandboxed (D11). |
| **Backup / transfer** | Packs leave the device | Android `allowBackup="false"` [F code]; iOS `isExcludedFromBackup` | Covered for packs by the `dataExtractionRules` exclusion (§3.3). |

### 3.11 Economics

- **Build targets:** 6 — android arm64, linux x64/arm64, mac x64/arm64, windows x64 — plus an iOS XCFramework in phase 2.
  - All desktop targets are new build work, because translate-kit has none.
  - Windows uses mingw [I], decided in PR 0; if it fails, the feature is absent on Windows.
  - The engine joins the reproducible Android build (unknown 12).
- **Hosting:** about 106 directions × 56 MiB ≈ 5.8 GiB of static files, clearnet and onion. Bandwidth is 56 MiB per installed direction.
- **App size:** the Android engine `.so` and the desktop helper add a few MB each [I, measured in PR 0]. No models are bundled.
- **Benefit:** removes the main reason privacy-conscious users paste messages into cloud translators, including F-Droid users who have no Google services.

### 3.12 Known / unknown

**Known [F]:**
- the text choke point and state precedents;
- assets-directory export and delete behaviour on both platforms;
- the link-preview proxy code;
- the website being GitHub Pages;
- no Google dependencies in the `foss` flavor; licences compatible with AGPL-3.0;
- planning sizes; `Format` coverage (20 constructors).

**Unknown [I] — each is a PR 0 measurement, and decides something:**

| # | Unknown | What it decides |
|---|---|---|
| 1 | Latency and peak RSS per message on a low-end arm64 phone and on desktop (PR 0), and in-process on the oldest supported iPhone (before PR 7) | Gate: p95 ≤ 2 s for ≤ 500 chars; RSS ≤ 250 MB per loaded direction. On iOS, peak footprint with two loaded directions plus a running core must stay below the device's memory limit; otherwise the iOS model cache holds one direction. |
| 2 | Worst case on the adversarial corpus at 16,000 chars | The timeout. |
| 3 | `MemoryBundle` loading from byte ranges, and fork patches 1–6 (incl. `BlockingService` with throw-on-abort) | They must build and behave as described. |
| 4 | An NDK 28.2 engine `.so` alongside the app module's NDK 23 `app-lib` | Static libc++ and 16 KB alignment work. |
| 5 | Helper builds for linux-aarch64, mac x64/arm64, and windows-x64 (mingw) | Per-target desktop availability. |
| 6 | DNS at the proxy via packet capture, plus an onion fetch over the cleartext/ATS exception: OkHttp on Android and desktop (PR 0); iOS 17 `URLSession` `proxyConfigurations` with SOCKSv5 and an onion host (before PR 7) | The download path on each platform. If iOS resolves locally, iOS is import-only whenever the proxy is on. |
| 7 | CLD2 reliability threshold on short chat lines | When to return `SourceUndetected`. |
| 8 | F-Droid build with the engine | F-Droid availability. |
| 9 | ~~CVE-2026-1260 advisory~~ resolved in review (affects SentencePiece < 0.2.1; the pinned fork is 0.1.94). Still open: whether the backport applies cleanly. | The vendoring patch. |
| 10 | Bergamot HTML mode with empty placeholder tags vs separate runs, on mid-sentence mentions and links | Whether D7 changes before v1. |
| 11 | ~~`ProcessPhoenix.isPhoenixProcess` in an isolated process~~ resolved in review: it throws `SecurityException`, so the guard goes first. | — |
| 12 | Engine built reproducibly (nix or Docker artefact outside the app module's CMake), verified by `scripts/simplex-chat-reproduce-builds-android.sh` | Reproducible builds keep working. |
| 13 | Imported symbols of each built binary against the §3.9 allowlists, including toolchain runtimes. mingw-w64 winpthreads may import `GetModuleHandleA`/`GetProcAddress` [I] | Whether PR 1 step 4 passes as written. The answer is either a toolchain choice (e.g. llvm-mingw with Win32 threads) or named per-target exceptions. |
| 14 | A forced SIGSEGV in `:translator` produces no tombstone (`/data/tombstones`, `dumpsys dropbox`) and is reported as `EngineCrashed` | Confirms the Android crash-artefact mitigation. |

---

## 4. Implementation steps

**Rules for every PR:**
- Builds and works on its own.
- Structural commits come before behavioural ones.
- Every code commit updates its `spec/` documents in the same PR (CODE.md change protocol).
- ≤ 400 changed lines, excluding generated catalogue and vendored code.
- `translationAvailable` stays `false` until PR 6.

### PR 0 — spike (not merged)
- Build the fork for linux-x64, linux-aarch64, macOS x64/arm64, windows-x64 (mingw) and android-arm64.
- Measure unknowns 1–14 and append the results as §7. They may change decisions.
- **Needs from you:** approval for one batched build run, and an arm64 Android device. This environment has only an x86_64 emulator without KVM.

### PR 1 — engine fork and builds (no app behaviour change)
1. `build: add translate-kit fork as pinned source dependency` (patches 1–6, NOTICE/LICENSE)
2. `android: build translation engine reproducibly for arm64-v8a` (nix/Docker artefact; reproduce script)
3. `desktop: build simplex-translator helper for desktop targets` (packaging, executable bit, macOS signing/notarization, core dumps off)
4. `ci: allowlist translation engine imported symbols`
5. `ci: fuzz translation engine C interface`

### PR 2 — distribution
1. `scripts: generate signed-provenance translation pack containers and catalogue`
2. Upload to the SimpleX-operated mirror, clearnet and onion. The mirror is configured with compression off and sends no redirects, cookies or `Strict-Transport-Security`. This is an ops step.

### PR 3a — download transport
1. `multiplatform: extract proxy setup from link previews` (**structural only**)
2. `multiplatform: download URL through configured proxy` — into a caller-supplied sink, with no pack logic.
   - OkHttp declared in shared JVM deps.
   - `downloadProxy()` tests for every `NetworkProxy` shape: `USERNAME` with full, partial (username-only, password-only) and empty credentials; `ISOLATE`; IPv6; `127.0.0.1` on the default port; a blank host connects to localhost; refusal when no proxy can be built.
   - A test that link-preview proxy behaviour is unchanged.
   - Mirror selection test per `OnionHosts` mode.
   - The onion cleartext exception (`network_security_config.xml`), with a test that an onion fetch succeeds while cleartext stays limited to that one host.

### PR 3b — packs (no UI)
1. `multiplatform: add translation catalogue, language type and target language preference`
2. `multiplatform: install, verify and delete language packs` (wires the PR 3a download into install). Tests: hash mismatch; size overrun abort; interrupted install leaves no `.pack`; startup cleanup; load-time size mismatch.
3. `multiplatform: wipe translation packs on database delete, import and migration`
   - Adds `wipeTranslation()`; at this point it cancels installs, deletes `translation/` and resets the preference.
   - Awaits it before every `apiDeleteStorage()` and inside `deleteChatDatabaseFilesAndState()`, which becomes `suspend`.
   - Tests for each path, including migration import via `chatInitControllerRemovingDatabases()`.
   - A wipe during a download shows no alert and leaves no pack.
4. `multiplatform: import language pack from file`
   - Tests: a wipe during an import shows no alert and leaves no pack; an import whose source open blocks past the 2 s bound, then completes after the wipe, leaves no `translation/` directory.
5. `android: exclude translation packs from backup and device transfer` (`data_extraction_rules.xml`).

### PR 4a — text pipeline
`multiplatform: split message text into translatable runs`, with tests for:
- exhaustive `Format` handling;
- secrets never in runs;
- link objects preserved by identity;
- whitespace edges and `stripTextLink`;
- emoji-only, link-only and caption-less media;
- bidi stripping;
- the cap.

### PR 4b — Android engine service
`android: run translation engine in isolated service`
- `TranslatorService`, AIDL, fd checks.
- The `SimplexApp` guard (`Process.isIsolated()`), tested on API 28 and API ≥ 29.
- Timeout via unbind.
- `wipeTranslation()` unbinds it.

### PR 4c — desktop engine and translateMessage
1. `desktop: run translation engine in helper process` (`wipeTranslation()` kills it)
2. `multiplatform: translateMessage` (fake engine; every result variant; a wipe during an in-flight translation shows no alert)
3. `ci: fuzz message text through translation pipeline`

### PR 5 — chat UI (Android + Desktop; still gated off)
`multiplatform: translate message from context menu` covers:
- menu item;
- `ItemTranslationHandle` and clearing;
- display, header, `key(shown)`;
- both selection exclusions;
- result handling, including pack sheets with progress and Cancel.

Strings go under the Chat Actions block of `moko-resources/base/strings.xml`.

### PR 6 — settings, privacy policy, enable
1. `multiplatform: translation settings`
2. `docs: describe translation pack downloads in privacy policy`. PRIVACY.md gets:
   - what the mirror and the network see;
   - the mirror's logging configuration;
   - `:104` amended;
   - no translation data ever leaves the device.
3. `multiplatform: enable message translation`

### PR 7 — iOS engine and packs
Mirrors PR 1 (Apple slices), PR 3a and PR 3b. Its tests include: redirect refused, `Content-Encoding` rejected, and a wipe during a download or translation shows no alert:
- Swift package;
- iOS 17 proxy path, gated on unknown 6: import-only with a proxy if iOS resolves locally;
- iOS footprint measurement (unknown 1), which sets the iOS model-cache size;
- ATS exception for the onion host only;
- the same wipe epoch as §3.3;
- storage with backup exclusion;
- `deleteAppDatabaseAndFiles()` wipe, plus `wipeTranslation()` in the app target before every wipe and `apiDeleteStorage()`;
- legacy Documents cleanup.

### PR 8 — iOS chat UI
Mirrors PR 4a, PR 4c step 2 and PR 5. The shared logic is ported to Swift: `translateMessage` with CLD2 code normalisation, routing, every result variant, and the same tests.
- state, and `genHash` folding of the item's own translation-state token;
- display with translated `text` for RTL;
- results.

### PR 9 — iOS settings and enable
Mirrors PR 6.

### Manual test matrix (one batched build per PR)
- **Translation routes:** X→en, en→X, X→Y pivot.
- **Detection:** correct a misdetection before download; `AlreadyInTarget` / `SourceUnsupported` correction.
- **Message types:**
  - edited while translated;
  - received live message;
  - secret (reveal state on toggle);
  - link-bearing and chat-link messages;
  - emoji-only;
  - caption-less image and voice.
- **Packs:**
  - delete a pack while shown, and while a request is queued;
  - Delete database, self-destruct, database import and migration all stop the engine and remove packs, including during an active download (and on Windows);
  - download with the proxy on (each auth mode, IPv6, `127.0.0.1`, each `OnionHosts` mode) and off, with packet capture on Android, desktop and iOS;
  - import from file.
- **Platforms and modes:**
  - an API 26/27 device and an armeabi-v7a APK show no item; translation works on an API 28 device and an Android 10+ device (isolated-service guard);
  - a wipe during a pack load on Windows leaves no pack;
  - an Android engine crash leaves no tombstone;
  - remote-host mode;
  - desktop selection across a translated item;
  - Android rotation;
  - switching chats while a translation runs;
  - a desktop helper crash leaves no core dump.

---

## 5. Product and spec documents affected

**apps/multiplatform**

*Product:*
- `product/views/chat.md` — context-menu table; translated-bubble behaviour.
- `product/views/settings.md` — More privacy → Translate messages.
- `product/flows/translation.md` — **new**: tap → detect → (confirm source → packs missing → download/import) → show; Mermaid.
- `product/rules.md`, RULE-19 onward:
  - translation never leaves the device;
  - links, mentions and secrets in a translation come from the original;
  - packs are installed only after their container matches a hash pinned in the app;
  - translations are never persisted;
  - packs are removed by every database-wipe path.
- `product/concepts.md` — new row "Message translation". `product/glossary.md` — "Language pack", "Pivot translation". `product/README.md` — capability map.
- `product/gaps.md` — feature absent below API 28 and on armv7; desktop helper unsandboxed; Android tombstones from crashes the engine's handler cannot catch.

*Spec:*
- `spec/client/chat-view.md` — §6 Context Menu Actions; `translations` state, `LocalItemTranslation`, selection exclusion.
- `spec/services/translation.md` — **new**: API, catalogue, storage invariant, wipe paths, isolation, pipeline, threat model.
- `spec/state.md` — `AppPreferences`.
- `spec/architecture.md` §6 Platform Abstraction — the service and the helper.
- `spec/database.md`, `spec/services/files.md` — directory tables and wipe paths.
- `spec/client/navigation.md` — settings tree.
- `spec/README.md` (index, reverse index, counts), `spec/impact.md`, and the Document Map in `apps/multiplatform/CODE.md`.

**apps/ios (phase 2)**

*Product:*
- `product/views/chat.md`, `product/views/settings.md`, `product/flows/translation.md` (new).
- `product/rules.md` (RULE-26 onward).
- `product/concepts.md`, `product/glossary.md`, `product/README.md`.
- `product/gaps.md` — engine in-process; below iOS 17 with a proxy, import only.

*Spec:*
- `spec/client/chat-view.md` (menu table).
- `spec/services/translation.md` (new).
- `spec/services/files.md` (`getWallpaperDirectory`, `deleteAppDatabaseAndFiles`).
- `spec/state.md`, `spec/database.md`, `spec/architecture.md`, `spec/client/navigation.md`.
- `spec/README.md`, `spec/impact.md`, and the Document Map in `apps/ios/CODE.md`.

**Repo root**
- `PRIVACY.md` (PR 6).
- Reproducible-build scripts (PR 1).
- The apps have no licences screen, so MPL-2.0/Apache-2.0/MIT notices ship as files in the packages; a licences screen is [REC].

---

## 6. Not in v1

**[REC] follow-ups:**
- Desktop helper OS sandboxing (D11) — first.
- Bergamot HTML mode (unless PR 0 promotes it into v1).
- One-tap "Install language pack" on a received file item.
- XFTP distribution once storage time is configurable.
- Translating quotes, link-preview titles and chat previews.
- Opt-in "Always translate this chat".
- Per-sender source-language memory.
- Larger desktop CJK models.
- Apple Translation on iOS 26+ as an optional engine, with its metrics disclosure.
