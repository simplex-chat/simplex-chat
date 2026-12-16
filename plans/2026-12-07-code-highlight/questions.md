# Code highlighting and diffs of Claude's edits: open questions

Paths as in [1-people.md](1-people.md).
Each question starts with what master does today; the recommended option is first.

Answered, in [2-decisions.md](2-decisions.md):
- Q2: D2;
- Q5: D3, D4, D5;
- Q7: D15;
- Q8: D14.

Q1 was asked again as Q5, Q3 as Q6, and Q4 was merged into Q3. The diffs plan's questions are decisions here:
- its Q1: D13;
- its Q2: D9;
- its Q3: D10;
- its Q4: D11.

Open: Q6; the move to GHC 9.14 that it waited for (D6) is merged.

Decided:
- code in messages is highlighted in all three apps (D1), in GitHub's colours (D2);
- only the colour of the code changes (R2);
- colouring only tagged blocks is rejected (D4);
- Claude is asked to tag its blocks (D5);
- without a tag, only strings and comments are coloured (D15);
- Claude's edits are shown as diffs in the same feature (D3, D7).

## Q6. How it is built, and its size

Recommended: A, rules written here in Haskell, in the core.
A adds 0.03–0.09 MB to each download and 0.08–0.31 MB to the core library.
B, skylighting with the 16 definitions that the 9 languages need, adds up to 0.42 MB and 1.16–1.76 MB.
B with all its 195 definitions adds up to 1.69 MB and 8.65–9.25 MB.
C adds 1.58–1.72 MB and 17.6–17.9 MB.
A's rules misread interpolations in strings and keywords used as names; B reads part of them, C parses each language.

The move to GHC 9.14, which D6 waited for, is merged (simplex-chat#8446, 2026-12-16).
Every target, 32-bit Android included, is built with GHC 9.14.2 (`flake.nix:29`; `.github/workflows/build.yml:63`).
A and B are measured with it. C was measured with the C compilers of each platform, without GHC.
Overview: [1-06](images/1-06-build-options.svg). Numbers marked * are estimates; the others are measured.

| | A. Rules | B, 9 languages | B, all 195 | C. tree-sitter | D. In each app |
|---|---|---|---|---|---|
| Download | +0.03–0.09 MB | up to +0.42 MB | up to +1.69 MB | +1.58–1.72 MB | +0.1–0.2 MB * |
| Core library | +0.08–0.31 MB | +1.16–1.76 MB | +8.65–9.25 MB | +17.6–17.9 MB | unchanged |
| Desktop on Linux | +0.31 MB | +6.6–11.0 MB | +16.6–21.0 MB | +17.6–17.9 MB | +0.1–0.2 MB * |
| Languages | 8 | 9 | 195 | 9 | 17 on Android and desktop |
| Written here | 300–500 lines * | 150–300 lines * | 100–200 lines * | 260–470 lines * | 400–1,800 lines * |
| From others | none | engine, 16 definitions | engine, 195 definitions | 3.1 million lines of C | a library per app |

What users see:
- A: the classes of R1, found by rules for each language.
  An interpolated string, as `"n=$x"`, is one string; a keyword used as a name, as Kotlin's `val data`, is a keyword.
- B: KDE's rules for each context of a language.
  In the measured samples, `$x` and `${n}` are apart from their strings, and `val data` is a name.
  TypeScript's `const type` is a keyword, and Swift's `\(name)` is misread.
  The first block of a language loads its definitions in 0.1–6.7 ms, then a block of 100 characters takes 0.14 ms.
  After all 9 languages are shown, the measured program keeps 4.8 MB of their definitions in memory.
- C: a full parse of each language; the queries name the parts that editors colour.
- D: two tokenizers, whose languages and colours can differ between iOS and the other apps.

Today, on master:
- The core parses a code block and its language (`src/Simplex/Chat/Markdown.hs:674-683, 830-837`); the apps draw it.
- The Android app is 72.2 MB (arm64-v8a) and 77.6 MB (armeabi-v7a), as measured in simplex-chat#8551.
  In it, the core library `libsimplex.so` is 77.0 MB and 82.6 MB (`plans/2026-12-14-android-core-size.md:76-77`).
- The Android core keeps only the sections that its exports reach (`flake.nix:319, 414-416`).
  Haskell packages have a section for each definition; GHC's own libraries do not
  (`plans/2026-12-14-android-core-size.md:23-27`). So the core grows by the code that highlighting uses.
- The core is compiled at `-O2` (`simplex-chat.cabal:377`), at `-O1` for Android armv7a (`flake.nix:317-319`).
- Desktop on Linux and macOS ships each Haskell library of the core as a file of its own, whole
  (`scripts/desktop/build-lib-linux.sh:47`, `scripts/desktop/build-lib-mac.sh:62-95`).
- Released: the iOS app is 207.5 MB (App Store, 7.1.6).
  The desktop downloads of v7.1.7 are 224.7 MB (Windows) to 294.9 MB (Linux AppImage).

C in the core today: Haskell packages compile C sources into the core (cabal `c-sources`):
- SQLCipher (`direct-sqlcipher`, `cbits/sqlite3.c`, linked to OpenSSL's `libcrypto`);
- the cryptography of simplexmq: its own `sntrup761.c` and `sha512.c`, and blst, libbbs and libsecp256k1;
- mozjpeg (`jpeg-turbo`).

Nix cross-compiles them for Android and iOS.
OpenSSL comes from nixpkgs for each target (`flake.nix:296-306, 378-388, 524-527`).
On iOS, the C of every package is compiled for the A7 and checked for it (`flake.nix:88-104, 117`).

Languages: A, C and D start with the 8 languages in real use, 193 of the 207 tagged blocks
([1-05](images/1-05-languages.svg)):
- shell;
- Haskell;
- TypeScript and JavaScript;
- JSON;
- diff;
- Swift;
- Kotlin;
- YAML.

B's 16 definitions cover these 8, with TypeScript and JavaScript apart.
With all 195, B also colours the other 14 tagged blocks.

The owner sees C, tree-sitter through FFI in a git submodule, as the likely best and fastest candidate.

### A in detail

A prototype of 144 lines (`.github/measure/CodeTokens.hs` on `ep/code-highlight-sizes`) colours the 8 languages:
a rule for each class of R1, with capitalised names as types.
- With GHC 9.14.2: 83 KB of code and data at `-O1`, 311 KB at `-O2`; compressed, 31 KB and 88 KB.
- With its tests and the link to the markdown parser: 300–500 lines *.
- The rule for strings and comments of D15, which every option needs, is 70 lines: 20 KB at `-O1`, 52 KB at `-O2`.
- Builds: one more Haskell module.
- Upkeep: the rules here; a language is added in 20–150 lines *.

### B in detail

skylighting 0.16.1, of 2026-12-14, by John MacFarlane; five releases since 2026-09-13.
- The engine, `skylighting-core`: 3,675 lines of Haskell, BSD-3, with a regular expression engine of its own.
- The definitions: KDE's syntax files, compiled into Haskell modules of binary data.
  `skylighting` holds all 195, 7.5 MB, under GPL-2.
- The 9 languages need 16 definitions, 0.49 MB: the 9, and 7 that they include:
  - Comments;
  - Alerts;
  - Modelines;
  - SPDX-Comments;
  - Doxygen;
  - Hamlet;
  - reStructuredText.
- The licence fields of the 16 KDE files name MIT, LGPL and GPL (JSON); 3 files name none.
- Written here: the table of the 16 definitions, and a map of skylighting's 31 token types to the 8 classes.
  The map has rows of its own for diff, JSON and YAML: in diff, removed lines are strings and added lines are variables.

Its sizes, measured as programs linked with split sections and `--gc-sections`, as the Android core is, on Linux:

| Part | 9 languages | all 195 |
|---|---|---|
| Definitions | 0.50 MB | 7.99 MB |
| Engine | 0.65 MB | 0.65 MB |
| New libraries: utf8-string, safe | 0.01 MB | 0.01 MB |
| Code it uses from libraries the core has | 0.61 MB at most | 0.61 MB at most |
| Download: the compressed growth of the program | 0.42 MB | 1.69 MB |

Desktop on Linux ships its libraries whole, stripped: 6.6 MB with 16 definitions, 16.6 MB with `skylighting`.
The ranges add 4.3 MB of blaze-html and blaze-markup, which xml-conduit needs.
The core's list has blaze-html for the server parts of simplexmq, which its client library leaves out
(`docs/dependencies/HASKELL.md:79, 197`; simplexmq's `simplexmq.cabal:429-440`).

Builds: on GitHub's Linux runner, cabal builds B's new packages and the 16 definitions in 39 s.
`skylighting` with its 195 definitions takes 17 s more. New packages for the core (`docs/dependencies/HASKELL.md`):
- xml-conduit, with which the engine reads KDE's files; the linker kept none of its code;
- xml-types;
- utf8-string;
- safe.

Upkeep:
- 0.16.1 needs the package index of 2026-12-14 or later.
  The core's is of 2026-11-28 (`cabal.project:14`, `flake.nix:31`); at that index, the newest version is 0.15.0.1.
- xml-conduit has a custom Setup; the Android builds make that of entropy simple (`flake.nix:309, 391`).
  xml-conduit may need the same *.
- The 16 definitions are copied from `skylighting`, or made from KDE's files by skylighting-core's extractor.

### C in detail

The parts, all MIT; compiled sizes at `-Os` for Android aarch64 (code and data):

| Part | Version | Generated parser | Scanner | Compiled | Kept by |
|---|---|---|---|---|---|
| library | v0.27.2, 2026-11-07 | – | – | 151 KB, of it the query engine 54 KB | tree-sitter |
| Kotlin | main, 2026-10-31 | 35.26 MB, 943,599 lines | 1,758 lines | 6.09 MB | fwcd, 47 contributors |
| Swift | a branch, 2026-10-04 | 23.13 MB, 694,560 lines | 1,119 lines | 4.18 MB | alex-pinkus, 42 contributors |
| Haskell | v0.24.1, 2026-09-30 | 19.85 MB, 677,602 lines | 3,471 lines | 3.83 MB | tree-sitter |
| TypeScript | v0.23.2, 2024-11-11 | 8.75 MB, 282,437 lines | 13 lines | 1.41 MB | tree-sitter |
| shell | v0.25.1, 2025-12-02 | 9.91 MB, 350,631 lines | 1,217 lines | 1.36 MB | tree-sitter |
| JavaScript | v0.25.0, 2025-09-01 | 2.86 MB, 94,268 lines | 364 lines | 0.41 MB | tree-sitter |
| YAML | v0.7.2, 2025-10-07 | 1.29 MB, 41,384 lines | 1,415 lines | 0.19 MB | tree-sitter-grammars |
| diff | v0.2.0, 2026-08-14 | 0.14 MB, 4,823 lines | – | 0.05 MB | tree-sitter-grammars |
| JSON | v0.24.8, 2024-11-11 | 0.03 MB, 1,061 lines | – | 5 KB | tree-sitter |

- Written here: the bridge in C, 200–350 lines *: parsing, the queries, their predicates, the map to the classes.
  The Haskell side: 60–120 lines *.
- From others: the library, 16,970 lines of C; the 9 grammars, 3,090,365 lines of generated C (101.5 MB).
  Their hand-written scanners: 9,357 lines; highlight queries: 1,639 lines.
- Core library: +17.6–17.9 MB at `-Os` on each platform of the core; the library without grammars, 0.20–0.30 MB.
- Download: +1.58–1.72 MB. Without Kotlin and Swift (10.3 of the 17.5 MB, for 8 of the 207 tagged blocks): 0.7 MB *.
- Builds: 10 submodules or a copy of their generated code (below).
  The largest file, Kotlin's parser, compiles in 2.3–3.5 s with up to 745 MB of memory.
- Upkeep: grammars and queries kept upstream. Each grammar's ABI (14 or 15) must be one the library reads (13 to 15).
  Swift's generated parser is kept only on its branch `with-generated-files`.
  Kotlin's last release is 0.3.8, of 2024-08-03; its main branch is maintained (2026-10-31).

**Highlighting.** Each grammar has a query, `highlights.scm` (16 to 449 lines), that names parts of the syntax tree:
- `comment`;
- `keyword…`;
- `type…`;
- `string…`;
- `number…`;
- `diff.plus` and `diff.minus`.

A map by these prefixes gives the eight classes.
The library's query engine (4,881 lines of C, 39–56 KB compiled) finds them.
It leaves the queries' predicates to the caller, so the bridge evaluates or skips them. There are 40 in these queries:
`#eq?` and `#any-of?` (comparisons of text), and 9 `#match?` (regular expressions, for which the core has no library).
A walk of the syntax tree with a table of node names per language avoids the queries;
those tables are then written here.

**The interface between Haskell and C**, one function:

```c
// text: UTF-8; tokens: start byte, end byte and class of each token;
// returns their number, or -1 for an unknown language
int32_t code_tokens(uint32_t language, const char *text, uint32_t length, uint32_t *tokens, uint32_t max_tokens);
```

```haskell
foreign import ccall unsafe "code_tokens"
  c_codeTokens :: Word32 -> CString -> Word32 -> Ptr Word32 -> Word32 -> IO Int32
```

**Building**, as simplexmq builds its C libraries today: they are git submodules compiled as cabal `c-sources`
(`cbits/libbbs`, `cbits/blst`, `cbits/libsecp256k1` in simplexmq's `.gitmodules`).
Cabal fetches them with the package for the desktop builds and the iOS simulator test.
Nix fetches them for Android and iOS (`scripts/nix/sha256map.nix`). Two places for the tree-sitter sources:
- In a package repository of its own, pinned in `cabal.project` as simplexmq is: the builds are unchanged.
- In simplex-chat itself: the Nix builds take the flake's own source (`flake.nix:35-38`).
  Nix leaves its submodules out unless the build names it `.?submodules=1`.
  CI builds the Android core with Nix 2.22.0 (`scripts/ci/android/build-core.sh:11, 14`).
  The core builds of the app test workflows check out without submodules
  (`.github/workflows/ios-sim.yml:60`; `android-emu.yml:177, 209`).

A submodule brings its whole git history: 767 MB for the ten repositories, against 618 MB of simplex-chat.
The largest are Haskell, 284 MB, Kotlin, 228 MB, and TypeScript, 146 MB.
Shallow submodules, or a copy of only their `src` folders (101.5 MB of C), avoid it.

### D in detail

- Kotlin `highlights` 1.0.0: 1,387 lines, a 121 KB jar, 17 languages.
  It takes `//` and `#` as comments in every language. It has no rules for 4 of the 8 languages in real use:
  - Haskell;
  - JSON;
  - YAML;
  - diff.
- Swift: Highlightr (highlight.js, 1.09 MB of JavaScript, run in JavaScriptCore) or Splash (Swift only).
- Download: +0.1–0.2 MB *, on iOS +0.3 MB with Highlightr *.

Smaller C highlighters:
- kat, about 800 lines of C, highlights C only;
- Lexilla, the lexers of the Scintilla editor, is C++ with a C interface:
  225 (diff) to 1,917 (C family) lines per language, 5,471 lines for six.
  It has no Swift or Kotlin lexer, and it adds C++ to the core's build.

Sources of the numbers:
- A: CI run 49791942130 of `evgeny-simplex/simplex-chat`, `.github/measure/hs-sizes.sh`, GHC 9.14.2.
- B: CI run 49791941889, `.github/measure/sky/`, GHC 9.14.2 and cabal 3.16.1.0 on Linux x86_64.
  Programs linked with split sections and `--gc-sections`, measured by the linker's map; download as gzip -9.
- C: CI run 47898329737, with the C compiler of each platform; sources from GitHub.
- D: `highlights` from Maven Central; Highlightr and Splash from GitHub.
- skylighting and skylighting-core from Hackage; Lexilla and kat from GitHub.
- The iOS size from the App Store lookup API; desktop sizes from the release assets of v7.1.7 (GitHub API).
- Guessers (Q7): from npm and PyPI, run on this machine; tree-sitter's WASM grammars (Kotlin 0.3.8, Swift 0.7.3).
