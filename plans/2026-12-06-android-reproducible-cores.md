# Reproducible Android cores with GHC 9.14

## Problem

scripts/simplex-chat-reproduce-builds-android.sh (docs/REPRODUCE.md) verifies an Android release by building it again from its tag. With GHC 9.14, the arm64 libsimplex.so of one derivation differs between builds on different runners, so the script fails:

| Run of android-emu in evgeny-simplex/simplex-chat | Runner | libsimplex.so sha256 |
|---|---|---|
| 46279026887 | Azure, northcentralus | 121314bf… |
| 46354721905 | Azure, eastus | 121314bf… |
| 46321443590 | AWS, us-east-1 | cb6e78c1… |

In all three runs the output path is `nqrrhwk32l3i…-simplex-chat-lib-simplex-chat-aarch64-unknown-linux-android-7.1.5.0`, and the same 193 derivations are built, the cross GHC among them.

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
- On ext4, the entries of a large directory are returned in the order of their name hashes, computed with the hash seed of the file system.
- GHC 9.14 orders the packages it links by the uniques of their units (`preload1 = nonDetKeysUniqMap (...)` in `mkUnitState`, compiler/GHC/Unit/State.hs), and in this order they are passed to the linker. GHC 9.6.3 kept them in a `Data.Map` ordered by unit id. GHC fixed this in a8aa18688d2a (#26838) by sorting the list; 9.14.1 and 9.14.2 do not have the fix.

## Change

flake.lock pins haskell.nix `simplex` at 67b84691, the merge of upstream master (013ea5c9) by simplex-chat/haskell.nix#12, with the same tree as upstream master. Upstream has the patch of simplex-chat/haskell.nix#10 (ican-group/haskell.nix#2718): for Android targets of GHC 9.14, overlays/patches/ghc/ghc-9.14-deterministic-preload-units.patch orders the preload units by unit id, as a8aa18688d2a does. The pin also brings upstream's other changes since b25d99b0 and the hackage.nix and stackage.nix revisions of its lock.

The reproduce script and its steps are unchanged.

## Verification

Each core was built with the patch on two runners, each with its Nix store and build directories on ext4 with another hash seed, and the last derivation built again with its build directory on the file system of the other seed. The cores are equal in all four builds, arm64 8e159b96… and armv7a 5a4e5dfd… (run https://github.com/evgeny-simplex/simplex-chat/actions/runs/47717755660). Without the patch, the two builds of the last derivation differ, c4a54019… and d4c5c699… (job 146297953210 of the same run).
