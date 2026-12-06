# Android: new keystore keys without StrongBox

## Problem

Since v7.1.0, the Android app creates the keys that protect the database passphrase and the passcodes in StrongBox, on Android 12 and later. On some phones StrongBox fails to create the key with an error other than `StrongBoxUnavailableException`, and a new install stays on "loading database" ([#8462](https://github.com/simplex-chat/simplex-chat/issues/8462)).

## Decision

New keystore keys are created without StrongBox, on every phone: `createSecretKey` in Cryptor.android.kt no longer requests StrongBox. The owner's words, 2026-12-06: "just make another pr that stops using strongbox".

Keys created in StrongBox by earlier versions are kept and read as before; moving them out of StrongBox is [#8468](https://github.com/simplex-chat/simplex-chat/pull/8468).

```mermaid
flowchart LR
  N[new key] --> K[normal keystore: TEE, or software]
  O[key of an earlier version] --> S[kept where it is, StrongBox included]
```

## Tests

- android-emu: a new install reaches the chat list.
