# Android keystore keys without StrongBox: specification

## 1. Types

```kotlin
interface CryptorInterface {
  fun decryptData(data: ByteArray, iv: ByteArray, alias: String): String?
  fun encryptText(text: String, alias: String): Pair<ByteArray, ByteArray>
  fun deleteKey(alias: String)
  fun keyStorage(alias: String): String?
  fun decryptText(data: ByteArray, iv: ByteArray, alias: String): String?
  fun isStrongBoxKey(alias: String): Boolean
}

class KeyStoreItem(
  private val alias: String,
  val passphrase: SharedPreference<String?>,
  val initVector: SharedPreference<String?>,
  private val staged: SharedPreference<String?>,
  private val cryptor: CryptorInterface = chat.simplex.common.platform.cryptor,
) {
  fun moveFromStrongBox()
}
```

| Member | Android | Desktop |
|---|---|---|
| `decryptText` | the secret, or null when the key is absent or the decryption fails; no alert | `String(data)` |
| `isStrongBoxKey` | the key exists and its security level is StrongBox, on API 31 and later; false before | false |

| Stored | Name |
|---|---|
| Staged copy | preferences `StagedDBPassphrase`, `StagedAppPassphrase`, `StagedSelfDestructPassphrase`: `<base64 data>:<base64 iv>`, written in one call |
| Staging key | keystore alias `<alias>Staged` |

## 2. State machine

`moveFromStrongBox` runs once per app start, before the first read of a secret, and takes one step decided by the stored data that the start reads from disk. Android writes preferences to disk after `set` returns, while keystore changes are written at once; so a step deletes a key or a copy only when its replacement was read back from disk at the start.

| Staged copy | Stored secret | Key | Step |
|---|---|---|---|
| absent | readable | StrongBox | stage: a copy with the staging key, read back, saved |
| absent | absent | StrongBox | delete the key |
| absent | unreadable | StrongBox | none |
| absent | any | not StrongBox | delete the staging key, if any |
| present, unreadable | any | any | none |
| present | equal to the copy | StrongBox | rewrite: delete the key, save the secret with a new key |
| present | unreadable | not StrongBox | rewrite |
| present | unreadable | StrongBox | none |
| present | equal to the copy | not StrongBox | delete the staged copy |
| present | different from the copy | any | delete the staged copy |
| present | absent | any | delete the staged copy |

```
moveFromStrongBox():
  if staged copy absent:
    if isStrongBoxKey(alias): stage() else deleteKey(stagingAlias)
    return
  secret <- decryptText(staged copy, stagingAlias); stop if null
  current <- stored secret
  inStrongBox <- isStrongBoxKey(alias)
  if passphrase absent or current != null and (current != secret or not inStrongBox):
    staged copy := null
  else if current = secret or not inStrongBox:
    deleteKey(alias)
    set(secret)                    -- a new key without StrongBox

stage():
  secret <- stored secret
  if secret:
    copy <- encryptText(secret, stagingAlias)
    if decryptText(copy, stagingAlias) = secret: staged copy := copy
  else if passphrase absent:
    deleteKey(alias)
```

A secret that the person changes during the move differs from the staged copy, and one that the person removes leaves the stored secret absent: in both cases the staged copy is deleted, and a secret changed while its key is in StrongBox is moved again from the start.

## 3. Changes by module

| File | Change |
|---|---|
| common/src/androidMain/.../platform/Cryptor.android.kt | `createSecretKey` without StrongBox; `decryptText`; `isStrongBoxKey`; the cipher steps of `decryptData` shared with `decryptText` |
| common/src/desktopMain/.../platform/Cryptor.desktop.kt | `decryptText`, `isStrongBoxKey` |
| common/src/commonMain/.../platform/Cryptor.kt | the two members |
| common/src/commonMain/.../views/helpers/DatabaseUtils.kt | `staged` and `cryptor` of `KeyStoreItem`, `moveFromStrongBox`, `stage`, `stored`; `moveKeysFromStrongBox` for the three items, each failure logged |
| common/src/commonMain/.../model/SimpleXAPI.kt | the three preferences of the staged copies |
| android/src/main/java/chat/simplex/app/SimplexApp.kt | `DatabaseUtils.moveKeysFromStrongBox()` after `runMigrations()` |
| apps/multiplatform/spec/database.md | `CryptorInterface` and the move |

## 4. Tests

| Rule | Test |
|---|---|
| R2 | commonTest `KeystoreMoveTest`, with a fake `CryptorInterface` and preferences that reach the fake disk only at a restart: a StrongBox key is moved with the secret unchanged, the staged copy and the staging key deleted, and a further start changes nothing; a key outside StrongBox is kept |
| R3 | `KeystoreMoveTest`: in each of four starts, every number of keystore changes before a crash and every number of preference writes that reach the disk; after each, the following starts end with the secret moved and unchanged; a secret that StrongBox cannot decrypt stays as it was and is moved once StrongBox decrypts it |
| R4 | `KeystoreMoveTest`: the secret changed or removed after the first, second or third start ends as the person left it |
| R1, U1 | android-emu, scripted test: a new install opens; the emulator has no StrongBox |

## 5. Order of work

1. master: this plan and the change.
2. stable: [#8256](https://github.com/simplex-chat/simplex-chat/pull/8256), merged, creates a key in the normal keystore when StrongBox fails to create it; this change on stable follows Q1. When stable is merged to master, `createSecretKey` of master is kept.
