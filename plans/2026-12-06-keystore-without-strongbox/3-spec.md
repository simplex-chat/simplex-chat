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

| Staged copy | Key | State | Next step |
|---|---|---|---|
| absent | StrongBox, secret readable | StrongBox | stage, then rewrite |
| absent | StrongBox, no stored secret | StrongBox | delete the key |
| absent | StrongBox, secret unreadable | StrongBox | none, until a later start |
| present, readable | any | Staged or Rewritten | rewrite |
| present, unreadable | any | Staged | none, until a later start |
| absent | not StrongBox | Moved | delete the staging key, if any |

```
moveFromStrongBox():
  if staged copy present:
    secret <- decryptText(staged copy, stagingAlias)
    if secret: rewrite(secret)
  else if isStrongBoxKey(alias):
    secret <- stored secret
    if secret:
      copy <- encryptText(secret, stagingAlias)
      if decryptText(copy, stagingAlias) = secret:
        staged copy := copy
        rewrite(secret)
    else if passphrase absent:
      deleteKey(alias)
  else:
    deleteKey(stagingAlias)

rewrite(secret):
  deleteKey(alias)
  set(secret)                      -- a new key without StrongBox
  if stored secret = secret:
    staged copy := null
    deleteKey(stagingAlias)
```

A key or a copy is deleted only after the copy that replaces it is read back, so the secret is readable after each write: from the stored secret until the staged copy is saved, from the staged copy until the new stored secret is read back.

## 3. Changes by module

| File | Change |
|---|---|
| common/src/androidMain/.../platform/Cryptor.android.kt | `createSecretKey` without StrongBox; `decryptText`; `isStrongBoxKey`; the cipher steps of `decryptData` shared with `decryptText` |
| common/src/desktopMain/.../platform/Cryptor.desktop.kt | `decryptText`, `isStrongBoxKey` |
| common/src/commonMain/.../platform/Cryptor.kt | the two members |
| common/src/commonMain/.../views/helpers/DatabaseUtils.kt | `staged` and `cryptor` of `KeyStoreItem`, `moveFromStrongBox`, `moveKeysFromStrongBox` for the three items, each failure logged |
| common/src/commonMain/.../model/SimpleXAPI.kt | the three preferences of the staged copies |
| android/src/main/java/chat/simplex/app/SimplexApp.kt | `DatabaseUtils.moveKeysFromStrongBox()` after `runMigrations()` |
| apps/multiplatform/spec/database.md | `CryptorInterface` and the move |

## 4. Tests

| Rule | Test |
|---|---|
| R2 | commonTest `KeystoreMoveTest`, with a fake `CryptorInterface` and preferences in memory: a StrongBox key moves; the secret is unchanged; the staged copy and the staging key are deleted; a second move changes nothing |
| R3 | `KeystoreMoveTest`: the move is stopped after each of its writes in turn, the writes after it are lost, and the next move ends in the moved state with the secret unchanged; a secret that StrongBox cannot decrypt stays as it was |
| R1, U1 | android-emu, scripted test: a new install opens; the emulator has no StrongBox |

## 5. Order of work

1. master: this plan and the change.
2. stable: the change, in [#8256](https://github.com/simplex-chat/simplex-chat/pull/8256), after Q1.
