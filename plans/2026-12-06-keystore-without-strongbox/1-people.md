# Android keystore keys without StrongBox

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Specification: [3-spec.md](3-spec.md). Open questions: [questions.md](questions.md).

## 1. Problem

Since v7.1.0, the Android app creates the keys that protect the database passphrase and the passcodes in StrongBox, on Android 12 and later. On some phones StrongBox fails to create the key, and a new install stays on "loading database" ([#8462](https://github.com/simplex-chat/simplex-chat/issues/8462)). StrongBox is unreliable on some phones, and the app cannot read a passphrase whose key fails.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A person who installs the app on a phone where StrongBox fails | The app creates its database and opens |
| U2 | A person whose app keeps keys in StrongBox, after the update | The keys are in the phone's keystore without StrongBox; the passphrase and the passcodes are unchanged; nothing is asked |
| U3 | A person who sets the app passcode or the self-destruct passcode | The passcode is saved on every phone |
| U4 | A person who opens the database passphrase settings | Sees where the key is kept: "TEE" after the move |

## 3. Product surface

No new screen. The footer of the database passphrase settings shows the key's storage: "Android Keystore (TEE) is used to securely store passphrase", in place of "(Secure element)", after the move.

## 4. Rules

| | Rule |
|---|---|
| R1 (U1, U3) | New keystore keys are created without StrongBox. |
| R2 (U2) | At app start, each secret whose key is in StrongBox is encrypted again with a new key without StrongBox, and the StrongBox key is deleted. |
| R3 (U2) | The secret stays readable at every step of the move: a key or a copy is deleted only after its replacement is read back at a later app start, so an interrupted move, a failed write or a full disk loses nothing. |
| R4 (U2) | A secret that the person changes or removes during the move stays as the person left it. |
| R5 (U2) | The move shows nothing and asks nothing. |

The secrets: the database passphrase, the app passcode and the self-destruct passcode.

## 5. System design

Each app start takes one step of the move, decided by what the previous starts saved.

```mermaid
stateDiagram-v2
  [*] --> StrongBox: key of the secret in StrongBox
  StrongBox --> Staged: start 1, a copy encrypted with a staging key and saved
  Staged --> Rewritten: start 2, StrongBox key deleted, secret saved with a new key
  Rewritten --> Done: start 3, staged copy deleted
  Done --> Moved: start 4, staging key deleted
  StrongBox --> StrongBox: StrongBox cannot decrypt, repeated at the next start
  Staged --> StrongBox: the person changed the secret, staged copy deleted, the move repeated
  Staged --> Done: the person removed the secret, staged copy deleted
  Moved --> [*]
```

| Choice | Taken | Other options and their cost |
|---|---|---|
| When | At every app start, before the first read of a secret | Once, by the app's version: a failed move is never repeated |
| Safe copy | One preference with a staged copy under a staging key | Delete and create the key in place: an interruption loses the secret; a new key name for every secret: two names to read for every install |
| Steps | One per start, each after its input is read back from disk | All in one start: preferences reach the disk later than keys are deleted, so a crash or a full disk could lose the secret |
| Where | `KeyStoreItem`, with the keystore operations of `CryptorInterface` | Android code only: the move is tested only on a phone |
