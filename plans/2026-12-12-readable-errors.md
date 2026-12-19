# Readable error texts

## Problem

A user reported this migration alert: `chat.simplex.common.model.API$Error@422a3d5e`. It names no cause.

Earlier fixes of this kind:
- 32688964dc: server test error
- c6122f9637: group profile error

## Causes

| Cause | Text shown |
|---|---|
| Kotlin `toString()` of a class that is not a data class | `Class@hash` |
| Kotlin data class holding such a class | `Data(field=Class@hash)` |
| Kotlin `$EXCEPTION` resolved to the companion object of the `@Serializable` class | `EXCEPTION Class$Companion@hash` |
| Swift `localizedDescription` of an `Error` without `LocalizedError`, through `any Error` | `The operation couldn't be completed. (Type error N.)` |

## Changes

Android, desktop, alerts:
- `uploadStandaloneFile`
- `downloadStandaloneFile`

Android, desktop, error converters:
- `ProxyClientError.string`
- `RCErrorType.EXCEPTION.string`

Android, desktop, chat console:
- `PublicGroupCreationFailed`
- `GroupRelaysAddFailed`
- `ChatRelayTestResult`
- `SubscriptionStatusEvt`
- `RemoteCtrlStopped`

Android, desktop, log:
- `standaloneFileInfo`
- database migration result

iOS:
- `ChatError` conforms to `LocalizedError`, with the text of `chatErrorString`.
- `RuntimeError` conforms to `LocalizedError`, with its message.

```mermaid
flowchart LR
  E[error from core] --> K{Kotlin}
  E --> S{Swift}
  K -->|before: toString| H[Class@hash]
  K -->|after: details, .string, JSON| R[readable text]
  S -->|before: Error.localizedDescription| G[generic text]
  S -->|after: LocalizedError.errorDescription| R
```

## Tests

- `ErrorTextTest`: converters and console texts.
- `StandaloneFileErrorTest`: migration upload and download errors on the core's recorded responses (`tests/fixtures/api/files/standalone-errors.json`).
- iOS: compile in CI; alert checked in the iOS simulator run.
