# macOS: links of other schemes open in their apps

## Problem

On macOS, the JDK opens every link with the default browser. Wallet, mail and phone links open in the browser, in place of their apps or the "No wallet app" alert.

## Rule

- On macOS, a link whose scheme is not http or https is opened with `open <link>`, which opens the app that macOS registers for the scheme.
- When `open` fails, the opening throws, and the caller's handling runs: "No wallet app" for a wallet link, "Invalid link" for a mail or phone link.
- On macOS, http and https links open as before. On Linux and Windows, every link opens as before.

```mermaid
flowchart LR
  L["openUri(link)"] --> M{"macOS"}
  M -->|no| B["browser, as before"]
  M -->|yes| S{"scheme"}
  S -->|"http, https, none"| B
  S -->|other| O["open link"]
  O -->|"exit code is not 0"| E["IOException: the caller's alert"]
```

## Changes

- `AppLinks.kt`: `macUriHandler(parentUriHandler, run)`, a `UriHandler` that sends http, https and links without a scheme to the parent handler, and other links to `run(listOf("open", link))`, throwing `IOException` when it returns null.
- `DesktopApp.kt`: on macOS, the main window provides `macUriHandler(parentUriHandler, ::runProcess)` as `LocalUriHandler` to `AppScreen()`.

## Tests

`AppLinksTest.kt`: http, https and HTTPS links go to the parent handler; mail, phone and wallet links go to `open`; a failed `open` throws.
