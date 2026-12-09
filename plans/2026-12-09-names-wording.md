# docs, store, ui: names are registered, not sold or owned

Texts about SimpleX names call registration a sale and the registrant an owner. Each listed text changes as stated; other texts stay. Master: e76b323e2 (2026-12-08). Branch: `ep/names-wording`.

## Blog and website

- `blog/20260722-simplex-public-names.md:3`, `:11`, `blog/README.md:29` and `README.md:232`, the post's title: "SimpleX Public Names — a Name Only You Control". The file name and the link stay.
- `blog/README.md:31`: "…a test SimpleX name that people can remember and only you control."
- `blog/20260722-simplex-public-names.md:64`: "…one month after `.simplex` names launch."
- `website/src/token.md:106`: "Community Credits will be used to pay for the infrastructure of large groups and memorable public names."

## Guide

- `docs/guide/register-simplex-name.md:23-24`: "Test names stop working in the app when SimpleX names launch, on 12 December 2026 at 18:00 UTC." The sentence about the app's countdown is removed.

## Protocol overview

`docs/protocol/names-overview.md`, with "registrant" for the holder of a name's key:

- `:34`: "…controlled by a cryptographic key that only its registrant holds."
- `:42`: "…the registrant can point the name to a new link…"
- `:60`: "…the registrant points it to a new link on a different router…"
- `:72`: "A verified name proves that the name's registrant controls the address it points to - not who the registrant is."
- `:89`: "…from the registrant's wallet…", "…held as an ordinary token in the registrant's wallet…", "Subnames are created by the name's registrant…", "…the same model as DNS subdomains."
- `:135`: "Only the registrant's wallet key can set this."
- `:182`: "We plan to add name registration to the SimpleX apps…"
- `:235`: "Compromise of the registrant's wallet key"
- `:237`: "…the registrant's profile claim no longer matches the record, so clients verifying the registrant's profile see a failure…", "Protecting the registration key is the registrant's responsibility…", "A name whose resolution is not extended can also be registered by someone else, so the key must be backed up and resolution extended on time."

## Store service docs

- `apps/simplex-store-service/docs/names.md:3`: "SimpleX names are registered on simplex.domains and on chain. An order is paid by card (Stripe), by Bitcoin or Monero (BTCPay), or with a prepaid code."
- `apps/simplex-store-service/README.md`:
  - `:1115`: "A listed name is registered under the community terms…"
  - `:1180`: "…which is registered as a plain name."
  - `:1262`, the quoted reply: "Only owners can show or switch registration."
  - `:1277-1278`: "…is the lowest resolution price, in cents a year, that the service accepts for a name."
  - `:1290-1293`: "The default is the launch price of the service, $100 for 2 years, the same for every name. To lower the price on chain below the floor, lower the setting and restart first."
  - `:1314`: "…answers the registered names that match it…"

## Store service replies in the owners' group

Files under `apps/simplex-store-service/src/StoreService/`. The command `/sale` and the setting `sale_start` stay.

| Where | Text |
|---|---|
| `Group/Command.hs:256`<br>menu label of `/sale` | Show or switch registration |
| `Group/Command.hs:348`<br>`/sale` from a member below owner | Only owners can show or switch registration. |
| `Group.hs:348`<br>`//sale` from the console | Registration is shown and switched only in the service's group. |
| `Service.hs:477`<br>`/sale` without `sale_start` | Registration has no start time: [names] sale_start is not set. |
| `Service.hs:480`<br>`/sale` when its transaction fails | The registration state could not be read. |

## Apps

| Where | Text |
|---|---|
| What's new, v7.1.5, "SimpleX public names", before 2026-12-12 18:00 UTC<br>iOS `WhatsNewView.swift`<br>Android and desktop `v7_1_simplex_names_descr` | Registration opens December 12. |
| The same entry, from 2026-12-12 18:00 UTC<br>iOS `WhatsNewView.swift`<br>Android and desktop `v7_1_simplex_names_open_descr` | Registration is open. |
| Alert about an expired name of another user<br>iOS `NewChatView.swift:1379`<br>Android and desktop `simplex_name_expired_desc` | ‹name› expired on ‹date›. It can be renewed until ‹date›. |

The What's new entry is chosen when the screen is shown:

```mermaid
stateDiagram-v2
  direction LR
  opens: "Registration opens December 12."
  open: "Registration is open."
  [*] --> opens: now before simplexNamesRegistrationStart
  [*] --> open: now at or after simplexNamesRegistrationStart
```

- `simplexNamesRegistrationStart`, 2026-12-12 18:00 UTC, one constant per platform: `WhatsNewView.swift` (iOS) and `WhatsNewView.kt` (Android and desktop).
- The feature description takes an optional later description with its start time: `descriptionFrom` (iOS), `descrFrom` (Kotlin).
- `WhatsNewView` takes `now`, the current time by default; the previews pass fixed times.

The English strings change, and translations arrive through Weblate:

- iOS: the English text is the key, so each language shows the new English text until it is translated; the 11 translations of "Sale starts on December 12." stay unused until the next update of iOS translations removes them.
- Android and desktop: the keys stay, so the 19 translations of `v7_1_simplex_names_descr` show the earlier text until they are updated in Weblate.
- "Registration is open." is a new string on all platforms, in English until it is translated.
- The expired-name alert is in English only on all platforms.

The snapshot references of What's new are recorded from the CI renders, in both states:

| State | Preview time | Desktop, `apps/multiplatform/common/src/desktopTest/snapshots/` | iOS, `apps/ios/SimpleX Snapshots/References/` |
|---|---|---|---|
| Registration opens December 12. | `previewDate` | `WhatsNewView.PreviewWhatsNewView-*.png` | `NewFeaturesView-*.png` |
| Registration is open. | `simplexNamesRegistrationStart` | `WhatsNewView.PreviewWhatsNewViewNamesOpen-*.png` | `NewFeaturesView_NamesOpen-*.png` |

## Tests

| Test | Text |
|---|---|
| `tests/Bots/StoreService/GroupIntegrationTests.hs:1831` | menu label |
| `tests/Bots/StoreService/GroupTests.hs:137`, `:141` | refusal to a member below owner |
| `tests/Bots/StoreService/NamesOrdersTests.hs:2180` | reply without `sale_start` |
| `apps/ios/SimpleX Unit Tests/NameAlertsTests.swift:43`<br>`apps/multiplatform/common/src/desktopTest/kotlin/chat/simplex/app/NameAlertsTest.kt:178` | alert about an expired name |

## Checks

- Reduced build, tests `SimpleX store service` and `StoreService names`; the Kotlin and iOS unit tests and the snapshot comparisons of the kotlin and ios scopes.
