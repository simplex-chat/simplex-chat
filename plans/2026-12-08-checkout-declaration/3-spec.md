# Checkout declaration: specification

Part 3, for the agents who implement and review the work. Parts 1 and 2: [1-people.md](1-people.md), [2-decisions.md](2-decisions.md). It follows the recommendation of each open question in [questions.md](questions.md).

## 1. Types

`StoreService.Names.Store`:

```haskell
-- | The version of the sanctions restrictions text the buyer confirmed; from 1.
newtype DeclarationVersion = DeclarationVersion Int

instance J.FromJSON DeclarationVersion -- an integer from 1
instance J.ToJSON DeclarationVersion
instance FromField DeclarationVersion
instance ToField DeclarationVersion

data NewRegistration = NewRegistration {..., nrgDeclaration :: DeclarationVersion}
data NameRegistrationOrder = NameRegistrationOrder {..., nrDeclaration :: Maybe DeclarationVersion} -- Nothing for an order placed before this change

selectRegistration :: DB.Connection -> NameRegistrationOrder -> OrderFields -> NameReveal -> DeclarationVersion -> UTCTime -> IO VersionWrite
```

`StoreService.Web.Names`:

```haskell
data NameCommand
  = NCOrder {..., declaration :: DeclarationVersion}
  | NCCodeOrder {..., declaration :: DeclarationVersion}
  | NCSelectName {..., declaration :: DeclarationVersion}
  | ...
```

`StoreService.Web.Names.Orders` and `StoreService.Web.Names.Owner`: `InvoiceOrder`, `CodeOrder` and `SelectionRequest` read `declaration`; `nameInvoiceHandler`, `codeOrderHandler` and `selectNameHandler` take the version, and `selectName` passes it to `selectRegistration`.

`StoreService.Names.View`: `RegistrationView {..., vwDeclaration :: Maybe DeclarationVersion}`, null when Nothing, as the view's other optional fields.

simplex.domains:

```ts
// views/terms.ts: the restrictions' one copy, which the dialog draws and the dApp copies
export const RESTRICTIONS = { version: 1, title, intro, lead, restricted: [...] }
export const DECLARATION_VERSION = RESTRICTIONS.version

// session.ts, Checkout: the box on Check your order
declared?: boolean

// api.ts, RegistrationView
declaration?: number | null

// api.ts, NameCommand
| { type: "order"; ...; declaration: number }
| { type: "codeOrder"; ...; declaration: number }
| { type: "selectName"; ...; declaration: number }
```

## 2. State machines

Check your order's main button, as for the terms box:

| State | Event | Next |
|---|---|---|
| box unticked | ticked | the button follows its other conditions |
| box ticked | unticked | button off |
| box ticked | the order refused, or sent | the box stays ticked in the tab's checkout |

## 3. Flows

As in part 1, section 4. An order placed again from an order's page (`placeAgain` in `src/views/order.ts`: a new invoice, an order after a card form that failed, another method for a waiting order) sends the `declaration` of the order's view; a view without one sends none, and the order is refused.

## 4. Protocol and API

- `declaration`: a JSON integer from 1 to 2147483647, the range of the PostgreSQL column, in the commands `order`, `codeOrder` and `selectName` of `POST /api/names`, and in the bodies of `POST /api/invoice` (name), `POST /api/name/register` and `POST /api/registration/ID/name`. Missing, not an integer, or outside that range: `400 {"type": "bad_request"}`, as the request's parse failure, before every other check of the order.
- Unknown fields are ignored, so a page that sends the field works with a service built before it.
- The registration view includes `declaration`, the stored version, null for an order without one; the page reads it as optional and nullable, as a service built before this change omits it.
- The sanctions clause is in the apps' Conditions of Use, PRIVACY.md ("Changes to the conditions"); docs/NAMES-CONDITIONS.md has none. Neither file changes.

## 5. Database

Migration `20261208_declaration`, SQLite and PostgreSQL:

```sql
ALTER TABLE @name_registrations ADD COLUMN declaration_version INTEGER;
-- down
ALTER TABLE @name_registrations DROP COLUMN declaration_version;
```

Written by `insertRegistration` (paid, waiting and code orders), `rechooseWaiting` (the new request's version) and `selectRegistration` (the selection's version); read with the order's row. Orders and code registrations made before this change keep `declaration_version` NULL until a name selected for them after a take writes the selection's version (`selectRegistration`); a new invoice or another method chosen on such an order's page is sent without a version, and refused (Q6).

## 6. Changes by module

- `StoreService.Names.Store`: `DeclarationVersion`, `nrgDeclaration`, `nrDeclaration`, the column in the three writes and in the row read.
- `StoreService.Names.Orders`: `selectName` passes the version.
- `StoreService.Names.View`: `declaration` in the view.
- `StoreService.Web.Names`: the field in three commands; `StoreService.Web.Server`: `namesHandler` passes it.
- `StoreService.Web.Names.Orders`, `StoreService.Web.Names.Owner`: the old bodies and the handlers.
- Migrations and schema dumps; the recorded registration views in tests/fixtures/store-service/rest-api; README, a section "Checkout declaration" after "Sanctioned addresses"; docs/names.md, the order handlers, 3.1, 3.3, 3.6 and 3.13.
- apps/simplex-domains: the submodule at the page's change, so that names-e2e runs its cases against this service.
- simplex.domains: the box on Check your order and the restrictions' dialog its word "sanctions" opens; the field in the three commands; `placeAgain` sends the view's version; the mock and its old routes refuse a request without it, and its views answer it; the README.

## 7. Tests

| Rule | Test |
|---|---|
| R4 | each of `order`, `codeOrder` and `selectName`, and each of the three old routes, without `declaration`, with 0 and with 2147483648: 400, no provider call, no code reservation, no row |
| R3 | the column holds the version for a paid order, a waiting order, a code order, a waiting order's change of method and a selection |
| R5 | the view answers the stored version, and none for a row without one; the page's `placeAgain` sends the view's version |
| R1 | page unit tests: Pay stays off until the box is ticked; browser tests: the box with Card, Bitcoin, Monero, a code, codes-only and a selection |
| R2 | browser test: the word "sanctions" opens the dialog with the version and the list, and Close takes the focus back to it, the box unticked |
| R4 | browser test: the mock refuses an order without the field, as the service does |

## 8. Order of work

1. simplex.domains: the page, its tests and its screen baselines; merged and deployed first.
2. simplex-chat: this plan, the service, its tests and docs, the submodule; deployed after 1, before the presale opens.
3. simplex-domains-app-v3: the box on Pricing, and the version in the name check that the dApp's name check change defines.
