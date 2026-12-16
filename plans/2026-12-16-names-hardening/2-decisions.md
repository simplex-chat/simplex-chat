# Decisions

## Scope

- D1. The card form runs on its own origin, pay.simplex.domains. 2026-12-02, conversation.
- D2. The page holds only the values that decide where signatures and payments go. 2026-12-15, conversation.
- D4. This plan, on master, replaces the plan of the branch names-2; the existing commits of #8344 and simplex.domains #33 are taken onto master, and the pull requests of that work are closed once replaced. 2026-12-15, conversation.
- D5. The work is two pull requests: the card form isolated on pay.simplex.domains first, then the payment and chain hardening. 2026-12-15, conversation.
- D6 (Q4). The store service holds the Monero wallet's private view key, to prove each Monero address. 2026-12-15, on the plan's page.
- D7 (Q3). The name address and its link to the SimpleX Names app are a later step of their own. 2026-12-15, on the plan's page.
- D8 (Q5). The badge page's card form is left as it is. 2026-12-15, on the plan's page.
- D9. The page holds no terms, prices, years or term start, and compares no answer of the service with them; they are taken from the service as before (R9). 2026-12-15, conversation.
- D10. While a card payment is confirmed, the card frame covers the window, the card page's background transparent, so the names page shows under Stripe's own overlay for 3-D Secure, as before the frame; at the outcome the frame returns to the form's size. 2026-12-16, conversation.
- D11. The live Stripe publishable key that `MAINNET` holds is the names Stripe account's. 2026-12-16, conversation.
- D12. The card page checks the Stripe account alone: its key must read the PaymentIntent; the amount, the currency and the payment method types are not compared. 2026-12-16, conversation.
- D13. simplex.domains's own workflow builds the card page and pushes the built files to pay.simplex.domains, which GitHub Pages serves from its branch; pay.simplex.domains keeps no code, and a deploy key with write access to it is a secret of simplex.domains. 2026-12-16, conversation.
- D14. A stored signature that changed values refuse is not signed again: it fails its order, as now. Before a contract that buyers' signatures name is replaced at a new address, by a new deployment or by an upgrade that changes the sponsor's EIP-712 domain or the `RegisterName` type, the operators wait until no signed order is waiting to be registered. 2026-12-16, conversation.
