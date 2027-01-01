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
- D15. A payment to a Bitcoin or Monero address that SimpleX's wallets do not scan is always recoverable from what the buyer has: the browser keeps each crypto order's offset, the order's reference includes it in base64url, and the operators recover the payment with the payee keys script's `recover` mode, sweeping it into the main wallet. 2026-12-16, conversation.
- D16. Every pinned address is a list: the sponsor, the name policy, the resolver, the Stripe key and the card page's origin. The page uses the value the service names only when it is in its list. The chain id and the TLD stay single. 2026-12-16, conversation.
- D17. Address validation is watched before it is enforced. The service logs and counts its comparison of every name invoice and cancels a mismatched one only with its cancelling setting on; the page reports its check of every address, which the service counts and logs, and withholds an unproven one only in a release that switches withholding on. Both are switched on after a period with no failure, its length decided then. The reports and the metrics stay after enforcement, so that either switch can be turned off: cancelling with the setting and a restart, withholding with a page release. 2026-12-16, conversation.
- D18 (questions 2 and 3). The page holds only the receiving branch's public key of each Bitcoin wallet and the primary address of each Monero wallet, which validate an address without deriving or watching the others. The owner fills the page's lists from the payee keys script, run offline on the wallets' own keys and compared with the service's start line. 2026-12-16, conversation.
- D19 (G1). The names page deploys only after pay.simplex.domains serves the new card page: a step of its own in the card job, after the push, waits for it up to 15 minutes and fails otherwise, so the wait is visible in the run's log. 2026-12-18, conversation.
- D20 (G2). The deploy key that pushes to pay.simplex.domains is a secret of the owner's environment "pay.simplex.domain release", which only master can use, and of no other place in simplex.domains. 2026-12-18, conversation.
- D21. The card box holds its room for Stripe's form alone; the dev stand-in is drawn at its own height, as before the frame. 2026-12-29, conversation.
- D22 (question 6). A card payment being confirmed has no time limit: the frame covers the window until Stripe answers or the frame loads again. 2026-12-29, conversation.
- D23. The card form shows its card fields at once, with no click to open them, and the room the page keeps for it is the height it draws at. The room is set from the box's width as the frame mounts: 169 px from 600 px, and 255 px below. The card page never scrolls. 2027-01-01, conversation.
- D24. Every text of the card form is readable in the light and the dark theme, when mounted in either and when the theme is switched after the mount. 2027-01-01, conversation.
