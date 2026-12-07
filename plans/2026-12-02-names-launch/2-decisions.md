# SimpleX names launch: decisions

The owner's decisions, each with the words it follows. All were made on 2026-12-02 in the Claude Code session and the SimpleX channel.

## One page

### D1. One page at simplex.domains, on GitHub Pages
- Decision: the countdown is the home, and the store is on the same page.
- Words: "current countdown page, with search on /register (so people with codes can register now)"
- Shapes: P1, R1, R2

### D2. Pages with paths of their own
- Decision: `/register`, `/code` and `/names` are paths.
- Words: "I think important pages like /register, /code, /names should exist as paths, so it's convenient to type them from memory."

### D3. register.simplex.domains
- Decision: it stays without a redirect for now, with a line saying the page has moved, and redirects before the presale.
- Words: "keeping register.simplex.domains alive without redirect"; "before presale, probably on December 7-8, TBC"
- Shapes: R3

### D4. The API's address
- Decision: api.simplex.domains.
- Words: "yes, will configure asap"

### D5. The card form's address
- Decision: pay.simplex.domains, served from a small second repository.
- Words: "Let's just make a separate small repo, I think it's simpler and lower risk"
- Shapes: R11

## The presale and the queue

### D6. The presale
- Decision: 24 hours before the sale, the home becomes the search, and people can choose a name and press Pay.
- Words: "countdown becoming small and search available say 24 hours before sale start"
- Shapes: U4

### D7. Pay before the sale
- Decision: Pay leads to a page with the countdown and the order's place in the queue, and every page shows how many people wait.
- Words: "Possibly, we need to let users click "pay" button, so they get to "waiting for invoice" page with the countdown and order in queue? So people can also see how many peole are waiting? and we can show it on all pages too."
- Shapes: U4, R9

### D8. Opening
- Decision: not a page release; the pay buttons appear without a reload.
- Words: "not a release, either a service setting or just happen automatically on time, with launch queue"; "The pay buttons should appear without page reload."
- Shapes: P3

### D9. The limit on a rush
- Decision: one queue in front of invoice creation; code orders are not queued.
- Words: "I think invoice creation queue is sufficient for fairness, and name codes are still processed without queue."
- Shapes: P4, R4, R6

### D10. No hold without payment
- Decision: a name is held only once paid; a later payment for it gets "taken, choose another".
- Words: "we cannot hold names without payment, it's unfair to everybody."
- Shapes: P5, R7

### D11. Per-network limits
- Decision: unchanged.
- Words: "same limit as now per order"

### D12. Testing token
- Decision: a secret token in the address's fragment, set in the service's settings, allows a purchase before the sale; test orders go through the same queue. The link may name its own opening time: the page counts down to it, and its orders get invoices from it, or at once without it. The token in the settings is the only switch of test sales.
- Words: "if parameter with correct code/token is present then pay buttons are available"; "token should allow purchase, not skip the queue"; "Maybe just a single override parameter in the URI? That would change both the countdown clock and would open test sale, provided token is correct? We can then see it in action"; "I think testing can simply pass that parameter?"; on the tokens as the switch: "yes, agreed"
- Shapes: R8

### D13. The sale switch
- Decision: a sale switch, changed by owners' commands in the service's group; the sale opens by itself at its time while the switch is on.
- Words: "sale on/off - switch scheduled/closed before sale, open/close after"; "I think start by itself is fine, keep it"; "that's what I thought it would be"
- Shapes: P3, R5

### D14. Closing sales
- Decision: closing returns to "not started"; invoices already made stay payable and their orders register; stopping the service is the stop of everything.
- Words: "let's not implement it then, it would destabilize the service, and only move back to sale not started state in this case, allowing existing invoices to proceed and orders to complete. If we want a nuclear option we can always simply stop the service"
- Shapes: R10

### D15. Code orders while sales are closed
- Decision: they continue.
- Words: "yes, code orders should continue"
- Shapes: R4

### D17. Waiting orders per address and network
- Decision: at most 7 waiting orders from one address, an IPv4 address or an IPv6 /64, and 100 from one network, an IPv4 /24 or an IPv6 /48, counted in the service's memory.
- Words: "agreed, I'd make 7, but yes"; on 7 per address and 100 per network: "q2 - I agreed in the answers on the page"
- Shapes: P4, R6

### D18. Test orders
- Decision: at most 20 test orders in total, counted in memory, so a restart counts again; past them the token counts as none.
- Words: "I think it's not needed , and I'd just add total count say 20 stored in memory so renewed at launch."
- Shapes: R8

### D19. Names made unavailable while waiting
- Decision: `/unavailable` closes the matching waiting orders at once, with their own close reason; the waiting page shows today's screen for a blocked name.
- Words: "I'd inform the buyer instantly, on the waiting page. We're polling anyway, right?"; "text for waiting can be the same as today for unavailable name (blocked name)"; on the close reason: "ok"
- Shapes: P5

### D20. Waiting orders after a stop
- Decision: waiting orders resume when the stop ends; the queue also runs without `sale_start` while waiting orders exist.
- Words: "why can't we just resume them?"
- Shapes: R10

### D21. Held reads
- Decision: at most 1000 held reads; past them, pages are answered busy and ask again.
- Words: "I'd make it 1000 and ok with busy after that."
- Shapes: R6

### D22. The payment method while waiting
- Decision: the buyer changes the method of a waiting order and keeps its place in the queue.
- Words: "how hard it is to allow "back" where user can change payment method without going back to the end of queue? because that is what anyone would expect."
- Shapes: U4

### D23. Waiting orders of a name another order holds
- Decision: they are closed as soon as another order holds the name, by its payment, by a code or as the name selected for it.
- Words: "q3 - ok, better "as soon as", but if complex - ok at their turn too."
- Shapes: P5

### D24. Unavailable names at an order's turn
- Decision: at its turn, a waiting order is checked against the unavailable list as at Pay, and closed as unavailable.
- Words: on "A waiting order meets the same refusals at its turn as at Pay": "ok, fix"
- Shapes: P5

### D25. Payment accounts per product
- Decision: name orders are paid to the names company's BTCPay store and Stripe account, set in `[names_btcpay]` and `[names_stripe]`; badge orders keep `[btcpay]` and `[stripe]`, and names never fall back to them. The names webhooks are `/webhooks/names/btcpay` and `/webhooks/names/stripe` on api.simplex.domains. The names page reads its Stripe key from `names.stripePublishableKey` (simplex.domains#51, released first). The change is deployed while no name invoice is open; without `[names_stripe]`, name card orders are refused at Pay.
- Words: "we need different wallets for badges and names, which likely means two btcpay servers because they don't support xmr address per storefront. The reason for that is that name sales are handled by another company."; "Multi-instance is urgent, so we'll just have per-product ini settings, propose"; on separate webhooks: "yes, separately, but why register. if we plan to discontinue the page?"; on the section names: "ok"; on deploying while no name invoice is open: "yes obviously"
- Shapes: R1

## Hardening

### D16. Before the launch
- Decision: every hardening step is done before the presale; simplex.domains#33 and simplex-chat#8344 are reworked as part of this work.
- Words: "yes, all hardening steps must complete before launch. We have plenty of time."; "8344 and 33 should be reworked as part of consolidation."
- Shapes: P6, R11
