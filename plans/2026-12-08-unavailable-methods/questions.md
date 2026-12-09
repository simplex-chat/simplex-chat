# Unavailable payment methods: open questions

## Q7. The tooltip on a phone
- Open: how a buyer on a touch screen learns why a method, or Pay, is disabled, as a phone has no hover.
- Around it: D2 and D3, a tooltip on hover and no labels.
- Options:
  - A, recommended: a tap on a disabled method or on the disabled Pay shows its tooltip, with the hover's text, and a tap elsewhere hides it. Still no labels or lines.
  - B: on a phone, the method and Pay are only disabled.

## Q3. The chosen method becomes unavailable
- Open: what Check your order chooses when the stored choice, or the choice on the open page, becomes unavailable.
- Options:
  - A, recommended: another available method is chosen, Bitcoin for card, Monero for Bitcoin, Bitcoin for Monero, else the first available; Pay names it, as after today's refusal.
  - B: the choice stays, and Pay is off until the buyer chooses another method.

## Q4. A closed invoice whose method is unavailable
- Open: "Get a new invoice" on a closed invoice, which orders the name again with the invoice's method.
- Options:
  - A, recommended: when that method is unavailable, the page shows at once the note shown today after pressing it, "Bitcoin is unavailable right now. Please order the name again to pay another way.", and the button is off.
  - B: as today, the note after pressing the button.

## Q5. The line after a refusal at Pay
- Open: whether the line "Bitcoin is unavailable right now. Please choose another way to pay." stays as the answer to a pressed Pay, now that the page adds no other text for unavailability.
- Options:
  - A, recommended: it stays. It answers the buyer's action, and the disabled method alone does not say why Pay did nothing.
  - B: it goes; the refused method is only disabled, with its tooltip.

## Q6. Queued orders of an unavailable method
- Open: the invoice queue takes a token of the BTCPay ceiling, 30 invoices a minute for all clients, before it asks BTCPay, also for an order whose method is unavailable. During a Monero outage, queued Monero orders spend tokens that Bitcoin orders share. This predates the change.
- Options:
  - A, recommended: a later change skips an unlisted method in the queue.
  - B: as today.
