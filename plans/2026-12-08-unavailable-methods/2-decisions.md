# Unavailable payment methods: decisions

The owner's decisions of 2026-12-08.

## When buyers learn it

### D1. Disabled when the page opens
- Decision: a payment method that cannot take a payment is disabled when Check your order opens, not discovered after the buyer presses Pay.
- Shapes: R4, R5

## How it looks

### D2. Disabled, with a tooltip on hover
- Decision: an unavailable method is a disabled button, with no text under its name and no separate line. On hover, a tooltip says that it is unavailable right now. A phone has no hover, so there the method is only disabled.
- Shapes: R5

### D3. No labels for unavailability
- Decision: the page adds no label or line for unavailability anywhere. Each disabled method, and Pay when it is disabled, shows a tooltip on hover. With no method available, Pay is disabled and its tooltip says that payments are unavailable.
- Shapes: R5, R7
