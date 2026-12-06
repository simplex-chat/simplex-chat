# Android keystore keys without StrongBox: decisions

The owner's decisions, each with the words it follows. Both were made on 2026-12-06 in the SimpleX channel.

### D1. New keys without StrongBox
- Decision: the app creates its keystore keys without StrongBox, on every phone.
- Words: "I think we must do it too, just disable it, and do something to migrate..."
- Shapes: R1

### D2. Keys in StrongBox are moved
- Decision: at app start, each secret stored with a StrongBox key is decrypted and encrypted again with a new key without StrongBox; the StrongBox key is deleted only after the new copy is saved and read back.
- Words: "I think we must do it too, just disable it, and do something to migrate..."; "ok, proceed", to this proposal.
- Shapes: R2, R3, R4, R5
