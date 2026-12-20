# The CPU check runs for iOS only

## Problem

The armv7a core fails its CPU check on master-914 (#8446, run 49623346728): "25 instructions beyond the minimum CPU".
The flagged words are data: the first word of GHC info tables, which split sections (#8551) leave without a `$d`
mapping symbol in the linked libsimplex.so.

## Decision

- The Android cores are not checked: no Android crash motivated the check, and on a linked library it decodes data.
- The iOS check stays: it reads the archives before the link, and it guards the A7 flags of #8565,
  whose loss is invisible on CI's Apple-silicon runners.

```mermaid
flowchart LR
  I["iOS core: archives"] --> C["check-cpu.awk, A7"] --> S["strip, package"]
  A["Android cores: libsimplex.so"] --> S2["strip, package"]
```
