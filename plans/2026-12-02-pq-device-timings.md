# Post-quantum cost on devices

## Problem

Post-quantum key agreement in groups is limited to a number of member connections per sent message, set from the cost of a post-quantum ratchet step on the device. This cost is not known for 32-bit Android devices, and the upstream of the sntrup761 code is chosen between OpenSSH and libntruprime by their speed on devices.

## Solution

The command `/debug pq <n>` returns the average time, in milliseconds, of n rounds of:

- sntrup761 key pair generation, encapsulation and decapsulation, and their sum, for the current code, OpenSSH's code and libntruprime's code (`sntrup761Times` of simplexmq branch ep/sntrup761-bench, referenced in cabal.project; this build is not merged);
- a ratchet step on receipt of a message, without and with KEM, for X448 ratchets as in connections, with the current code.

Keys, messages and ratchets use the current code. The command runs in the CLI and in Chat console of the apps:

```
post-quantum cost, ms, average of <n> rounds:
sntrup761 current: key pair <ms>, encapsulation <ms>, decapsulation <ms>, sum <ms>
sntrup761 OpenSSH: key pair <ms>, encapsulation <ms>, decapsulation <ms>, sum <ms>
sntrup761 libntruprime: key pair <ms>, encapsulation <ms>, decapsulation <ms>, sum <ms>
ratchet step: <ms>
ratchet step with KEM: <ms>
```

## Acceptance

- The test `should measure post-quantum cost` prints the timings of the CI runner.
- The armv7a and arm64 debug apps of android-emu return the timings on physical devices.
