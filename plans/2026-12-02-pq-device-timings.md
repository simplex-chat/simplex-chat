# Post-quantum cost on devices

## Problem

Post-quantum key agreement in groups is limited to a number of member connections per sent message, set from the cost of a post-quantum ratchet step on the device. This cost is not known for 32-bit Android devices, and the upstream of the sntrup761 code is chosen between OpenSSH and libntruprime by their speed on devices. Messages between apps with OpenSSH's sntrup761 code and the released apps, which use the previous code, are not tested on devices.

## Solution

The command `/debug pq <n>` returns the average time, in milliseconds, of n rounds of:

- sntrup761 key pair generation, encapsulation and decapsulation, and their sum, for the previous code, OpenSSH's code and libntruprime's code (`sntrup761Times` of simplexmq branch ep/sntrup761-bench-openssh, referenced in cabal.project; this build is not merged);
- a ratchet step on receipt of a message, without and with KEM, for X448 ratchets as in connections, with the code used for messages.

Keys, messages and ratchets use OpenSSH's code, as in simplexmq branch ep/sntrup761-openssh. The command runs in the CLI and in Chat console of the apps:

```
post-quantum cost, ms, average of <n> rounds:
sntrup761 previous: key pair <ms>, encapsulation <ms>, decapsulation <ms>, sum <ms>
sntrup761 OpenSSH, used for messages: key pair <ms>, encapsulation <ms>, decapsulation <ms>, sum <ms>
sntrup761 libntruprime: key pair <ms>, encapsulation <ms>, decapsulation <ms>, sum <ms>
ratchet step: <ms>
ratchet step with KEM: <ms>
```

## Acceptance

- The test `should measure post-quantum cost` prints the timings of the CI runner.
- The armv7a and arm64 debug apps of android-emu return the timings on physical devices.
- On one phone, the debug app, SimpleX Debug, and the released app exchange messages in both directions.
