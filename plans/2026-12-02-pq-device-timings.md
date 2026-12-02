# Post-quantum cost on devices

## Problem

Post-quantum key agreement in groups is limited to a number of member connections per sent message, set from the cost of a post-quantum ratchet step on the device. This cost is not known for 32-bit Android devices.

## Solution

The command `/debug pq <n>` returns the average time, in milliseconds, of n rounds of:

- sntrup761 key pair generation, encapsulation and decapsulation;
- a ratchet step on receipt of a message, without and with KEM, for X448 ratchets as in connections.

The command runs in the CLI and in Chat console of the apps.

## Acceptance

- The test `should measure post-quantum cost` prints the timings of the CI runner.
- The armv7a and arm64 debug apps of android-emu return the timings on physical devices.
