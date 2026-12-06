# Android keystore keys without StrongBox: questions

### Q1. The change on stable
- Open: whether the change is released from stable, before the next release from master.
- Around it: v7.1.6 is released from stable and creates keys in StrongBox (D1, D2 change that).
- Options:
  - In stable, in #8256, for a patch release: new installs open on the phones of #8462 within days.
  - In master only: those phones wait for the next release.
- Recommendation: stable, in #8256.
