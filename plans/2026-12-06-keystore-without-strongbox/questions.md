# Android keystore keys without StrongBox: questions

### Q1. The move on stable
- Open: whether stable also gets this change, beyond #8256.
- Around it: stable has #8256 (35cf5725e): a key that StrongBox fails to create is created in the normal keystore, so new installs open on the phones of #8462 from the next stable release. Keys already in StrongBox stay there on stable.
- Options:
  - Master only: the move reaches users with the next release from master, after its betas; a stable patch release changes only the fallback.
  - Stable too: keys leave StrongBox one release earlier, with new code in a patch release that no beta tested.
- Recommendation: master only.
