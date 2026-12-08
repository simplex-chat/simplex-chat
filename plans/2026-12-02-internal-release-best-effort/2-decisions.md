# Decisions

The owner's decisions, made in the SimpleX group of the work on 1–2 Dec 2026; each entry quotes the owner.

## What is released

- D1. A release publishes what passed and reports the rest, by default. 1 Dec. "we really want a best effort release - release what passed, report the rest, as the default option. Rerun would be a rare case when we really need a specific platform that failed, and the failure is sporadic."
- D2. A platform that fails does not hold back the others. 1 Dec. "We may have platform specific failures, that may need investigations, we need to allow to proceed with the release even if some desktop platforms fail"
- D3. Test results inform the approval and do not block it; failures can be fixed while the release goes out. 1 Dec. "yes, that makes sense, and some intermittent failures can be sent to fixes while release is still happening."
- D4. To repeat a failed build, the owner abandons the approval and re-runs the failed jobs; publishing a partial release and re-running in one run is not needed. 1 Dec. "yes, I just want to abandon failed jobs and continue."
- D5. Google Play internal app sharing stays, beside the FOSS test APKs. 1 Dec. "right, that settles it. Yes, we need it."

## Coupling

- D6. Builds do not depend on tests; the Android core libraries are built once, outside the test, and the test takes them. 1 Dec. "can't the core be uploaded even if test failed? I think it can, possibly by splitting this job?", then "ok."

## Time

- D7. The iOS test of a release has a limit of 3 hours 30 minutes of running. 1 Dec. "ok, then let's move to 3:30 and set for 3.5 hours"
- D14. The schedule starts at 02:00 UTC, and the wait for macOS runners is accepted. 4 Dec. Answer C to "How do we shorten the wait for macOS runners?", with "let's start at 2:00".
- D15. A release does not wait for build.yml; build.yml's result and failed jobs are among the results before the approval. 4 Dec. Answer B to "Does a release wait for build.yml to pass on its commit?"

## Reuse and caches

- D8. When the core sources are unchanged, a release reuses the core libraries of the last release the owner approved. 2 Dec. "If we have cached cores from the earlier builds, we of course must use them - they are identical to master's"; then "obv both" to "A. Reuse cores only from your approved releases" and "B. Cache the Haskell dependencies".
- D9. Internal releases also use the Haskell caches, and every release build saves its own, for platforms that build.yml does not build. 2 Dec. "obv both"; "we should add it then"
- D10. Tagged releases, beta and production, keep building without caches. 2 Dec. "ok, yes, it's lower risk of reproducible builds diverging. Ok, keep it for tagged releases (beta and production), and use caches for internal"
- D17. Linux and Windows build their core libraries each time; Android, macOS and iOS reuse theirs as D8 states. 7 Dec. "this is a very large change in 8459 - what does it achieve for us and can it be simpler?"

## Release files

- D11. Release files are kept 30 days; a clean-up deletes them after the owner's decision. 1 Dec. "even more reason to keep it to 30 days, why 7?"

## macOS signing

- D12. The dmg signed and notarized before the approval is acceptable for the test, and is changed before master. 1 Dec. "probably ok for test run, but will need to be changed."
- D16. For signing after the approval, the Apple signing secrets are copied into the environment internal-release; the public releases change after the internal releases are done. 4 Dec. Answer A to "Where do the Apple signing secrets live once the dmg is signed after your approval?", with "we will change release after this release automation is done".

## Later

- D13. The FOSS Android build gets the Internal channel, which downloads the newer test APK and opens Android's installer; checking for updates stays opt-in. 2 Dec. "ok, let's include it in the improvement plan"; "so it will be opt-in to poll whichever release channel the user is using."
