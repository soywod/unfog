---
cairn: log
change: live-provider-tests
landed: 2026-11-29
---

# Live provider tests, Fastmail first

Step 11 of the-family-standards, in part.

- **tests/fastmail.rs**: an `anonymous` module (a made-up user on example.org against Fastmail's CalDAV root: `account check` exits 3 with the row refused `HTTP 401`, `tasklist list` exits 1 the same way) and a `credentialed` one over `UNFOG_FASTMAIL_USER` and `UNFOG_FASTMAIL_PASSWORD` (the check answers; a task added in the long-lived `pimalaya-live-unfog-tasks` reads back, is done, is deleted), serial, clearing the tasks it owns, never deleting the tasklist. `UNFOG_FASTMAIL_SERVER` points it at another server.
- **CI**: the `live` job of .github/workflows/tests.yml, weekly and by hand, the credentialed step in pimalaya/unfog alone once its secrets exist; actionlint passes.

Verified: the credentialed module twice against the local Radicale (tests/radicale.sh), the tasklist created on the first run and found on the second. The anonymous module was not run, reaching Fastmail; the refusal it reads was observed on Radicale with a bad password. No live run was made.

Left, in the change's tasks: tests/google.rs, the cases of tests/caldav.rs and of provider-tests-google moved into the live suites, tests/live.sh and live-guard.py retired, and the owner's go for each live run.

Capabilities moved: packaging (Live provider suites).
