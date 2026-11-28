---
cairn: log
change: a-parked-write-shows
landed: 2026-10-30
---

# A parked write shows

Split out of pimdir-errors-say-what-to-do, on io-pimdir 4c3353e's `PimdirReader::parked_actions`.

- `pimdir status` counts each calendar's parked writes (`parked` on its row) and lists them with id, tasklist, action, `createdAt` and the error (src/pimdir/status.rs, `PimdirBackend::parked`, narrowed to the account's calendars).
- `gtd review` ends with the parked writes of each account of its scope (`parked`, `ReviewParked`), through `TaskClient::parked`, none off pimdir.

Tests: `a_parked_write_shows_in_the_status` (src/pimdir/backend.rs) and `the_review_names_a_parked_write` (src/gtd/tests.rs), a duplicate add the owner parks.

Capabilities moved: backends (added pimdir status shows parked writes), gtd (MODIFIED Review).
