---
cairn: change
id: a-parked-write-shows
status: landed
created: 2026-10-30
---

# A parked write shows

Phase A of the pimdir stable-release plan (2026-10-30): the parked actions of `pimdir status`, split out of pimdir-errors-say-what-to-do, the one part of it the current io-pimdir API (4c3353e) already serves.

## Why

A pimdir write is queued; the store's owner applies it at the next sync, or parks it when it judges it unappliable (a live duplicate of its key, a capability the calendar lacks, STORAGE §15.2). A parked write is never applied nor pushed, and unfog showed nothing of it: `pimdir status` counted pending creates only (src/pimdir/status.rs), and a capture, a clarification or a time entry the owner parked just never appeared.

## What

- `pimdir status` counts each calendar's parked writes (`parked` on its row) and lists them (`parked`: id, tasklist, action, when it was queued, why it was parked), from `PimdirReader::parked_actions`, narrowed to the account's calendars.
- `gtd review` ends with the parked writes of every account of its scope (`parked`, each with its account), pointing at `pimdir status`.
- `TaskClient::parked` answers them on pimdir, none on a backend that does not queue writes.
