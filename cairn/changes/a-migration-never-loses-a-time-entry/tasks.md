---
cairn: tasks
change: a-migration-never-loses-a-time-entry
---

# Tasks

- [x] Tests first, failing on the old code: a migration from the local time collection into a pimdir calendar whose add the owner parks keeps the entry; a `task stop` whose queued event the owner parks keeps the running entry
- [x] Test: a migration from a vdir directory into a pimdir calendar, and a conversion into a pimdir calendar, are refused and write nothing
- [x] Test: a migration and a stop on pimdir stage one superseding add, the drain landing the entry and emptying the local time collection
- [x] `migrate`: plan every entry first (direct, superseding add, refused, queued at the target), refuse before any write, `queued` in the output
- [x] `stop`: superseding add into a pimdir calendar, refusal from outside the store
- [x] fmt, clippy, tests
- [x] Spec folded (spec/time.md Time strategies, One running entry, Time migration), CHANGELOG, log entry, `status: landed`
