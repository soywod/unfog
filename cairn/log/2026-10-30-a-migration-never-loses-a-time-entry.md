---
cairn: log
change: a-migration-never-loses-a-time-entry
landed: 2026-10-30
---

# A migration never loses a time entry

`migrate` and `task stop` decide by the target (src/time/migrate.rs `execute_at`, src/time/mod.rs `stop`):

- a place whose writes land as they are made (CalDAV, vdir, the local time collection, a vdir directory): create there, then remove the source, as before;
- a calendar of a pimdir store, the entry in the same store (`TimePlace::shares_store`, roots compared resolved): one `add` superseding the source item (`TimePlace::supersede`, through `TaskClient::move_item_from_account`; the local time collection's item by its `seq`), no remove of its own. `migrate` moves an event as an event this way; `task stop` stages its first item this way, the stop of a journal pair after it;
- any other move into a pimdir calendar: refused before anything is written. `migrate` weighs every entry first, so one refused entry moves none.

An entry the target holds only as a queued create is left where it is (`Collected::queued`), and the local time collection is listed with the pending queue folded in, so an entry a staged add supersedes reads as gone. `migrate`'s output gained `queued`.

Tests in src/time/tests.rs, failing on the old code: `a_parked_migration_keeps_the_entry` (worktime 0 after the owner parked the add: the local entry was removed at once), `a_parked_stop_keeps_the_running_entry` (no running entry left after the park), `a_conversion_into_a_pimdir_calendar_is_refused` and `a_migration_from_outside_the_store_into_it_is_refused` (both migrations succeeded and removed the source). Kept green: `a_migration_into_a_pimdir_calendar_lands_at_the_sync`, `a_stop_into_a_pimdir_journal_lands_the_pair`, and the pimdir start/stop test, its local-collection check now read with the queue folded in.

Capabilities moved: time (MODIFIED Time strategies, One running entry, Time migration).
