---
cairn: log
change: time-entries-are-events
landed: 2026-11-29
---

# Time entries are events, kept in the backends

Step 3 of the-family-standards, its proposal being that change's step section, with the owner's rulings of 2026-11-28: VJOURNAL dropped (the journal CLI owns it), no time entry outside the backends (D1, pimdir being the answer to offline), and no timer kept, what runs being read from appended starts and stops as 1.x's event log did (D7).

- **One shape** (src/time/entry.rs): a time entry is a transparent VEVENT relating to its task, a start when it states no end, finished otherwise. A VJOURNAL, the Journal shape and the pairing of marks in time order are gone.
- **No timer** (src/time/track.rs, src/time/mod.rs): `task start` adds a start (`<task UID>-<start secs>-start`), `task stop` the finished entry beside it (`<task UID>-<start secs>`) and edits nothing; a start runs until a finished entry of its task and instant exists. A stop on pimdir is a second queued add, needing no sync to have applied the start, which is what made the old design take the owner role. `task start` and `task stop` remove a closed start once it and its finished entry are both live items in one calendar, a failed removal a warning.
- **One place** (src/time/place.rs, src/config.rs, src/account/context.rs): the calendar `time.collection` names, of `time.account`'s account when set. `time.strategy`, `time.directory`, the vdir directory and the pimdir store's local time collection written as its owner are gone, and so is `migrate` (src/time/migrate.rs) with nothing left to move. `task start` and an `import` holding time on an account naming no calendar fail coded `time-collection-missing` (src/error.rs).
- **Import** (src/import.rs): a 1.x span becomes one finished entry under the `UID` a stop mints, an unclosed one a start; the calendar is resolved before any task is written.
- **Docs**: config.sample.toml, README, CHANGELOG (the strategies and `migrate` netted out of [Unreleased]), the src/main.rs header; the pimdir open failure no longer mentions time entries on the device.

Tests, run red against the step 2 binary first (009715b, black box, in the scratchpad): a VJOURNAL `start` related to a task counted 2,731,278 seconds of `worktime` there and counts 0 here (`a_journal_counts_nothing`); a configuration naming `time.strategy` loaded there and fails here (`a_time_strategy_or_directory_is_unknown`); `task start` with no `time.collection` wrote a running entry on the device there and fails coded here (`tracking_time_needs_a_time_collection`). New with the model: `a_start_and_a_stop_append_two_entries`, `a_stop_run_again_writes_nothing_twice`, `a_start_from_another_machine_runs_here`, `worktime_counts_a_running_start_up_to_now`, `a_start_and_a_stop_on_pimdir_need_no_sync` (four queued adds, the local time collection empty), `a_closed_start_is_swept_once_both_are_synced`, `a_finished_entry_closes_the_start_of_its_instant`, `an_import_of_time_with_nowhere_to_go_writes_nothing`; tests/caldav.rs's two strategy round trips become `time_entries_round_trip`, the sweep included. The migration and local-place tests went with their code.

Verified: `cargo fmt`, `cargo test --all-features` (154 unit tests), tests/caldav.rs against a local Radicale (8 of 8), clippy `-D warnings` with the default features, `--all-features` and each backend alone.

Capabilities moved: time (rewritten: entries live in the backends, starts and stops are appended; Time strategies and Time migration removed), commands (One component kind, The command tree, pimdir failures are coded), import (The time entries of an import), config (Configuration), gtd (The views span every account, The command families).
