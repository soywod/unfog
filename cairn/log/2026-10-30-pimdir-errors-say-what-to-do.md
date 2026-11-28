---
cairn: log
change: pimdir-errors-say-what-to-do
landed: 2026-10-30
---

# pimdir errors say what to do

Phase A of the pimdir stable-release plan, on the io-pimdir API of 2026-10-30 (the-producer-stages-its-own-body, errors-carry-a-stable-code in its cairn), pinned to the local checkout by a path `[patch.crates-io]` until it is pushed.

- `ErrorCode::Pimdir(&'static str)`, serialised untagged, carries `PimdirError::code()`; `error::pimdir` turns a `PimdirError` into a `CodedError` keeping the store's message. Every reader, producer and owner call of the pimdir backend and of the time place maps through it, so `--json` prints `store-newer`, `store-stale`, `store-uncreated`, `item-duplicate`, `unsupported` and the rest. The schema lists the three own codes and a string for the store's.
- No message relays "delete the store": io-pimdir's texts now say to upgrade unfog or to run or upgrade the sync engine, and `open_error` (src/pimdir/client.rs) adds to the open failure of a store that exists that deleting it loses the writes queued for its next sync and the time entries kept on the device.
- Bodies are staged through `PimdirProducer::stage_body`; every `add` naming its link id goes through `PimdirProducer::enqueue_add`, which refuses a `UID` the calendar holds live or queued (`item-duplicate`) before anything is staged: a create, a capture, a stop or a migration into a calendar holding that `UID`. `import` counts such a task as already there, one held unread escaping the `UID`s it reads from bodies.
- The refusal to edit a create queued for the next sync carries `item-queued` (`TaskItem::handle`, `RawItem::handle`), replacing the `pending-add` code a-queued-write-reads-as-queued removed.
- Tests: `a_create_of_a_held_uid_is_refused_before_it_is_staged` failed on the old code (`unwrap_err()` on `Ok("task@example.org")`); `an_import_skips_a_task_the_store_holds_unread` failed before the import change (the run aborted on "Pimdir create refused: collection tasks already holds ..."); `a_store_failing_to_open_carries_its_code`, `a_stop_onto_a_held_uid_is_refused`, `a_migration_onto_a_held_uid_is_refused`. The parked-write tests now stage the duplicate past the check (`testing::stage_unchecked`) or land the item by a sync write after the add was staged (`testing::unread`), the only ways left to park one.

Capabilities moved: commands (MODIFIED The output contract, ADDED pimdir failures are coded), gtd (MODIFIED The views on each backend), backends (MODIFIED pimdir writes hold the staging lock, its parked-write scenario), time (scenarios of One running entry and Time migration).
