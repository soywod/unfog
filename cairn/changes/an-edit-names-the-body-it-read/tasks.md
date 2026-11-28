---
cairn: tasks
change: an-edit-names-the-body-it-read
---

# Tasks

- [x] `update_item` states the body it read (`if_match: Some(hash)` from the matched `If-Match`, `None` without one); test `an_edit_of_a_body_a_sync_replaced_is_parked` failing first (the update applied over the sync's change)
- [x] `add` and `update_item` through `PimdirProducer::enqueue_with_body`, partial supports still logged; `enqueue` reduced to the bodiless `remove`; test `a_refused_create_leaves_no_body` failing first (an orphan blob in objects/)
- [x] `PimdirError::Foreign`, `Queued`, `Role`: no exhaustive match; `open_error` gives `store-foreign` no deletion warning, test `a_foreign_database_is_not_said_to_hold_queued_writes` failing first
- [x] Cargo.lock unchanged (path pin), builds `--locked`
- [x] fmt, clippy (`--all-features --all-targets -D warnings`), `cargo test --all-features`, `cargo test`
- [x] Spec folded (spec/backends.md, spec/commands.md), CHANGELOG, log entry, `status: landed`
