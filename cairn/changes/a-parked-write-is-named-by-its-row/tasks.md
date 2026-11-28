---
cairn: tasks
change: a-parked-write-is-named-by-its-row
---

# Tasks

- [x] Rename `ParkedAction::id` to `row` (src/shared/item.rs, src/pimdir/backend.rs, src/pimdir/status.rs), and the JSON shapes `pimdir status` and `gtd review` document.
- [x] Test: `the_review_names_a_parked_write` checks the parked row carries `row`.
- [x] Fix "the reader.s blobs" (src/pimdir/client.rs).
- [x] Fold the delta into [backends](../../spec/backends.md); log; land.
