---
cairn: log
change: a-parked-write-is-named-by-its-row
landed: 2026-10-30
---

# A parked write is named by its row

`ParkedAction::id` is now `row` (src/shared/item.rs), so a parked write in the JSON of `pimdir status` and `gtd review` reads `{row, tasklist, action, createdAt, error}`, naming its queue row as cardamum and calendula do. `tasklist` stays, being how every unfog output names a task's list, and so does `createdAt`. A typo in src/pimdir/client.rs is fixed.

Test: `the_review_names_a_parked_write` checks the parked row carries a numeric `row`.

Capabilities moved: **backends** (pimdir status shows parked writes, modified).
