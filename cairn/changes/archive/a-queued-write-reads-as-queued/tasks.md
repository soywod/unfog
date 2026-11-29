---
cairn: tasks
change: a-queued-write-reads-as-queued
---

# Tasks

- [x] Tests first, failing on the old code: a queued capture lists with `id: null` and `queued: true`, and its edit is refused naming the sync; a pimdir create's output says queued
- [x] `TaskItem.id` and `Task.id` become `Option<String>`, `None` for a queued create; `Task.queued`
- [x] pimdir: `pending()` lists with no id, the `q<id>` handle and `PENDING_PREFIX` gone, `ErrorCode::PendingAdd` gone
- [x] Scope: a queued task is found by its `UID` prefix, read by `task read`, refused by every edit
- [x] Time places: a queued time entry is never updated or removed
- [x] Tables mark a queued task's summary `(queued)`
- [x] Write outputs carry `queued` and say "queued for the next sync" on pimdir
- [x] "pimdir SPEC n" citations moved to STORAGE sections (src/pimdir/, src/config.rs); none cited SYNC
- [x] fmt, clippy, tests
- [x] Spec folded (spec/gtd.md, spec/commands.md), log entry, `status: landed`
