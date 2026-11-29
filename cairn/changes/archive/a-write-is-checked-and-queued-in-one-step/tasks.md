---
cairn: tasks
change: a-write-is-checked-and-queued-in-one-step
---

# Tasks

- [x] Test: a scheduled task created where `caldav` supports `calendar.scheduling` in part reports that partial support; fails on the check-then-enqueue order
- [x] `stage` through `PimdirProducer::enqueue_with_body_checked`, the post-write `check` dropped (src/pimdir/backend.rs)
- [x] `a_foreign_database_is_not_said_to_hold_queued_writes` opens a store at `user_version` 0
- [x] Fold the delta into [backends](../../spec/backends.md)
- [x] fmt, clippy, tests (every feature, default, each backend alone); Cargo.lock unchanged
- [x] Log; land
