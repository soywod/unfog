---
cairn: change
id: a-write-is-checked-and-queued-in-one-step
status: landed
created: 2026-10-30
---

# A write is checked and queued in one step

Wave 3c of the pimdir stable-release plan (2026-10-30), unfog's part: the port to io-pimdir's what-the-app-ports-found, a-query-only-index and store-audit-2026-10-30 (its cairn), still the local checkout through the path `[patch.crates-io]`.

## Why

- **The gate runs twice on a body write.** `stage` (src/pimdir/backend.rs) queues through `PimdirProducer::enqueue_with_body`, which answers no partial support, then runs `check` again on the staged action to warn about them. Run before the write, that check reads no body and loses every body-dependent partial support, `calendar.scheduling` for a task naming an `ORGANIZER` and an `ATTENDEE` among them. io-pimdir's `enqueue_with_body_checked` answers them as `PimdirEnqueued::partial`, read with the body in hand in the enqueue transaction.
- **A reader now refuses a `user_version` 0 database declaring tables as `store-foreign`**, where it said `store-uncreated`. unfog's `open_error` already says nothing about deleting such a database, but its test hands it a constructed `PimdirError::Foreign` rather than the error a real open raises.
- Nothing else of wave 3c reaches unfog: no `PimdirBlobs::reader`, no drain report read, no search, no retention purge. The drain now applies or parks an action on an item no source binds instead of skipping it; unfog writes its local time collection as the owner (`put_item`, `delete_unbound`), never through the queue, and no unfog doc says such an action is skipped.

## What

- `stage` goes through `enqueue_with_body_checked`, logs each partial support and answers them; the post-write `check` is gone. `enqueue`, carrying no body, keeps `check` then `enqueue`.
- Test: a task naming an `ORGANIZER` and an `ATTENDEE`, created where `caldav` supports `calendar.scheduling` in part, reports that partial support; fails on the check-then-enqueue order.
- `a_foreign_database_is_not_said_to_hold_queued_writes` opens a real store whose `user_version` is set to 0.
- backends.md: the staging requirement names `enqueue_with_body_checked` and says the partial supports are logged.
