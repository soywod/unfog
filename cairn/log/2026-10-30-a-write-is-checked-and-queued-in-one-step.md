---
cairn: log
change: a-write-is-checked-and-queued-in-one-step
landed: 2026-10-30
---

# A write is checked and queued in one step

unfog builds against io-pimdir's what-the-app-ports-found, a-query-only-index and store-audit-2026-10-30 (2026-10-30, the local checkout still path-pinned; Cargo.lock unchanged).

- `stage` in src/pimdir/backend.rs queues through `PimdirProducer::enqueue_with_body_checked`, logs each partial support of the answered `PimdirEnqueued::partial` and answers them; the `check` it ran again after the write is gone, so the gate runs once. `enqueue`, carrying no body, keeps `check` then `enqueue`.
- A reader now refuses a `user_version` 0 database declaring tables as `store-foreign` (it said `store-uncreated`); `open_error` already says nothing about deleting one, and its test now opens such a database instead of handing it a constructed error.
- Nothing else of wave 3c reaches unfog: no `PimdirBlobs::reader`, no drain report read, no search, no retention purge. The local time collection is written as the owner (`put_item`, `delete_unbound`), never queued, so the drain's new handling of actions on items no source binds changes nothing unfog documents.

Tests: `a_partial_support_the_body_asks_for_is_reported` creates a task naming an `ORGANIZER` and an `ATTENDEE` where `caldav` supports `calendar.scheduling` in part and asserts that partial support is answered; with the gate run before the write (the check-then-enqueue order) it failed (`left: []`), and the post-write re-check unfog had used passed it, so no partial support was lost before, only gated twice. `a_foreign_database_is_not_said_to_hold_queued_writes` sets a real store's `user_version` to 0 and expects `store-foreign` with no word of deleting it. 182 tests pass with every feature and with the default ones, 107 with pimdir alone; clippy is clean with every feature, the default ones, and each backend alone with `rustls-ring`.

Capabilities moved: **backends** (pimdir writes hold the staging lock, modified).
