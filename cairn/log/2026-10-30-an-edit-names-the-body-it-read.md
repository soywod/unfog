---
cairn: log
change: an-edit-names-the-body-it-read
landed: 2026-10-30
---

# An edit names the body it read

Wave 3a of the pimdir stable-release plan: unfog on io-pimdir's the-store-follows-storage-draft-05 and the-store-version-contract (its cairn), still the local checkout through the path `[patch.crates-io]`; Cargo.lock did not move.

- **Guarded edits** (spec/backends.md, added "A pimdir edit names the body it read"): `check_version` answers the version its `If-Match` matched, and `update_item` states it as `PimdirAction::Update { if_match }` (`None` without an `If-Match`), so the owner parks an update whose body a sync replaced before the drain instead of overwriting it; the parked `update` shows in `pimdir status` and `gtd review` with the owner's reason naming both bodies. Test `an_edit_of_a_body_a_sync_replaced_is_parked`, failing on the old code (the drained item held "SUMMARY:Mine Focus", the edit, over the sync's "SUMMARY:Theirs Focus").
- **One staging call** (spec/backends.md, modified "pimdir writes hold the staging lock"): `stage` (src/pimdir/backend.rs) goes through `PimdirProducer::enqueue_with_body`, which gates and refuses a held `UID` on the bytes in hand before the body reaches objects/. The call does not answer the gate's partial supports, so `stage` runs `check` again once the write is staged, to warn only. `enqueue` keeps the bodiless `remove`; its `enqueue_add` branch and the `PimdirObject` import are gone. Test `a_refused_create_leaves_no_body`, failing on the old code (objects/ gained the refused body's blob).
- **New store failures**: `Foreign` (`store-foreign`), `Queued` (`collection-queued`) and `Role` (`collection-role`) reach `--json` through `PimdirError::code()`; unfog matches `PimdirError` nowhere exhaustively, and never makes the owner calls raising `Queued` or `Role`. `open_error` (src/pimdir/client.rs) no longer tells a `store-foreign` failure that deleting the database loses unfog's queued writes and time entries (spec/commands.md, modified "pimdir failures are coded"). Test `a_foreign_database_is_not_said_to_hold_queued_writes`, failing on the old code.

Capabilities moved: backends (ADDED A pimdir edit names the body it read, MODIFIED pimdir writes hold the staging lock), commands (MODIFIED pimdir failures are coded).
