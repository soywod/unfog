---
cairn: change
id: an-edit-names-the-body-it-read
status: landed
created: 2026-10-30
---

# An edit names the body it read

Wave 3a of the pimdir stable-release plan (2026-10-30), unfog's part: the port to io-pimdir's the-store-follows-storage-draft-05 and the-store-version-contract (its cairn), still the local checkout through the path `[patch.crates-io]`.

## Why

- **A stale edit overwrote a change it never saw.** `update_item` gated its staging on the version read (`If-Match`), but the `update` it enqueued named only the new body: a sync landing a change of the task between the staging and the drain was overwritten by the owner without a merge. pimdir STORAGE §15.3 now lets an update state the body it replaced (`PimdirAction::Update { if_match }`), which the owner parks on mismatch.
- **A refused create left its body behind.** `stage` wrote the body (`stage_body`) before `enqueue_add` refused a held `UID`, so every `item-duplicate` refusal left an unpinned blob in objects/ for the collector. `PimdirProducer::enqueue_with_body` gates and checks on the bytes in hand and writes the body only once the write is accepted.
- **New store failures.** `PimdirError::Foreign` (`store-foreign`), `Queued` (`collection-queued`) and `Role` (`collection-role`). The open failure of a store said deleting it would lose the queued writes and the local time entries, which a database another program wrote does not hold.

## What

- `update_item` states the version its `If-Match` matched as the update's `if_match`, `None` when it was given none; the parked update shows in `pimdir status` and `gtd review` as every parked write does.
- `add` and `update_item` stage through `enqueue_with_body`; the partial supports the gate passes with are still logged, by running the gate again once the write is staged (the call answers only the row id). `enqueue` keeps the bodiless `remove`, its `enqueue_add` branch gone.
- `open_error` gives a `store-foreign` failure no deletion warning.
- `Queued` and `Role` come from owner calls unfog never makes (`delete_collection`, `set_collection_role`); unfog matches `PimdirError` nowhere exhaustively, its JSON code being `PimdirError::code()`.
