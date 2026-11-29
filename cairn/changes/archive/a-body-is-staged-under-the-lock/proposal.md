---
cairn: change
id: a-body-is-staged-under-the-lock
status: landed
created: 2026-10-30
---

# A body is staged under the lock

Phase A0 of the pimdir stable-release plan (2026-10-30), unfog's part: what needs nothing from the coming io-pimdir API.

## Why

- **A captured task can vanish (reproduced, report-unfog.md blocker 1).** `add` and `update_item` wrote the body through the reader's blobs, then `enqueue` opened the producer, which takes the shared staging lock on objects.lock (src/pimdir/backend.rs:396-397, :426-427, :701-729 at 1ff2654). A collector running between the two (neverest collects after a retention purge) unlinked the blob, the drain applied the add anyway, and the task left every view. pimdir STORAGE §8 says a producer MUST hold the staging lock across the blob write and the enqueue that pins it. cardamum (src/pimdir/backend.rs:416-447) already opens the producer first.
- **One io-pimdir revision across the apps.** unfog pinned 8907303; himalaya, cardamum, calendula and neverest move to 4c3353e with it (8907303..4c3353e changes docs and deny.toml only).
- **Posteo traces.** Posteo is never used in live tests, yet tests/live.sh offered a `posteo` target reading `pass show posteo/email`.

## What

- io-pimdir pinned at 4c3353e in `[patch.crates-io]`, only its `source` line moved in Cargo.lock.
- Every pimdir write opens its producer first, writes the body through `producer.blobs()` and enqueues on that same handle, so the staging lock spans the body and its row.
- A regression test: while a collector holds objects.lock, a staged create writes no body.
- The `posteo` target leaves tests/live.sh; provider-tests-posteo-google is abandoned and its Google part continues in provider-tests-google.

## Out

- `PimdirProducer::stage_body` (hashing and writing under the lock in one call) is io-pimdir's coming API; unfog moves to it in pimdir-errors-say-what-to-do once it lands.
