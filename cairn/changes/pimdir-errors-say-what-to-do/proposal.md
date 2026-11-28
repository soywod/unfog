---
cairn: change
id: pimdir-errors-say-what-to-do
status: landed
created: 2026-10-30
---

# pimdir errors say what to do

Phase A of the pimdir stable-release plan (2026-10-30), the unfog items that wait for io-pimdir's coming API (`PimdirProducer::stage_body`, `PimdirError::code()`, the duplicate-create refusal helper). The parked actions of `pimdir status` and `gtd review`, which needed nothing new, were split out and landed as a-parked-write-shows.

## Why

- **Advice that loses data.** A failure to open the store reached the user as plain text carrying io-pimdir's "delete the store and let it resync" (src/pimdir/client.rs, io-pimdir client.rs:1327). On pimdir the `local` time strategy keeps its entries in that store only, never synced (spec/time.md), and the queue holds the staged writes: deleting the store loses both. Under `--json` an uncoded error gives a caller nothing to switch on.
- **Duplicate creates.** An `add` whose link id the store already holds, as a live item (`seq_for_link`) or as a pending create, is staged and then parked by the owner, so the task silently never lands.
- **Two calls where one belongs.** The body is hashed and written by unfog then enqueued; io-pimdir's `stage_body` does both under the producer's lock.

## What

- Every io-pimdir failure carries `PimdirError::code()` under `--json`, through unfog's `ErrorCode`; no message advises deleting the store, and a store of a newer version says to upgrade unfog.
- A create or capture whose link id the store holds, live or pending, is refused before it is staged, through `PimdirProducer::enqueue_add`, with the code `item-duplicate`; `import` counts such a task as already there, since one held unread escapes the `UID`s it reads.
- unfog stages bodies through `PimdirProducer::stage_body`.
- The refusal to edit a create queued for the next sync (a-queued-write-reads-as-queued) carries the code `item-queued`.

## Depends on

io-pimdir's release preparation (its own cairn), which brings `stage_body`, `PimdirError::code()` and `enqueue_add`, from the local checkout of 2026-10-30 until it is pushed (the `[patch.crates-io]` pin is a path for now).
