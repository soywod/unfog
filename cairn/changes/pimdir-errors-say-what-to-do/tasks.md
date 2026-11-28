---
cairn: tasks
change: pimdir-errors-say-what-to-do
---

# Tasks

The parked-actions box moved to a-parked-write-shows (landed 2026-10-30).

- [x] io-pimdir pinned to the local checkout of 2026-10-30 (path `[patch.crates-io]`, NOTE above it), Cargo.lock changing the io-pimdir entry alone
- [x] `ErrorCode::Pimdir` carries `PimdirError::code()` (`error::pimdir`); store open, stage and read failures carry it under `--json`
- [x] no "delete the store" advice in any message; `Version` says to upgrade unfog (io-pimdir's text); the open failure of a store that exists names what deleting it would lose (local time entries, staged writes)
- [x] duplicate creates refused before staging (live link id or pending create) through `enqueue_add`, test failing first; `import` counts such a task as held
- [x] bodies staged through `PimdirProducer::stage_body`, replacing the hand-written producer-first staging of a-body-is-staged-under-the-lock
- [x] the refusal to edit a queued create carries `item-queued`
- [x] fmt, clippy, tests
- [x] Spec folded (spec/commands.md output contract and coded failures, spec/gtd.md views), CHANGELOG, log entry, `status: landed`
