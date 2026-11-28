---
cairn: tasks
change: a-body-is-staged-under-the-lock
---

# Tasks

- [x] io-pimdir pinned at 4c3353e (Cargo.toml `[patch.crates-io]`), Cargo.lock moved on its `source` line only
- [x] Regression test in src/pimdir/backend.rs: a collector holding objects.lock sees no body written by a staged create; run against the old order first, failing
- [x] Producer first: `add` and `update_item` stage the body through `producer.blobs()` and enqueue on the same producer
- [x] Doc comments of src/pimdir/client.rs and src/pimdir/backend.rs say what the code does
- [x] tests/live.sh: the `posteo` target removed, the lent-calendar mode described without a provider name
- [x] provider-tests-posteo-google abandoned, its Google part in provider-tests-google
- [x] fmt, clippy (`--all-features --all-targets -D warnings`), `cargo test --all-features`
- [x] Spec folded (spec/backends.md), log entry, `status: landed`
