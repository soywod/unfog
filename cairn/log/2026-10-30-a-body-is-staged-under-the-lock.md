---
cairn: log
change: a-body-is-staged-under-the-lock
landed: 2026-10-30
---

# A body is staged under the lock

Phase A0 of the pimdir stable-release plan, unfog's part.

- **Staging order** (spec/backends.md, added "pimdir writes hold the staging lock"): `add`, `update_item` and `delete_item` open their producer first; a body is hashed by that producer, written through `producer.blobs()` and enqueued on the same handle (src/pimdir/backend.rs `stage` and `enqueue`), as cardamum does. Before, the body went through the reader's blobs before the producer took the shared staging lock, and a collector in between unlinked it: the reproduced lost capture of report-unfog.md. Regression test `a_collector_holding_the_staging_lock_sees_no_body_written`, failing on the old order ("the body was written outside the staging lock").
- **io-pimdir** pinned at 4c3353e, the revision every app now builds; only its `source` line moved in Cargo.lock (a `cargo update -p io-pimdir` flips windows-sys).
- **Posteo**: the `posteo` target left tests/live.sh, the personal address left the wizard's unit test, provider-tests-posteo-google was abandoned and its Google part continues in provider-tests-google.

Capabilities moved: backends (added pimdir writes hold the staging lock).
