---
cairn: log
change: a-check-probes-the-producer
landed: 2026-10-30
---

# A check probes the producer

`check_pimdir` (src/account/check.rs) opens the reader, then a producer through `PimdirClient::producer`, and calls `PimdirProducer::probe` (io-pimdir a-producer-proves-it-can-write, 2026-10-30), its failure carrying io-pimdir's code. A store whose staging lock a collector holds now fails the check at once with `store-busy`, where the reader-only check passed and the first write met the lock; the probe writes nothing into the store.

ical-rs moves to 99b92736a6a076c72936fac29c9b85a5168e4c2f, the revision io-pimdir, himalaya and neverest build, from caa1422. That commit adds `recur::instant` and `tzdb::version`/`zone`/`zones`, and makes the `tzdb` feature depend on jiff-tzdb directly; Cargo.lock changes the ical-rs source line and gains that dependency line, jiff-tzdb being already locked through jiff. No unfog call changes.

`store-older` leaves the spec and the `ErrorCode::Pimdir` doc: io-pimdir raises `PimdirError::Version` only above its schema (`store-newer`), a reader and a producer read an older store as it stands, and `PimdirStore::open_current` (the time collection's owner write, src/time/place.rs) refuses one as `store-not-current`. unfog passes io-pimdir's code through, so no code of its own was dead.

Test: `a_held_staging_lock_fails_the_check_as_busy` holds objects.lock exclusively, as a collector does, and checks the check fails with `store-busy`, passes once the lock goes, and leaves objects/ empty. On the old check: `panicked at src/account/check.rs:239:48: called Result::unwrap_err() on an Ok value: ()`.

Capabilities moved: **backends** (account check takes both pimdir roles, added), **commands** (pimdir failures are coded, modified).
