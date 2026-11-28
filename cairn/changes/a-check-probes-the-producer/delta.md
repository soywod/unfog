---
cairn: change
change: a-check-probes-the-producer
---

# Delta

## ADDED Requirements

### Requirement: account check takes both pimdir roles

`account check` on pimdir SHALL open the store as a reader, then open a producer and probe it (`PimdirProducer::probe`), which takes and releases the staging lock without waiting and the database's write lock, writing nothing into the store. A store a write cannot reach fails the check rather than the first write, with io-pimdir's code: a collector holding the staging lock fails it at once with `store-busy`, and the check leaves nothing in objects/.

## MODIFIED Requirements

### Requirement: pimdir failures are coded

A failure io-pimdir reports SHALL carry under `--json` the code io-pimdir gives it (`PimdirError::code()`: `store-newer`, `store-stale`, `store-not-current`, `store-uncreated`, `store-foreign`, `store-busy`, `item-duplicate`, `unsupported` and the others it documents), its message the store's own. A store older than unfog SHALL be read and queued into as it stands; the owner write of the local time collection refuses a store its sync engine has not brought to the current schema with `store-not-current`. No message SHALL advise deleting a store: a store newer than unfog says to upgrade unfog, one not current or stale to run or upgrade its sync engine. A failure to open a store that exists SHALL say that deleting it loses the writes queued for its next sync and the time entries kept on the device, unless its database is another program's (`store-foreign`), which holds neither. A create whose `UID` a pimdir calendar holds, as a live item or a pending create, SHALL be refused with `item-duplicate` before it is staged, and `import` SHALL count such a task as already there.

## REMOVED Requirements
