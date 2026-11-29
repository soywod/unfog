---
cairn: delta
change: an-edit-names-the-body-it-read
---

## ADDED Requirements

### Requirement: A pimdir edit names the body it read

A pimdir update gated on the version read (`If-Match`) SHALL state that version as the body it replaces (`PimdirAction::Update { if_match }`, pimdir STORAGE §15.3), so the store's owner parks it, listed by `pimdir status` and `gtd review`, when a sync replaced that body before the queue drained, rather than overwrite a change the edit never saw. An update given no version SHALL state none and apply over whatever the item holds.

#### Scenario: A sync changes the task an edit was staged against
- GIVEN a pimdir task a sync landed, and `unfog task done <TASK>` staging its update against the body it read
- WHEN a sync lands a change of that task, then drains the queue
- THEN the task keeps the sync's change, and `unfog pimdir status` lists the parked `update` with why

## MODIFIED Requirements

### Requirement: pimdir writes hold the staging lock

A pimdir write carrying a body SHALL hand the body and the action naming it to one producer call (`PimdirProducer::enqueue_with_body`), which runs the capability gate and, for an `add`, the duplicate check on the bytes in hand, then writes the body and enqueues the action under that producer's shared staging lock on objects.lock (pimdir STORAGE §8): no collector unlinks a body before its row pins it, and a refused write leaves no body in objects/.

#### Scenario: A collector runs while a capture is staged
- GIVEN a pimdir store whose collector holds objects.lock
- WHEN `unfog gtd capture Call Bob` stages its add
- THEN no body is written until the collector lets go, and the add then lands with its body

#### Scenario: A refused create leaves nothing behind
- GIVEN a pimdir calendar holding a task
- WHEN `unfog task create` stages another body carrying that task's `UID`
- THEN the command fails with `item-duplicate`, and objects/ holds what it held before

### Requirement: pimdir failures are coded

A failure io-pimdir reports SHALL carry under `--json` the code io-pimdir gives it (`PimdirError::code()`: `store-newer`, `store-older`, `store-stale`, `store-not-current`, `store-uncreated`, `store-foreign`, `store-busy`, `item-duplicate`, `unsupported` and the others it documents), its message the store's own. No message SHALL advise deleting a store: a store newer than unfog says to upgrade unfog, one older or stale to run or upgrade its sync engine. A failure to open a store that exists SHALL say that deleting it loses the writes queued for its next sync and the time entries kept on the device, unless its database is another program's (`store-foreign`), which holds neither. A create whose `UID` a pimdir calendar holds, as a live item or a pending create, SHALL be refused with `item-duplicate` before it is staged, and `import` SHALL count such a task as already there.

#### Scenario: A create of a held UID
- GIVEN a pimdir calendar holding a task, its body downloaded or not
- WHEN `unfog task create --json` stages a task carrying that task's `UID`
- THEN the command fails with the code `item-duplicate`, and the queue holds nothing new
