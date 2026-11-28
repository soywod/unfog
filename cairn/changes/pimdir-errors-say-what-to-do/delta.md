---
cairn: delta
change: pimdir-errors-say-what-to-do
---

## ADDED Requirements

### Requirement: pimdir failures are coded

A failure io-pimdir reports SHALL carry under `--json` the code io-pimdir gives it (`PimdirError::code()`: `store-newer`, `store-older`, `store-stale`, `store-not-current`, `store-uncreated`, `store-busy`, `item-duplicate`, `unsupported` and the others it documents), its message the store's own. No message SHALL advise deleting a store: a store newer than unfog says to upgrade unfog, one older or stale to run or upgrade its sync engine. A failure to open a store that exists SHALL say that deleting it loses the writes queued for its next sync and the time entries kept on the device. A create whose `UID` a pimdir calendar holds, as a live item or a pending create, SHALL be refused with `item-duplicate` before it is staged, and `import` SHALL count such a task as already there.

#### Scenario: A create of a held UID
- GIVEN a pimdir calendar holding a task, its body downloaded or not
- WHEN `unfog task create --json` stages a task carrying that task's `UID`
- THEN the command fails with the code `item-duplicate`, and the queue holds nothing new

## MODIFIED Requirements

### Requirement: The output contract

Every command SHALL write its data and its errors to stdout, logs and prompts to stderr, the exit code being the only success signal. `--json` SHALL switch every command to JSON with camelCase keys. A command returning data SHALL hand the printer a named `*Output` type, every one registered in the json-schema registry with an object root. An error SHALL carry a code from unfog's own `ErrorCode` enum under `--json`, `precondition-failed` when an `If-Match` no longer holds, `body-pending` when a pimdir item is listed but not downloaded yet, `item-queued` when a verb edits a pimdir create a sync has not applied yet, and for any other failure of a pimdir store the code io-pimdir gives it. The composer SHALL NOT be spawned under `--json`.

### Requirement: The views on each backend

On CalDAV and vdir a view SHALL list each tasklist's VTODOs and apply its predicate. On pimdir it SHALL apply the predicate to the store's task summaries (`task_summary.status` and `categories`, the columns the guide's queries read, a column the store lacks read as empty), reading a body only for a task it keeps, deciding from the body a task a pending `update` repoints, and listing each pending `add` of a VTODO, so a staged capture or clarification shows at once. A pending add SHALL list with a `null` id and `queued: true`, its summary marked `(queued)` in a table; it SHALL be found by a prefix of its `UID` and read by `task read`, and every verb editing it SHALL be refused with the code `item-queued`, naming the sync, until a sync applied it. An item a pending `add` supersedes (a staged move) SHALL NOT be listed where it was, so a moved task shows once, where it goes. The pimdir backend SHALL NOT offer as a tasklist a collection whose `x-vtodo` capability is `none`.

### Requirement: pimdir writes hold the staging lock

A pimdir write SHALL open the store as a producer before it writes the body, stage the body through that producer (`PimdirProducer::stage_body`, which hashes it under the store's algorithm) and enqueue the action naming it on the same producer, so the shared staging lock on objects.lock spans the body and its row (pimdir STORAGE §8) and no collector unlinks a body before its row pins it.

### Requirement: pimdir status shows parked writes

#### Scenario: A duplicate create is parked
- GIVEN a pimdir calendar holding a task, and a second add of the same `UID` staged into it by a producer that does not refuse it
- WHEN the store's sync drains the queue, then `unfog pimdir status` runs
- THEN the calendar's row counts one parked write, and the list names the `add` and why it was parked

### Requirement: One running entry

#### Scenario: A parked stop keeps the entry running
- GIVEN an account on the pimdir backend under `event`, an entry running for task A
- WHEN `unfog task stop` stages the add, then a sync lands a meeting under that entry's `UID` in its `time.collection` and parks the add as a duplicate
- THEN A's entry still runs

#### Scenario: A stop onto a held UID
- GIVEN an account on the pimdir backend under `event`, its `time.collection` holding a meeting under the `UID` of the entry running for task A
- WHEN `unfog task stop` runs
- THEN it fails with the code `item-duplicate`, nothing staged, and A's entry still runs

### Requirement: Time migration

#### Scenario: A parked migration keeps the entry
- GIVEN an account on the pimdir backend with an entry in its local time collection
- WHEN `unfog migrate --to event` stages the add, then a sync lands a meeting under that entry's `UID` in its `time.collection` and parks the add as a duplicate
- THEN the entry is still in the local time collection and `unfog worktime` counts it

#### Scenario: A migration onto a held UID
- GIVEN an account on the pimdir backend with an entry in its local time collection, and its `time.collection` holding a meeting under that entry's `UID`
- WHEN `unfog migrate --to event` runs
- THEN it fails with the code `item-duplicate`, nothing staged, and the entry is still in the local time collection
