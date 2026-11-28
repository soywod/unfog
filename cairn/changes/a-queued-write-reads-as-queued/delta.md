---
cairn: delta
change: a-queued-write-reads-as-queued
---

## ADDED Requirements

### Requirement: A queued write says so

Every task listed SHALL carry `queued`: true for a pimdir create a sync has not applied yet, false otherwise. The outputs of `task create`, `task update`, `task done`, `task undone`, `task delete`, `gtd capture` and `gtd clarify` SHALL carry `queued`, true when the write is staged in a pimdir store's queue rather than made, and SHALL then say it is queued for the next sync rather than created, updated or deleted. A create SHALL return the link id it staged (pimdir STORAGE Annex A.3), never a placeholder.

#### Scenario: A capture on pimdir
- GIVEN an account on the pimdir backend
- WHEN `unfog gtd capture --json Call Bob` runs
- THEN the output carries `queued: true`, and the text output says the task is queued for the next sync

## MODIFIED Requirements

### Requirement: The views on each backend

On CalDAV and vdir a view SHALL list each tasklist's VTODOs and apply its predicate. On pimdir it SHALL apply the predicate to the store's task summaries (`task_summary.status` and `categories`, the columns the guide's queries read, a column the store lacks read as empty), reading a body only for a task it keeps, deciding from the body a task a pending `update` repoints, and listing each pending `add` of a VTODO, so a staged capture or clarification shows at once. A pending add SHALL list with a `null` id and `queued: true`, its summary marked `(queued)` in a table; it SHALL be found by a prefix of its `UID` and read by `task read`, and every verb editing it SHALL be refused, naming the sync, until a sync applied it. An item a pending `add` supersedes (a staged move) SHALL NOT be listed where it was, so a moved task shows once, where it goes. The pimdir backend SHALL NOT offer as a tasklist a collection whose `x-vtodo` capability is `none`.

#### Scenario: A staged clarification on pimdir
- GIVEN a pimdir store holding a task carrying `inbox`
- WHEN `unfog gtd clarify <TASK> --next` stages its update, and no sync ran
- THEN `unfog gtd inbox` no longer lists it and `unfog gtd next` does

#### Scenario: A staged capture on pimdir
- GIVEN a pimdir store
- WHEN `unfog gtd capture Call Bob` stages its add, and no sync ran
- THEN `unfog gtd inbox` lists it with a `null` id and `queued: true`, and `unfog gtd clarify <UID> --next` is refused until a sync ran

### Requirement: The output contract

Every command SHALL write its data and its errors to stdout, logs and prompts to stderr, the exit code being the only success signal. `--json` SHALL switch every command to JSON with camelCase keys. A command returning data SHALL hand the printer a named `*Output` type, every one registered in the json-schema registry with an object root. An error SHALL carry a code from unfog's own `ErrorCode` enum under `--json`, `precondition-failed` when an `If-Match` no longer holds, `body-pending` when a pimdir item is listed but not downloaded yet. The composer SHALL NOT be spawned under `--json`.
