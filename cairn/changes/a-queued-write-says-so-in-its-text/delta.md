---
cairn: delta
change: a-queued-write-says-so-in-its-text
---

## MODIFIED Requirements

### Requirement: A queued write says so

Every task listed (a listing, a view, `task read`) SHALL carry `queued`: true for a pimdir create a sync has not applied yet, its id then `null`, false otherwise. When a write is staged in a pimdir store's queue rather than made, the text output of `task create`, `task update`, `task done`, `task undone`, `task delete`, `gtd capture` and `gtd clarify` SHALL say it is queued for the next sync rather than created, updated or deleted; their JSON output SHALL carry no `queued` field, its shape the same on every backend. A create SHALL return the link id it staged (pimdir STORAGE Annex A.3), never a placeholder.

#### Scenario: A capture on pimdir
- GIVEN an account on the pimdir backend
- WHEN `unfog gtd capture Call Bob` runs
- THEN the text output says the task is queued for the next sync, the JSON output carries `id`, `uid`, `tasklist` and `summary` alone, and `unfog gtd inbox --json` lists the task with a `null` id and `queued: true`

### Requirement: Time migration

Into a calendar of a pimdir store a copy is only a queued add, which its sync may still park or refuse, so the source SHALL NOT be removed on the strength of it. An event of that same store (its local time collection, or a calendar of an account over the same root) moving as an event SHALL be staged as one `add` superseding it (pimdir STORAGE §15.3), staged by the target's account. Every other entry bound there (a journal pair, a conversion between the shapes, an entry outside that store) SHALL make the whole migration fail before anything is written, naming the entries and why. An entry the target holds only as a queued create SHALL be left where it is until a sync applied that create. The output SHALL count as `moved` the entries written and removed, and its text SHALL say how many entries are staged or left waiting for a sync, a count its JSON output does not carry.
