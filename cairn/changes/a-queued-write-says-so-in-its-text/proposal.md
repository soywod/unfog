---
cairn: change
id: a-queued-write-says-so-in-its-text
status: landed
created: 2026-10-30
---

# A queued write says so in its text

A correction to a-queued-write-reads-as-queued (landed 2026-10-30), which added a `queued` field to the JSON of the write confirmations.

## Why

The shared outputs carry a field only when every backend has it (the Pimalaya shared-API rule): a queue is the pimdir backend's alone, and a `queued` field false on every other backend says nothing about them. cardamum and calendula keep the same fact in their text alone (`#[serde(skip)]`). A listing is the exception the stable-release plan decided: a queued create lists with a `null` id, so the marker telling it apart stays there.

## What

- The JSON of `task create`, `task update`, `task done`, `task undone`, `task delete`, `gtd capture`, `gtd clarify` and `time migrate` carries no `queued` field again; the text still says the write is queued for the next sync, and `time migrate` how many entries wait for it.
- Task listings, the views and `task read` keep `queued` beside the `null` id of a queued create.
