---
cairn: change
id: a-queued-write-reads-as-queued
status: landed
created: 2026-10-30
---

# A queued write reads as queued

Phase A of the pimdir stable-release plan (2026-10-30), unfog's queued-creation and wording items.

## Why

- **A placeholder id.** On pimdir a queued create listed under `q<action id>` (cairn/spec/gtd.md:63), a token from another id space in the field every command reads back, while the create itself returned the link id. The Pimalaya frontends settled this in himalaya/cairn/log/2026-08-27-pimdir-queue-visibility.md: a queued creation has no id until the owner applies it, the create returns the link id it staged, and `null` is the id where a listing shows one.
- **A queued write reads as done.** `task create`, `task update`, `task done`, `task delete`, `gtd capture` and `gtd clarify` said "successfully created" (or updated, deleted) on pimdir, where the write is only queued for the next sync and may still be refused there.

## What

- A pimdir queued create still lists at once, so a capture shows, with `id: null` and `queued: true`; the tables mark its summary `(queued)`. `task read` shows it; every verb editing it (`update`, `done`, `undone`, `delete`, `clarify`) is refused until a sync applied it, naming the sync. The `q<id>` handle and the `pending-add` error code are removed.
- Every other task carries `queued: false`, the truth on a backend whose writes land as they are made.
- The outputs of `task create`, `task update`, `task done`, `task undone`, `task delete`, `gtd capture` and `gtd clarify` carry `queued`, true on pimdir, and say "queued for the next sync" there instead of "created", "updated" or "deleted".
- The spec references in the pimdir sources cite STORAGE.md and SYNC.md sections, never the retired "pimdir SPEC n".

## Out

- An error code for the refusal of an edit of a queued create: the plan removes `pending-add`; the coded errors come with `PimdirError::code()` (pimdir-errors-say-what-to-do).
