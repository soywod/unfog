---
cairn: log
change: a-queued-write-reads-as-queued
landed: 2026-10-30
---

# A queued write reads as queued

Phase A of the pimdir stable-release plan: unfog's queued creations follow himalaya's pattern (himalaya/cairn/log/2026-08-27-pimdir-queue-visibility.md), no placeholder id.

- `TaskItem.id` and `Task.id` are `Option<String>`, `None` for a pimdir create queued for the next sync; `Task.queued` marks it, and the tables print its summary followed by `(queued)`. The `q<action id>` handle and the `pending-add` error code are gone.
- A queued task is found by its `UID` prefix and read by `task read` (from the tasklist's listing); `TaskItem::handle` refuses every write to it, naming the sync, and so does `RawItem::handle` for a queued time entry. The refusal carries no code until the pimdir codes land (pimdir-errors-say-what-to-do).
- `task create`, `task update`, `task done`, `task undone`, `task delete`, `gtd capture` and `gtd clarify` carry `queued` and say "queued for the next sync" on pimdir.
- The pimdir sources cite STORAGE.md sections, no longer "pimdir SPEC n".

Tests: `a_staged_capture_shows_at_once_and_waits_to_be_edited` rewritten for the new contract, failing on the old code (the capture's `queued` was null); `a_staged_clarification_moves_the_task_between_views_at_once` checks the clarify output's `queued`.

Capabilities moved: gtd (MODIFIED The views on each backend), commands (MODIFIED The output contract, added A queued write says so).
