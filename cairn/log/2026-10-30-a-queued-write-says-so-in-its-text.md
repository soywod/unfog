---
cairn: log
change: a-queued-write-says-so-in-its-text
landed: 2026-10-30
---

# A queued write says so in its text

Corrects a-queued-write-reads-as-queued (landed the same day): a shared output carries a field only when every backend has it, and a queue is the pimdir backend's alone.

- `queued` is `#[serde(skip)]` on the outputs of `task create`, `task update`, `task done`, `task undone`, `task delete`, `gtd capture`, `gtd clarify` and `time migrate`, as cardamum and calendula do: the text still says the write is queued for the next sync, the JSON is the shape every backend prints.
- Task listings, the views and `task read` keep `queued` beside the `null` id of a queued create, the exception the stable-release plan decided.
- Tests assert the JSON carries no `queued` and the text says queued; the test printer (`testing::Kept`) keeps the text it prints beside the JSON.

Capabilities moved: commands (MODIFIED A queued write says so), time (MODIFIED Time migration, its output).
