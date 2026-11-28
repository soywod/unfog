---
cairn: tasks
change: a-queued-write-says-so-in-its-text
---

# Tasks

- [x] `queued` marked `#[serde(skip)]` on `TaskCreatedOutput`, `TaskUpdatedOutput`, `TaskDoneOutput`, `TaskDeleteOutput`, `CaptureOutput`, `ClarifiedTask` and `TimeMigrateOutput`, their `JSON output:` docs back to the shared shape
- [x] Tests assert the JSON carries no `queued` and the text says queued (the test printer keeps the text it prints)
- [x] Spec folded (spec/commands.md, spec/time.md), log entry, `status: landed`
