---
cairn: tasks
change: a-move-across-accounts-never-loses-the-task
---

# Tasks

- [x] Tests first, failing on the old code: a move between two accounts of one pimdir store stages one superseding add and no remove; a move from vdir into a pimdir account is refused and stages nothing
- [x] Test kept green: a move from pimdir to vdir creates there, then queues the remove
- [x] `TaskClient`: the store root and a superseding add staged from a source of another account
- [x] `clarify::apply`: same store, direct target, refused target
- [x] fmt, clippy, tests
- [x] Spec folded (spec/gtd.md Clarify), log entry, `status: landed`
