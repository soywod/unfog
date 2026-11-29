---
cairn: change
id: a-move-across-accounts-never-loses-the-task
status: landed
created: 2026-10-30
---

# A move across accounts never loses the task

Phase A of the pimdir stable-release plan (2026-10-30), unfog's cross-account move.

## Why

`gtd clarify --to-account` between two unfog accounts created the task in the target, then removed it from the source at once (src/gtd/clarify.rs:515-535 at 1ff2654). On pimdir a create is only queued: the remove could reach the source's server even when the target later refused or parked the add, and the task was gone (report-unfog.md blocker 2), against spec/gtd.md's "removed only once the create was accepted". Two accounts over one neverest store (`pimdir.account`) are a supported shape.

## What

The target decides:

- **Same pimdir store** (both accounts on the pimdir backend, one store root): one `add` into the target carrying `supersedes` the source (pimdir STORAGE §15), as a move within one account already is, so the source's tombstone is pushed only once the add was.
- **A target whose writes land as they are made** (CalDAV, vdir): create there, then remove the source once the create was accepted, as now.
- **Any other move into a pimdir target** (from CalDAV, vdir or another store): refused before anything is written, naming why: the create would only be queued and the source removed before it is known to land.
