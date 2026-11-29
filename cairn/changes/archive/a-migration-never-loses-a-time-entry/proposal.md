---
cairn: change
id: a-migration-never-loses-a-time-entry
status: landed
created: 2026-10-30
---

# A migration never loses a time entry

Phase A of the pimdir stable-release plan (2026-10-30): the time verbs get the rule a-move-across-accounts-never-loses-the-task gave `gtd clarify --to-account`.

## Why

`unfog migrate --to <STRATEGY>` copies each entry where the strategy writes, then removes it from where it was. Into a calendar of a pimdir store the copy is only a queued `add`, and spec/time.md said "the source copy is removed as soon as the add is staged" (src/time/migrate.rs `execute_at` at 1ff2654). When the store's owner then parks that add (a live item under the same key, a capability the calendar lost), the entry is gone from the source and never lands: a silent loss. `task stop` does the same to a running entry under the `event` or `journal` strategy on pimdir (src/time/mod.rs `stop`): the finished entry is queued, the running one removed from the local time collection at once.

A resumed migration had the same hole: an entry the target held as a queued create only was removed from the source.

## What

The target decides, for `migrate` and `task stop` alike:

- **A place whose writes land as they are made** (a CalDAV or vdir calendar, the local time collection, a vdir directory): create there, remove the source once the create was accepted, as now.
- **A pimdir calendar, the entry in the same store** (its local time collection, or a calendar of an account over the same root): one `add` superseding the source item (pimdir STORAGE §15.3), staged by the target account, so a parked add removes nothing and the source's delete is pushed only once the add was. An event moves as one event. A `task stop` under `journal` stages the start superseding the running event, then the stop: a partial park reads as the entry still running, never as an entry lost.
- **Any other move into a pimdir calendar**: refused before anything is written, naming why. For `migrate` that is an entry from outside the store, and any conversion between an event and a journal pair, which no single superseding add can carry (a park of one half would leave the other). The whole migration is checked first, so nothing moves when one entry would be refused.
- An entry the target holds only as a queued create is left where it is until a sync applied that create, counted as `queued`.

`migrate`'s output gains `queued`, the entries staged or left waiting for the next sync; `moved` counts the entries written.

## Notes

- io-pimdir 4c3353e: `PimdirAction::Add { supersedes }` tombstones the superseded item in the transaction applying the add, after the duplicate check; an item no source binds (the local time collection's) is retained at once. A create its server refuses stays pending (SYNC.md §5), so once applied the copy never leaves the store unpushed.
