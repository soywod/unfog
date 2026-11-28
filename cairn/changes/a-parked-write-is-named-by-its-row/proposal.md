---
cairn: change
id: a-parked-write-is-named-by-its-row
status: landed
created: 2026-10-30
---

# A parked write is named by its row

## Why

A parked write in the JSON of `pimdir status` and `gtd review` was `{id, tasklist, action, createdAt, error}`, while cardamum and calendula name the same queue row `row` (`{row, addressbookId|calendarId, action, error}`), following himalaya's queue view (ROW). A parked write addresses no task, so `id` read as a task id it is not. unfog's Rust rewrite is unreleased, so the rename breaks no caller.

## What

- `ParkedAction::id` becomes `row` (src/shared/item.rs), so the parked rows of `pimdir status` and `gtd review` carry `row`.
- `tasklist` stays: every unfog JSON output naming the list a task lives in (`gtd` views, `clarify`, `capture`, `review`) calls it `tasklist`, so `tasklistId` here would be the odd one out.
- `createdAt` stays: when a write was queued helps tell which edit a parked row was, and unfog's text output prints it.
- Typo: "the reader.s blobs" in src/pimdir/client.rs.
