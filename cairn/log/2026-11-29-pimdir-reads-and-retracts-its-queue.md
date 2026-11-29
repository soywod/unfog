---
cairn: log
change: pimdir-reads-and-retracts-its-queue
landed: 2026-11-29
---

# pimdir reads and retracts its queue

Step 7 of the-family-standards, its proposal being that change's step section.

- **`pimdir queue list|show|cancel`**, ported from calendula's src/pimdir/queue, over the account's tasklists (`-l/--tasklist`): every pending and parked row in the family's queue row, its `summary` read from the body it pins or the task it addresses; where one row stands, `applied` with the refusals on its task; a cancel taking the store owner's role for the call alone, `--yes` required with no terminal. Intents are dropped: unfog stages none, and another program's intent row addresses nothing unfog names. New codes `row-not-found` and `confirmation-required`; `error::store_error` gives a pimdir failure its context.
- **`pimdir status`** takes calendula's display (`Fields`, `Columns`), each parked write as `{row, handle, collection, kind, error}` and each refusal standing on a task as `{collection, itemId, source, reason, refusedAt}`. `gtd review` prints its parked writes in that row, with the account.
- **io-pimdir** joins the dev-dependencies (`client`), as calendula's, for the binary suite to make a store.

Tests: tests/pimdir_queue.rs (an add listed by its handle with its link id and summary, shown pending, refused `confirmation-required` without `--yes`, cancelled once then `row-not-found`, the task gone; an unknown tasklist refused), the five unit tests of src/pimdir/queue.rs (listing, reset handles, naming, unknown tasklist, an undecodable row an item error) and the three of list.rs, the status and review tests now on the family row. Red: the step 5 binary had no `pimdir queue` and printed no handle in `pimdir status`.

Verified: `cargo fmt`, `cargo test --all-features` (179 unit tests and the binary suites), clippy and the tests over seven of the nine sets of the `features` job, the TLS variants untouched by this step.

Capabilities moved: backends (pimdir status shows parked writes, The pimdir queue is read and retracted), commands (A JSON error carries a stable code, The command tree).
