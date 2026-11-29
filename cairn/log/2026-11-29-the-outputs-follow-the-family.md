---
cairn: log
change: the-outputs-follow-the-family
landed: 2026-11-29
---

# The outputs follow the family

Step 5 of the-family-standards, its proposal being that change's step section, landed in three commits.

- **Exit statuses** (c17b277): the command line goes through `pimalaya_cli::clap::parse`, a refused one exiting 2 with the `usage-invalid` failure object under `--json` and clap's rendering on stderr otherwise; `account check` prints its report and exits 3 when a backend does not answer (`PartialOutcome`). A test runs pimalaya-cli's registry check over the command tree: it found `caldav create|delete` and `vdir create|delete|rename` printing receipts no schema described, now registered.
- **Codes** (0579267): `ErrorCode` is declared in every build, the `ErrorCode::Pimdir(&'static str)` pass-through replaced by explicit variants and calendula's `PIMDIR_CODES` table (`ErrorCode::of_pimdir`), an SQL, I/O or JSON failure carrying none. New codes, each at its refusal: `task-not-found` (and when an account was unreached), `task-ambiguous`, `task-invalid`, `task-queued` (for `item-queued`), `tasklist-not-found`, `tasklist-duplicate`, `tasklist-default-missing`, `unsupported` for a task into a CalDAV calendar taking none. A tasklist created twice is refused on every backend, the account's listing read first; a source holding two tasks of different `UID`s, which `task create` wrote as one item, is refused `task-invalid` as the field flags already refused it.
- **Shapes and text** (this commit): every key of unfog's own types prints, `null` when absent (`Task`, the view rows, `worktime`'s `since` and `until`, `gtd clarify`'s `unchanged`); every receipt carries `queued`, reversing a-queued-write-says-so-in-its-text (2026-10-30), the kit's receipt printing it on every backend; `task read` carries `contents` beside `encoding` (`utf-8`, else base64, src/shared/item.rs `ItemContents`, calendula's); the views, `gtd review`, `worktime` and `task status` carry `errors`, an unreached account an item error `{id, code, error, sources, kind: "unreached", account}` (src/scope.rs `Unreached`), exiting 3 (`gtd::view::print_listing`), its text printed last through `ItemErrors`, no stderr warning standing for it; the ids, accounts, calendar names and errors the text receipts and `pimdir status` print are defused through `sanitize::text`, `task read`'s through `sanitize::lines`; a CalDAV `account check` row names its `tls` (`null` over `http`), `unfog-item-error` registered.

Tests: tests/exit.rs (ported from calendula's, plus `a_failed_account_check_prints_its_report_and_exits_three`), tests/codes.rs (six codes over a vdir home), tests/output.rs (every key, `encoding`, `queued`, the defused summary), `a_caldav_check_row_names_its_tls`, `every_command_is_described`, `a_relayed_pimdir_code_keeps_io_pimdirs_spelling`; `an_unreached_account_hides_nothing_else` now asserts the item error and the partial status, the two pimdir receipt tests `queued: true`. Red against the step 4 binary (82b01ae, black box, a scratchpad home): `--json --nope` printed clap's text on stderr, a failed check exited 0, `task read ffff`, `task done 4c1e`, a missing default tasklist and a capture among several tasklists failed with `code: null`, a tasklist created twice succeeded, a task row left out every absent key, `task read` carried no `encoding` and `task create` no `queued`.

Left, in the change's tasks: a CalDAV listing the server truncated, or whose items came without data, stays a logged warning, an item error needing `errors` through `TaskClient::list_items` and every backend; the lists keep their header-less columns, `Listing`'s `Account:` header not taken.

Verified: `cargo fmt`, `cargo test --all-features` (161 unit tests, the binary suites 6, 6, 7 and 4), clippy `-D warnings` with the default features, `--all-features` and each backend alone.

Capabilities moved: commands (The output contract, Every key prints, A JSON error carries a stable code, pimdir failures are coded, A queued write says so, Reading a task, Tasklists, A source, the field flags and the composer stack), gtd (The views span every account, The views).
