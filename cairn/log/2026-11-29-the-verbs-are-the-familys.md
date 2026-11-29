---
cairn: log
change: the-verbs-are-the-familys
landed: 2026-11-29
---

# The verbs are the family's

Step 6 of the-family-standards, its proposal being that change's step section, landed in three commits.

- **Verbs** (e870ba6): `task add` creates a task, `task create` a hidden alias. `tasklist update <ID>` takes `-n/--name`, `-d/--description` and `--color`, each its own field, an empty value clearing one; vdir rewrites the collection's metadata files, CalDAV sends a PROPPATCH, the colour in one of its own first as calendula does, and a tasklist the account does not list is refused `tasklist-not-found` before anything is written. The `caldav` family is named after its methods: `propfind` (hidden `list`, `ls`), `mkcalendar` (hidden `create`), `rmcol`. Found on the way: pimdir's refusal of `tasklist create|delete` carried no code; now `unsupported`.
- **Selection** (4236c98): `-b` takes `auto` and every backend unfog knows, built or not, a value none is spelled or a backend left out of the build being a refused command line (exit 2), the latter naming its cargo feature. `auto` stops on the first block of a backend the build leaves out, refused `backend-not-built` naming the feature and the account's built backend, rather than reaching the next block. In a scope spanning several accounts such an account is an item error of the listing (`kind: unreached`, `code: backend-not-built`), exit 3, the scope refused by it when no other account is left.
- **Capabilities** (this commit): src/capability.rs declares, for vdir, pimdir and CalDAV, the level of fifteen capabilities named after the unified leaves (`tasklist.update.color`, `task.start`, `gtd.clarify.to`, `gtd.review`). A tasklist write on pimdir is refused `capability-missing` before the store opens, naming the account's backend serving it. `account capability` prints the table for the backend the account resolves to, without connecting. Each unified leaf's long help ends on a `Backends:` footer generated from the tables. The prose says unified API, the union of what the backends serve; the module keeps its path, src/shared.

Tests: tests/tasklist.rs (update, clear, not found), `a_tasklist_update_patches_its_calendar` in tests/caldav.rs (run on the local Radicale, 9/9), tests/backend.rs (unknown value, a backend left out, `auto` not passing over, the scope item error, each under the builds it needs), tests/capability.rs (refused before the store opens, `account capability`, the footer), `a_tasklist_write_is_refused_as_unsupported`, the four tests of src/capability.rs. Red against 44cd9af, built with every feature, with `vdir,caldav` and with `vdir` alone: pimdir's refusal carried `code_of` None, `auto` reached CalDAV past a pimdir block (`connect 127.0.0.1:1`), `-b pimdir` said `Invalid backend` without the feature, a view dropped an unbuilt account silently and exited 0, `-b pimdir tasklist create` opened the store (`store-uncreated`), `account capability` and the footer did not exist.

Verified: `cargo fmt`, `cargo test --all-features` (166 unit tests and the binary suites), the binary suites under `vdir`, `vdir,caldav`, `pimdir` and `caldav` alone, clippy `-D warnings` with the default features, `--all-features` and each backend alone.

Capabilities moved: commands (The command tree, Capabilities, Tasklists, A JSON error carries a stable code), backends (Backends).
