---
cairn: log
change: the-shared-repl-and-mcp
landed: 2026-11-29
---

# The shared REPL and MCP

Step 8 of the-family-standards, its proposal being that change's step section.

- **`unfog repl`** runs pimalaya-cli's shared loop over the one-shot command tree with the session's `-a`, `-b` and configuration, each line building its scope afresh: no client is kept across lines, a scope's listing being the snapshot its verbs share.
- **`unfog mcp`** serves twenty-three tools, the `gtd`, `tasklist` and `task` leaves plus `account_capability` and `worktime`, `import` left out; reads by default, writes under `--allow-write`, a tool the account's backend declares `none` not listed (`capability::serves`). A tool's input is its command's `Grammar`, the composer arguments removed; its output the command's payload, `outputSchema` from the registry.
- **Guards**: inside either session a command reading stdin (a source `-`, a capture given no text), the composer and the interactive clarification are refused `stdin-taken`, and `pimdir queue cancel` needs `--yes`; inside the server a source naming a file is taken as text, and, without `--allow-send`, a write, a move or a deletion of a task naming an `ATTENDEE`, in the body given or the one stored, is refused `sending-closed`, as is `tasklist_delete` over such a task (`TaskClient::refuse_invitations`, `ical::invites`, calendula's).

Tests: tests/mcp.rs (the gates and hints, a call's payload, the ATTENDEE guard against an add, a delete and a done then `--allow-send` letting the delete through, no path and no stdin, an unknown argument), tests/repl.rs (two lines sharing nothing but the home, the four `stdin-taken` refusals, the session flags and a nested session), the three unit tests of src/mcp.rs (every leaf classified, the instructions' tool names, the tools following the capabilities). The guards are new paths: the step 5 binary has no session to run them in.

Verified: `cargo fmt`, `cargo test --all-features` and clippy `-D warnings` over seven of the nine sets of the `features` job.

Capabilities moved: repl (new), mcp (new), commands (The command tree, A JSON error carries a stable code).
