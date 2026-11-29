---
cairn: spec
capability: repl
status: current
---

# REPL

`unfog repl` keeps one process alive for one account and one `--backend` and runs the CLI's own commands over its stdin (src/repl.rs). The loop is pimalaya-cli's shared REPL (pimalaya-cli cairn/spec/repl.md), unfog adding `--backend` to the flags a session fixes and its own refusals.

### Requirement: A session runs the CLI over one account
`unfog repl` SHALL start a session bound to the configuration, the account `-a` names (the scope's commands spanning every account when none is named, as one-shot runs do) and one `--backend`, and run pimalaya-cli's shared REPL loop over it: read one command per stdin line, split as a shell splits it, parse it with the one-shot grammar plus `--json`, and run it, until `quit`, `exit` or EOF. A parse error or a command error SHALL be printed, on stdout as the failure object under `--json`, and the loop SHALL continue. A missing configuration or account SHALL fail the session before its first line.

### Requirement: Each line reads the backends afresh
Each line SHALL build its scope and its clients afresh: a listing reads what the backends hold when it runs, never what an earlier line listed, the short ids of a view included. unfog keeps no client across lines, a scope's listing being the snapshot its verbs share (gtd, The views span every account).

### Requirement: A session refuses what cannot finish inside it
Inside a session, `repl` and `mcp` SHALL be refused by pimalaya-cli's loop with `Cannot start a session inside a session`, coded `usage-invalid`. A command that would read its input from stdin (an iCalendar source given as `-`, a `gtd capture` given no text), the composer (`-i` on `task add` and `task update`) and the interactive `gtd clarify` SHALL be refused coded `stdin-taken`, each needing the stdin or the terminal the session reads its commands from; `pimdir queue cancel` SHALL require `--yes`, refused `confirmation-required`. The session SHALL go on after each.

#### Scenario: A task given as stdin
- GIVEN a piped session
- WHEN the line `--json task add -` is read
- THEN it answers the failure object coded `stdin-taken`, and no task is created

### Requirement: A line switches itself to JSON
A line carrying `--json` SHALL print its answer as JSON, the lines after it keeping the session's format. `--json` given to `repl` SHALL make every line JSON.

### Requirement: Session flags are refused by name
A line setting a flag the session fixes when it starts, `-a`, `--account`, `-c`, `--config`, `--log-level`, `--log`, `--log-file`, `-b` or `--backend`, SHALL fail with ``Cannot set `<flag>` inside a session, start a new session with it instead``.
