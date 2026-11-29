---
cairn: spec
capability: mcp
status: current
---

# MCP server

`unfog mcp` serves the unified API to Model Context Protocol clients over stdio: each tool is a unified command, its input schema generated from the command's grammar and its result the command's `--json` payload. It lists the tools that read by default and the writes under `--allow-write`; a write reaching an attendee needs `--allow-send` as well. The protocol answers, the call checks, the input grammar and the tool results are pimalaya-cli's shared MCP core (pimalaya-cli cairn/spec/mcp.md); the tool table, the gates and the sending guard are unfog's (src/mcp.rs), as calendula's are its own.

### Requirement: An MCP server over stdio
`unfog mcp` SHALL run an MCP server (revision 2025-06-18) over stdio on pimalaya-cli's shared MCP core, with the account `-a` names, its `--backend` and the configuration, stdout carrying protocol messages only. Each call SHALL run with the server's flags, building its scope afresh as a REPL line does (repl, Each line reads the backends afresh), and SHALL never read its input from stdin. A failure of the server itself, resolving its account included, SHALL print on stderr and exit 1, leaving stdout empty.

### Requirement: The server tells the agent how to use it
`initialize` SHALL carry `instructions` saying how to find a task (the views and their `shortId`, a `UID` prefix), that `gtd_clarify` takes its outcome as a flag and is never interactive, that a task is written from field arguments or iCalendar text and never from a path, that `account_capability` says what the backend serves, that `--allow-write` gates the writes and `--allow-send` any write or delete of a task naming an `ATTENDEE`, and that a failed call answers `isError` with the `unfog-error` object while a listing spanning accounts carries those it could not reach in its `errors`. Every tool name it holds SHALL be one of the tool table, checked by a test.

### Requirement: Tools are the classified unified API
The server SHALL expose one tool per classified leaf of the unified API, named after its command path joined by `_`: `account_capability`, `gtd_inbox`, `gtd_next`, `gtd_waiting`, `gtd_someday`, `gtd_review`, `tasklist_list`, `task_list`, `task_read`, `task_status` and `worktime` read; `gtd_capture`, `gtd_clarify`, `tasklist_create`, `tasklist_update`, `tasklist_delete`, `task_add`, `task_update`, `task_done`, `task_undone`, `task_delete`, `task_start` and `task_stop` write. `import`, which reads a local 1.x store, and the protocol-specific commands SHALL NOT be exposed. A leaf of `gtd`, `tasklist` and `task` SHALL be either a tool or explicitly left out, checked by a test.

### Requirement: Tools follow the capabilities
A tool whose verb the account's backend declares `none` (commands, Capabilities) SHALL NOT be listed, as the tables know without connecting: a server over a pimdir store lists no `tasklist_create`, `tasklist_update` or `tasklist_delete`.

### Requirement: A tool's input is the command's grammar
A tool's `inputSchema` SHALL be generated from its clap command by pimalaya-cli's `mcp::grammar::Grammar`, each property named as the CLI spells the argument, and a call SHALL be parsed back by that same command. The composer arguments (`interactive`, `composer`) SHALL be no property of any tool. An argument the schema does not declare, or a value its parser refuses, SHALL be a tool error coded `usage-invalid`.

### Requirement: A tool's output is the command's payload
A successful call SHALL return the command's JSON value as `structuredContent` and as text, described as `outputSchema` by its registered schema when that schema's root is typed `object`. A call ending with a partial outcome (a view whose `errors` is not empty) SHALL return its result beside `isError: true`. A refused or failed call SHALL return `isError: true` with the `unfog-error` object.

### Requirement: Writing is opt-in, sending more so
Without flags the server SHALL list reading tools only; `--allow-write` SHALL add the writes. `--allow-send` SHALL require `--allow-write`. Without it, a create, an update, a move or a deletion SHALL be refused coded `sending-closed`, naming `--allow-send`, when the iCalendar it would write or the stored task names an `ATTENDEE` in any component, bytes that do not parse counting as naming one, and `tasklist_delete` while a task of the tasklist names one; nothing SHALL be written. A server, a sync or a scheduling-aware CalDAV server may notify the attendees a task names.

#### Scenario: Deleting a task inviting someone
- GIVEN a server started with `--allow-write` alone, over a tasklist holding a task naming `ATTENDEE:mailto:bob@example.org`
- WHEN `task_delete` is called on that task
- THEN the call answers `isError` coded `sending-closed`, and the task is still stored

### Requirement: A tool reads no local file
Inside the MCP server, an iCalendar source SHALL be taken as text, a local path naming a file being no way in, and a source given as `-`, a `gtd_capture` given no text and a `gtd_clarify` given no outcome SHALL be refused coded `stdin-taken`.

### Requirement: Tool annotations say what a tool does
A reading tool SHALL be `readOnlyHint`; an update, a done, an undone or a delete SHALL be `destructiveHint`. No tool SHALL be `openWorldHint`, none listing an argument inviting or notifying people.
