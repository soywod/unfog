---
cairn: spec
capability: commands
status: current
---

# Commands

unfog 2.x is a VTODO task manager shaped as calendula is: one component kind, a command tree split into families, field flags over a source and a composer, and the machine output contract of the Pimalaya CLIs. The verbs live in src/shared/task/ and src/shared/tasklist/, the error codes in src/error.rs and the json-schema registry in src/json_schema.rs.

### Requirement: One component kind, VTODO

unfog SHALL read and write VTODO components (RFC 5545 3.6.2) for tasks. A task listing SHALL keep the VTODOs of a collection and drop every other component kind. unfog SHALL write a VEVENT only as a time entry (spec/time.md), never otherwise, and SHALL never write a VJOURNAL.

#### Scenario: A mixed collection
- GIVEN a collection holding one VTODO and one VEVENT
- WHEN `task list` runs on it
- THEN one task is listed, the VTODO

### Requirement: The command tree

The command tree SHALL be split into the `gtd` family (spec/gtd.md), the unified API (`tasklist`, `task` with its `start`, `stop` and `status`, `worktime`, `import`, spec/time.md for the time verbs), the backend families (`caldav`, `vdir`, `pimdir` (`status`, `queue list|show|cancel`), each behind its own cargo feature), the sessions (`repl`, `mcp`, spec/repl.md and spec/mcp.md), and the meta commands (`account`, `completion`, `manual`, `json-schema`), in that order. Commands SHALL be singular, each plural a hidden alias. `task add` SHALL create a task, `task create` a hidden alias of it; `tasklist create` keeps its verb, as the family's `calendar create`. The `caldav` family SHALL name each command after its method, as calendula's: `discover`, `propfind` (hidden aliases `list` and `ls`), `mkcalendar` (hidden alias `create`) and `rmcol`. The unified API SHALL be the union of what the backends serve, each capability declared per backend (capabilities); a verb whose result differs on one backend SHALL live in that backend's family. A bare `unfog` SHALL print the help.

1.x's `context` SHALL have no command of its own: `gtd next --category` replaces it.

### Requirement: Capabilities

Each backend SHALL declare, in tables compiled into every build (src/capability.rs), its level for every capability of the unified API: `full`, `partial` (served, the detail saying what differs), `server` (served when the server allows it) or `none` (the detail saying why and what serves it instead). A capability SHALL be named after its command, `<noun>.<verb>`, or `<noun>.<verb>.<flag>` for a flag a backend may not serve (`tasklist.update.color`, `gtd.clarify.to`), never in a store's vocabulary. A verb or a flag the backend declares `none` SHALL be refused coded `capability-missing` before anything connects, naming the capability, why, and the account's first other backend serving it (`--backend <name>`). `account capability` SHALL print, without connecting, every capability with the backend the account resolves to, its level and its detail (`{"account", "capabilities": [{"name", "backend", "level", "detail"}]}`), a backend left out of the build refused `backend-not-built`. The long help of each unified leaf SHALL end on a `Backends:` footer generated from the tables, each capability it reaches with the backends by level and what each detail says.

#### Scenario: A tasklist write on pimdir
- GIVEN an account carrying a `pimdir` block naming no store yet and a `vdir` block
- WHEN `unfog --json -b pimdir tasklist create x X` runs
- THEN it fails coded `capability-missing`, naming `tasklist.create` and `--backend vdir`, and no store is opened

### Requirement: Tasklists

`tasklist list` SHALL list the collections of the account that can hold VTODOs, `tasklist create <ID> <NAME>` SHALL create one, `tasklist update <ID>` SHALL change its name, description or colour (`-n/--name`, `-d/--description`, `--color`, each flag its own field, an empty value clearing an optional one, an omitted one left as it is), and `tasklist delete <ID>` SHALL delete one with every task it holds. An update naming a tasklist the account does not list SHALL be refused coded `tasklist-not-found` before anything is written. A pimdir store SHALL declare the three writes `none` (Capabilities), its collections coming from the sync engine filling it, the store itself refusing them coded `unsupported` should one reach it. On CalDAV a tasklist SHALL be created as a calendar whose `supported-calendar-component-set` holds `VTODO` alone, and `tasklist list` SHALL leave out a calendar whose set does not take `VTODO`. A create naming a tasklist the account lists already SHALL be refused coded `tasklist-duplicate` before anything is written, on every backend.

A command creating a task SHALL take its tasklist from `-l/--tasklist`, else from the account's `tasklist.default`, else refuse. A command taking a task SHALL find it across every account and tasklist (spec/gtd.md, The views span every account), `-l` narrowing it to one tasklist.

#### Scenario: An events-only calendar
- GIVEN a CalDAV home holding a calendar whose component set is `VEVENT` alone and one whose set is `VEVENT` and `VTODO`
- WHEN `tasklist list` runs
- THEN only the second is listed

### Requirement: A task is addressed by its handle or a UID prefix

Every command taking a task SHALL accept the backend's handle of its item, or a prefix of its `UID`, searched across the scope it spans (spec/gtd.md). A handle SHALL win over a prefix. A prefix SHALL be compared with the dashes of both sides removed, as 1.x does. A prefix matching no task SHALL be refused as not found, and one matching several SHALL be refused naming the matches, never guessed.

#### Scenario: A short prefix
- GIVEN a tasklist holding tasks of UIDs `4c1e0b2a-...` and `9f00...`
- WHEN `task done 4c1e` runs
- THEN the first task is completed

#### Scenario: An ambiguous prefix
- GIVEN tasks of UIDs `4c1e0b2a-...` and `4c1e77d0-...`
- WHEN `task read 4c1e` runs
- THEN the command fails naming both, and nothing is written

### Requirement: The task listing

`task list` SHALL list one row per VTODO: its short id, summary, due date, status, priority and categories. The short id SHALL be the dash-less `UID` prefix of the shortest length, from 4 up, that tells every listed task apart. Open tasks (any status but `COMPLETED` and `CANCELLED`, no status included) SHALL come before closed ones, and within each group tasks with a `DUE` SHALL come first, earliest first.

`--status <STATUS>` (repeated) SHALL keep the tasks of those statuses, `--due-before <DATE>` the tasks due before that day, and `--category <TEXT>` (repeated) the tasks carrying every category named, compared Unicode-folded (pimdir conventions/gtd.md §1). Under `--json` each task SHALL carry its handle `id`, its `uid`, its `shortId` and the fields above, `due` in its iCalendar wire spelling.

#### Scenario: Open first, by due date
- GIVEN a completed task due on the 1st, an open task due on the 3rd and an open task due on the 2nd
- WHEN `task list` runs
- THEN the rows read: due on the 2nd, due on the 3rd, the completed one

### Requirement: Reading a task

`task read <TASK>` SHALL print the task's fields, and with `--raw` the exact bytes the backend stores, defused for the terminal. Under `--json` it SHALL print the projection beside `contents` and `encoding`: the stored text, `encoding` `utf-8`, or its base64 (RFC 4648, padded), `encoding` `base64`, for bytes that are not valid UTF-8, never decoded lossily.

### Requirement: A source, the field flags and the composer stack

`task add` and `task update` SHALL take an iCalendar source (a path, raw contents or `-` for stdin), the field flags and `-i/--interactive`, applied in that order: the source is the base, the flags set the properties they name on it, and the composer edits the result. With no source, `create` SHALL mint a VTODO carrying a fresh `UID` and a `DTSTAMP`, and `update` SHALL read the stored task and send the entity tag it read as `If-Match`. A command given none of the three SHALL be refused. A source SHALL hold one VTODO, or the VTODOs of one recurring task, a source holding anything else refused coded `task-invalid` before anything is written: one resource holds one task (RFC 4791 4.1).

A write SHALL set the task's `DTSTAMP` to the instant of the write, and its `LAST-MODIFIED` too where it carries one.

### Requirement: The field flags

`--summary`, `--description`, `--due`, `--start`, `--status`, `--priority`, `--category` (repeated), `--parent <UID>` (`RELATED-TO;RELTYPE=PARENT`), `--url`, `--alarm` and `--no-alarm` SHALL each replace every instance of the property it names and leave every other line of the task byte for byte. An empty text value SHALL remove its property. `--due` and `--start` SHALL take `YYYY-MM-DD`, `YYYY-MM-DDTHH:MM[:SS]`, the same with a trailing `Z`, or a time prefixed by an IANA zone, which brings its `VTIMEZONE`. A flag SHALL apply to a source holding exactly one VTODO and be refused on any other.

A flag a backend cannot hold SHALL be refused on that backend before anything is written, never dropped.

#### Scenario: A flag edit keeps the rest
- GIVEN a task another client wrote, with folded lines, an `X-` property and a `VALARM`
- WHEN `task update <TASK> --summary "New title"` runs
- THEN the stored bytes differ from the original only in the `SUMMARY` line and the `DTSTAMP` line

### Requirement: Done and undone

`task done <TASK>` SHALL set `STATUS:COMPLETED`, `COMPLETED` to the instant of the write in UTC and `PERCENT-COMPLETE:100`. `task undone <TASK>` SHALL set `STATUS:NEEDS-ACTION` and remove `COMPLETED` and `PERCENT-COMPLETE`. Both SHALL leave every other line byte for byte and send the entity tag they read as `If-Match`.

#### Scenario: An unknown property survives done
- GIVEN a task carrying `X-OTHER-CLIENT-STATE:kept`, a property another client writes
- WHEN `task done <TASK>` runs
- THEN the stored task carries `STATUS:COMPLETED`, a `COMPLETED`, `PERCENT-COMPLETE:100` and still `X-OTHER-CLIENT-STATE:kept`

### Requirement: Alarms

`--alarm <WHEN>` SHALL replace every `VALARM` of the task with one display alarm (`ACTION:DISPLAY`, its `DESCRIPTION` the task's summary or `Reminder`). A lead (`15m`, `1h`, `2d`, `1w`, or an RFC 5545 duration such as `PT15M`) SHALL be written as `TRIGGER;RELATED=END:-<DURATION>`, and SHALL be refused on a task carrying no `DUE` once the other flags are applied. A time, spelled as `--due` is, SHALL be written as `TRIGGER;VALUE=DATE-TIME` in UTC; a floating time SHALL be read in the local zone, and a bare date refused. `--no-alarm` SHALL remove every `VALARM`, and SHALL NOT be given with `--alarm`.

#### Scenario: A lead before the due date
- GIVEN a task due `20261030T170000Z`
- WHEN `task update <TASK> --alarm 15m` runs
- THEN the task carries one `VALARM` with `TRIGGER;RELATED=END:-PT15M`

#### Scenario: A lead without a due date
- GIVEN a task carrying no `DUE`
- WHEN `task update <TASK> --alarm 1h` runs
- THEN the command fails naming `--due`, and nothing is written

### Requirement: Deleting a task

`task delete <TASK>` SHALL delete the item holding the task, gated on the entity tag it read.

### Requirement: Every key prints

Every key of unfog's own output types SHALL print, `null` when the value is absent and `[]` for an empty collection, so a reader of one output reads every other alike (pimalaya-cli output.md, Absent is null). A listing spanning several accounts (the views, `gtd review`, `worktime`, `task status`) SHALL carry `errors`, one item error per account it could not reach, `{id, code, error, sources, kind, account}` with `id` `null` and `kind` `unreached`, `[]` when it reached every one, and SHALL exit 3 when it is not empty, its text printing the errors last as aligned `Error:` lines. A text a server or a file provides (a summary, a category, an id, a calendar name, a parked write's error) SHALL be defused through pimalaya-cli's `sanitize` before it reaches the terminal, the JSON keeping it exact.

#### Scenario: A task with no due date
- GIVEN a task carrying no `DUE`
- WHEN `unfog --json task list` runs
- THEN its row carries `"due":null`

#### Scenario: A summary holding an escape sequence
- GIVEN a task whose `SUMMARY` holds an ESC character
- WHEN `unfog task list` runs
- THEN the text prints U+FFFD in its place, and `unfog --json task list` the summary exact

### Requirement: The output contract

Every command SHALL write its data and its errors to stdout, logs and prompts to stderr, the exit status telling a success (0), a failure (1), a refused command line (2) and a result short of a full success (3). unfog SHALL parse its command line through `pimalaya_cli::clap::parse`: a refused one exits 2, printing the failure object coded `usage-invalid` on stdout when a `--json` word comes before any `--`, clap's rendering on stderr otherwise, and `completion`, `manual` and `json-schema` require their argument (pimalaya-cli error.md). `account check` with a backend that does not answer SHALL print its report and exit 3. `--json` SHALL switch every command to JSON with camelCase keys. A command returning data SHALL hand the printer a named `*Output` type, every one registered in the json-schema registry under its command path with an object root, a test asserting pimalaya-cli's registry check finds no command without a schema. The composer SHALL NOT be spawned under `--json`.

#### Scenario: A mistyped flag under --json
- GIVEN `unfog --json --frobnicate tasklist list`
- WHEN it runs
- THEN stdout holds one failure object coded `usage-invalid` and the exit status is 2

#### Scenario: A backend that does not answer
- GIVEN an account whose `vdir.root` names no directory
- WHEN `unfog --json account check` runs
- THEN it prints the account's report, the vdir row `ok: false`, and exits 3

### Requirement: A JSON error carries a stable code

A failure a caller is expected to act on SHALL carry a stable kebab-case code, found anywhere in the error chain, printed as `code` in the failure object, `null` when the failure has none. Every code SHALL be declared in every build, whatever the backends compiled in, and the `unfog-error` schema SHALL type `code` by that one enum (src/error.rs). A refusal not listed stays uncoded until a caller needs it.

| Code | Raised when |
| --- | --- |
| `account-missing`, `account-default-missing`, `account-default-several` | the account cannot be resolved (config) |
| `backend-not-built` | the account's first block, or the one `-b` names, is of a backend this build leaves out (backends) |
| `capability-missing` | the backend the command runs against declares the verb or a flag given `none` (Capabilities) |
| `row-not-found` | no pimdir queue row of the account has the id or handle given (backends, The pimdir queue is read and retracted) |
| `confirmation-required` | `pimdir queue cancel` with no terminal to ask and no `--yes` |
| `stdin-taken` | inside a REPL or an MCP server, a command would read stdin, run the composer or clarify interactively (repl, mcp) |
| `sending-closed` | inside an MCP server without `--allow-send`, a write would touch a task naming an `ATTENDEE` (mcp) |
| `task-not-found` | no task of the scope has that handle or `UID` prefix, the accounts unreached named when some were; a pimdir item id naming no item |
| `task-ambiguous` | a `UID` prefix names several tasks, the message naming them |
| `task-invalid` | a source or a task to edit holds no VTODO, or several that are not one recurring task |
| `task-queued` | a verb edits a pimdir create its sync has not applied yet |
| `tasklist-not-found` | the pimdir tasklist a command names does not exist; a capture finding no tasklist |
| `tasklist-duplicate` | a create names a tasklist the account lists, on every backend, nothing written |
| `tasklist-default-missing` | a command names no tasklist and the account sets none; a capture choosing among several |
| `time-collection-missing` | `task start` or `import` needs a calendar for time entries and the account names no `time.collection` |
| `body-pending` | a pimdir task is listed and its body is not local yet |
| `precondition-failed` | a pimdir write was gated on a version the task no longer has |
| `item-duplicate` | a create names a `UID` its pimdir tasklist holds, live or queued |
| `unsupported` | a task into a CalDAV calendar taking none, or a write a source of the pimdir store does not support |
| `store-account-ambiguous`, `store-account-unknown` | `pimdir.account` unset over a shared store, or naming no account of it (config) |
| `store-uncreated`, `store-version`, `store-foreign`, `store-corrupt`, `store-not-current`, `store-hash-algo`, `sync-version`, `store-busy`, `store-owned`, `store-staging`, `store-in-flight`, `store-exposed`, `store-reset`, `source-empty`, `lock-replaced`, `flag-invalid`, `action-malformed`, `conflict-unread`, `no-performer`, `ambiguous-performer` | a pimdir store failure, relayed under io-pimdir's spelling; an SQL, I/O or JSON failure carries none |
| `usage-invalid` | raised by pimalaya-cli for a refused command line |

#### Scenario: An ambiguous prefix under --json
- GIVEN tasks of UIDs `4c1e0b2a-...` and `4c1e77d0-...`
- WHEN `unfog --json task done 4c1e` runs
- THEN it exits 1 with a failure object coded `task-ambiguous` naming both, and nothing is written

### Requirement: pimdir failures are coded

A failure io-pimdir reports SHALL carry under `--json` the code io-pimdir gives it when it is one the family relays (the table of "A JSON error carries a stable code"), by the same spelling, through one table as calendula's `PIMDIR_CODES`, an SQL, I/O or JSON failure carrying none, its message the store's own, but for a store of another format version, worded by io-pimdir's `PimdirFormatRefusal` naming unfog. unfog SHALL read storage-v1 (pimdir storage-v1.0.0, through io-pimdir 1.x) and never migrate a store: one an io-pimdir 0.x release wrote SHALL be refused `store-version`, its message saying to sync it with the engine that wrote it, move it aside and sync a new store. unfog SHALL open a store as a reader and a producer, and never as its owner. No message SHALL advise deleting a store. A failure to open a store that exists SHALL say that deleting it loses the writes queued for its next sync, unless its database is another program's (`store-foreign`), which holds none. A create whose `UID` a pimdir calendar holds, as a live item or a pending create, SHALL be refused with `item-duplicate` before it is staged, and `import` SHALL count such a task as already there.

#### Scenario: A create of a held UID
- GIVEN a pimdir calendar holding a task, its body downloaded or not
- WHEN `unfog task add --json` stages a task carrying that task's `UID`
- THEN the command fails with the code `item-duplicate`, and the queue holds nothing new

#### Scenario: A store a draft wrote
- GIVEN a pimdir store whose `store_meta` names `storage-draft-17`
- WHEN any command opens it
- THEN it fails with the code `store-version`, naming unfog, the store left as it was

### Requirement: A queued write says so

Every task listed (a listing, a view, `task read`) SHALL carry `queued`: true for a pimdir create a sync has not applied yet, its `id` then `null`, false otherwise. This is unfog's one departure from the family, where a queued creation shows in `pimdir queue list` alone: a capture SHALL show in the Inbox at once. Every write's receipt (`task add`, `task update`, `task done`, `task undone`, `task delete`, `gtd capture`, `gtd clarify`) SHALL carry `queued` on every backend, `true` when a sync engine applies the write later, and its text SHALL then say it is queued for the next sync. A create SHALL return as `id` the link id it staged, its `UID` (pimdir STORAGE Annex A.4), never a placeholder.

#### Scenario: A capture on pimdir
- GIVEN an account on the pimdir backend
- WHEN `unfog gtd capture Call Bob` runs
- THEN the text output says the task is queued for the next sync, the receipt carries `id` and `"queued":true`, and `unfog gtd inbox --json` lists the task with a `null` id and `queued: true`
