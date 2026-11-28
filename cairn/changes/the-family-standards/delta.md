---
cairn: delta
change: the-family-standards
---

## ADDED Requirements

A draft, written before any step started. Each step's own change takes the requirements marked with its number, and refines them as it lands. Where a requirement instantiates one of pimalaya-cli's or pimalaya-config's cairn/spec, it names it instead of restating it. Requirements no step touches are not repeated.

**spec/time.md, step 3**

### Requirement: Entries live in the backends

A time entry SHALL be kept in the calendar `time.collection` names, of the account `time.account` names, else of the task's own, on that account's backend, and nowhere else: unfog SHALL keep no entry outside its backends and SHALL take no owner role on a pimdir store to write one. `time.strategy` and `time.directory` SHALL fail the load as any unknown field does. `task start` and `import` on an account naming no `time.collection` SHALL fail coded `time-collection-missing`, naming the key, before anything is written or started. The calendar SHALL take VEVENT, which a tasklist made by `tasklist create` on CalDAV does not, and on pimdir SHALL be one a source syncs, a write to any other being refused `no-performer` as the siblings refuse it. A collection on the pimdir backend SHALL list its pending adds, so a stopped entry counts before a sync.

#### Scenario: Tracking with no calendar named
- GIVEN an account naming no `time.collection`
- WHEN `unfog --json task start <TASK>` runs
- THEN it fails coded `time-collection-missing` naming `time.collection`, and nothing runs

#### Scenario: The former keys
- GIVEN a configuration with `time.strategy = "local"`, or with `time.directory`
- WHEN any command loads it
- THEN it fails naming the unknown field

### Requirement: Starts and stops are appended

unfog SHALL keep no timer: what runs is read from the entries, as 1.x read it from its log. `unfog task start <TASK>` SHALL add a start to `time.collection`: a VEVENT with the `UID` `<task UID>-<start in Unix seconds>-start`, `DTSTAMP`, `DTSTART` the instant, the task's `SUMMARY`, `TRANSP:TRANSPARENT`, `RELATED-TO` the task, and no end. `unfog task stop` SHALL add the finished entry beside it, the same lines under the `UID` `<task UID>-<start in Unix seconds>`, with the start's `DTSTART` and `DTEND` the instant of the stop, and SHALL edit nothing. Each is one write, an `add` on pimdir, so a stop needs no sync to have applied its start. A start SHALL be closed when its calendar holds a finished entry of the same task with the same `DTSTART`, and its task SHALL run otherwise. A write of a `UID` its calendar already holds (`item-duplicate`) SHALL count as done, so a start or a stop repeated after a crash writes nothing twice.

`task start` and `task stop` SHALL remove a closed start once it and its finished entry are both live items, neither a queued create, and its `UID` is its finished entry's followed by `-start`: the finished entry says all the start said. They SHALL remove or rewrite no other event.

#### Scenario: A stop before any sync
- GIVEN an account on the pimdir backend whose `time.collection` a source syncs, `unfog task start A` run at 09:00 and no sync since
- WHEN `unfog task stop` runs at 10:30
- THEN the queue holds two adds, the start and a finished event from 09:00 to 10:30, `unfog task status` lists nothing, and `unfog worktime` reports 1h30 for A

#### Scenario: A start seen from another machine
- GIVEN a start of task A another machine wrote and a sync brought
- WHEN `unfog task status` runs, then `unfog task stop`
- THEN status lists A since that start, and the stop adds its finished entry

#### Scenario: A stop repeated after a crash
- GIVEN a start whose finished entry was written by a stop that died before answering
- WHEN `unfog task stop` runs again
- THEN it stops nothing, and the calendar holds one finished entry

#### Scenario: A closed start is swept
- GIVEN a start and its finished entry, both applied by a sync
- WHEN `unfog task start B` runs
- THEN the closed start is removed, and the finished entry keeps its bytes

**spec/config.md, steps 4 and 9**

### Requirement: The configuration path comes from `-c` only

Without `-c`, the configuration SHALL be read from every existing canonical path, each a layer deep-merged on the ones before: $XDG_CONFIG_HOME/unfog/config.toml, $HOME/.config/unfog/config.toml, then $HOME/.unfogrc. `-c/--config` SHALL replace them, taking one path per occurrence, never split on a delimiter, the first the base and the next ones merged on top (pimalaya-cli terminal.md, One configuration path per flag). No environment variable SHALL name a path.

#### Scenario: A path holding a colon
- GIVEN `-c 'one.toml:two.toml'`
- WHEN unfog reads its flags
- THEN it reads one path, spelled as given

### Requirement: A missing configuration meets a person with the welcome

When no configuration exists and stderr is a terminal with `--json` off, a bare `unfog` and every command loading the configuration SHALL print pimalaya-cli's welcome on stderr and exit 1, nothing on stdout: one sentence framing unfog, the missing path, the commands creating it from config.sample.toml (copied from share/doc/unfog next to the binary when one ships, downloaded otherwise), then `unfog gtd inbox` carrying the `-c` paths. Otherwise the command SHALL fail naming the path and the sample, as the failure object under `--json`. unfog SHALL NOT prompt to create a configuration and SHALL NOT write one. A bare `unfog` finding a configuration SHALL print the help, and a bare `unfog --json` SHALL fail coded `usage-invalid`, exit 2.

#### Scenario: A mistyped path in a script
- GIVEN no file at the path `-c` names, and stderr a pipe
- WHEN `unfog -c <PATH> gtd inbox` runs
- THEN it fails naming that path and the sample, and prints no welcome

### Requirement: Account resolution failures name what is missing

A command running on one account SHALL resolve it through pimalaya-config's `TomlConfig::load` and `take_account`: the account `-a` names, else the one marked `default = true`. An unknown name SHALL fail coded `account-missing` listing the accounts, no default `account-default-missing`, several defaults `account-default-several` naming them sorted. A command spanning every account (spec/gtd.md) resolves none and SHALL fail `account-missing` only for a name `-a` gives.

### Requirement: Unknown fields

Every block of the configuration, the top-level and account blocks included, SHALL set `deny_unknown_fields`, so a key unfog does not read fails the load naming it. The block of a backend the build leaves out SHALL load unread, so one file serves every build. A key an earlier unfog read (`table`, `account.list`, every `*-color`, `time.strategy`, `time.directory`, `caldav.discover`, `vdir.home-dir`) SHALL fail the same way, with no sentence of its own.

#### Scenario: A typo in an account
- GIVEN an account block carrying `tasklst.default`
- WHEN any command loads the configuration
- THEN it fails naming `tasklst`

### Requirement: Backend blocks are the family's

`vdir.root` SHALL name the vdir home. The `caldav` block SHALL offer two mutually exclusive routes, `server` (a URL, a bare domain or `domain:port`, read as `https://` without a scheme, an `https` origin probed at .well-known/caldav) and `home` (the home-set outright), a block carrying neither or both refused, and unfog SHALL resolve no domain through DNS. Credentials SHALL nest under `auth` (`auth.basic.username` and `auth.basic.password`, `auth.bearer.token`, `auth = "none"`), each secret read through pimalaya-config's `Secret` and never written. `tls`, `proxy` and `alpn` SHALL be set per account and per backend, a backend's fields filling over the account's one by one. All as calendula's cairn/spec/config.md states them for its own blocks.

### Requirement: One sample configuration, tested and shipped

The repository SHALL ship config.sample.toml on the shape calendula's config.md states (one `[accounts.example]` table, dotted keys, every line commented but `default = true`, one tab-aligned note per key, a failing `exit 127` for every secret command, no provider section). The test suite SHALL parse it through the loader `-c` uses, as written then once per rank with every line uncommented, so a key renamed in the types and not in the sample fails it. (Step 9.)

**spec/commands.md, steps 5 and 6**

### Requirement: Exit statuses

unfog SHALL parse its command line through `pimalaya_cli::clap::parse`. A failed command SHALL print the failure object and exit 1. A command line the grammar refuses SHALL exit 2, printing the failure object coded `usage-invalid` on stdout when a `--json` word comes before any `--`, and `completion`, `manual` and `json-schema` SHALL require their argument (pimalaya-cli error.md). A command that ran to its end short of a full success SHALL print its result and exit 3: `account check` with a failed backend, and any result whose `errors` is not empty.

#### Scenario: A mistyped flag under --json
- GIVEN `unfog --json --frobnicate`
- WHEN it runs
- THEN stdout holds one failure object coded `usage-invalid` and the exit status is 2

### Requirement: A listing names what it could not read

Every listing, view and report SHALL carry `errors`, a list of pimalaya-cli's `ItemError` (`{id, code, error, sources}`), `[]` when nothing failed, and exit 3 when it is not empty; in text the errors SHALL print last, after one blank line. A task the backend answered for and unfog could not read SHALL be one, coded `task-unreadable`. An account a command spanning several could not reach SHALL be one, `id` `null`, tagged `kind: "unreached"` with its `account`, the others still listed. No warning on stderr SHALL stand for either.

#### Scenario: One dead account
- GIVEN two accounts, one a CalDAV server refusing connections
- WHEN `unfog --json gtd next` runs
- THEN it lists the other account's next actions, `errors` holds one row with `"kind":"unreached"` and that account, and the exit status is 3

### Requirement: A JSON error carries a stable code

A failure a caller is expected to act on SHALL carry a stable kebab-case code, found anywhere in the error chain, printed as `code` in the failure object and in an `errors` row, `null` when the failure has none. Every code SHALL be declared in every build, whatever the backends compiled in, and the `unfog-error` schema SHALL type `code` by that one enum. A refusal not listed stays uncoded until a caller needs it.

| Code | Raised when |
| --- | --- |
| `account-missing`, `account-default-missing`, `account-default-several` | the account cannot be resolved (config) |
| `backend-not-built` | the account's backend is one this build leaves out |
| `capability-missing` | the backend the account resolves to does not serve a capability the command reaches |
| `task-not-found` | no task of the scope has that handle or `UID` prefix |
| `task-ambiguous` | a `UID` prefix names several tasks, the message naming them |
| `task-unreadable` | the backend answered for a task unfog could not read; an `errors` row |
| `task-invalid` | a source is neither a readable file nor iCalendar holding one VTODO, or the server refused the task written |
| `task-queued` | a verb edits a pimdir create its sync has not applied yet |
| `tasklist-not-found` | the tasklist a command names does not exist |
| `tasklist-duplicate` | a create names a tasklist that exists, on every backend |
| `tasklist-default-missing` | a command names no tasklist and the account sets none |
| `time-collection-missing` | `task start` or `import` needs a calendar for time entries and the account names no `time.collection` |
| `item-duplicate` | a create names a `UID` its tasklist holds, live or queued |
| `precondition-failed` | a write was gated on a version the task no longer has |
| `body-pending` | a pimdir task is listed and its body is not local yet |
| `permission-denied`, `quota-exceeded`, `rate-limited` | the server's refusal, as calendula's backends.md reads it off a CalDAV answer |
| `stdin-taken`, `sending-closed` | inside a session (spec/repl.md, spec/mcp.md) |
| `row-not-found`, `confirmation-required` | `pimdir queue show` and `pimdir queue cancel` |
| `store-uncreated`, `store-version`, `store-foreign`, `store-corrupt`, `store-not-current`, `store-hash-algo`, `sync-version`, `store-account-ambiguous`, `store-account-unknown`, `store-busy`, `store-owned`, `store-staging`, `store-in-flight`, `store-exposed`, `store-reset`, `lock-replaced`, `flag-invalid`, `action-malformed`, `conflict-unread`, `unsupported`, `no-performer`, `ambiguous-performer`, `source-empty` | a pimdir store failure, relayed under io-pimdir's spelling |
| `usage-invalid` | raised by pimalaya-cli for a refused command line |

### Requirement: Shared nouns keep the family's shape

unfog SHALL print the nouns pimalaya-cli's output.md shares in their one shape: an account row and a checked account from the kit's `account` types (`{name, default, backends, notBuilt}`, `{account, backends: [{backend, ok, code, error, tls}]}`), a tasklist row as `{id, name, description, color, default}`, a write's receipt as `{id, queued}` plus the command's own keys, a file written as `{path, size}`, a queue row as backends.md states. Every key of unfog's own types SHALL print, `null` when absent. An instant unfog resolves SHALL be RFC 3339 in UTC, a date `YYYY-MM-DD`, a duration integer seconds; iCalendar content SHALL be a string beside `encoding` (`utf-8`, else `base64`).

### Requirement: Text output is plain text

A list SHALL print through pimalaya-cli's `Columns`, borderless, its free-text column last, a record through `Fields`, a listing under the fields placing it (`Listing`), with no colour and no terminal query. Every text a server or a file provides SHALL be defused (`sanitize::text`) before it reaches the terminal. No table preset, arrangement or colour SHALL be configurable.

### Requirement: The unified API is the union of the backends

The unified commands (`tasklist`, `task`, the `gtd` family, `worktime`, `import`) SHALL exist as soon as one backend serves them. src/capability.rs SHALL declare, per backend, a level for each capability (`full`, `partial`, `server`, `none`) and a detail saying what the level leaves out. A capability SHALL be named after the command it stands for, its path joined by dots (`task.add`, `gtd.clarify`, `worktime`), or after a flag of that command a backend may not serve (`task.update.category`, `task.update.parent`, `task.update.alarm`, `tasklist.update.color`). A backend SHALL register a level other than `none` only when its observable result matches the others'. The step reads each level off the code. Known today: `tasklist.create` and `tasklist.delete` are `none` on pimdir, whose backend refuses both (a store takes its collections from its sync engine), and `gtd.review` is `partial` on CalDAV and vdir (no replied mail, no parked write).

### Requirement: An unserved verb is refused before connecting

A command reaching a capability its account's backend declares `none` SHALL fail coded `capability-missing` before anything is read, opened or connected, naming the capability, the backend and its detail. `account capability` SHALL print the table of the account as pimalaya-cli's `AccountCapabilityOutput`, and the long help of each unified command SHALL end with what each backend serves.

#### Scenario: A tasklist created on pimdir
- GIVEN an account on the pimdir backend
- WHEN `unfog --json tasklist create work Work` runs
- THEN it fails coded `capability-missing` naming `tasklist.create`, and the store is not opened

**spec/backends.md, steps 2 and 7**

### Requirement: The pimdir store is storage-v1

unfog SHALL read storage-v1 (pimdir storage-v1.0.0, through io-pimdir 1.x) and SHALL never migrate a store. A store of an earlier format, every store an io-pimdir 0.x release wrote included, SHALL be refused coded `store-version`, the message io-pimdir's `PimdirFormatRefusal` naming unfog: sync it with the engine that wrote it until nothing is queued, move it aside, and let the new engine create one. A later store SHALL be judged by its `store_meta` floors alone (STORAGE §4.2). No message SHALL say to delete a store. unfog SHALL offer as a tasklist no collection a source states `calendar.component.vtodo` `none` for (STORAGE §15.6).

#### Scenario: A store a draft wrote
- GIVEN a pimdir store written by io-pimdir 0.20
- WHEN `unfog --json gtd inbox` runs
- THEN it fails coded `store-version`, and the store is untouched

### Requirement: pimdir reads and retracts its queue

`pimdir queue list`, `pimdir queue show <ROW>` and `pimdir queue cancel <ROW>` SHALL serve the store's queue as calendula's do (its backends.md, pimdir reads and retracts its queue), `-l/--tasklist` narrowing the list to one tasklist: `{actions, parked, errors}`, each row in the family's one shape (pimalaya-cli output.md, A queue row keeps one shape) with `summary` as its label; `<ROW>` a row id or a handle, a handle of another incarnation refused `store-reset`; a row the account's queue does not hold failing `row-not-found`; `cancel` asking unless `-y`, failing `confirmation-required` with no terminal, and dropping the row as the store's owner for that call alone.

#### Scenario: A parked edit is retracted
- GIVEN a pimdir task whose queued update the store's owner parked
- WHEN `unfog --json pimdir queue list` runs, then `unfog pimdir queue cancel -y <ROW>`
- THEN the first lists the row under `parked` with its `error`, the second drops it, and `unfog gtd review` names it no more

**spec/repl.md and spec/mcp.md, step 8**

### Requirement: A session runs the CLI over its scope

`unfog repl` SHALL read one command per line on pimalaya-cli's shared session, each line the command tree as the command line takes it, answering through its own printer, over the accounts `-a` and `-b` select, each backend opened by the first line needing it and kept. It SHALL refuse by name what cannot finish inside a session: `repl`, `mcp`, the session flags, the composer (`-i`), `gtd clarify` given no outcome flag, `import`, and any command that would read its input from stdin, coded `stdin-taken`.

### Requirement: An MCP server over stdio

`unfog mcp` SHALL serve the unified commands as tools over stdio on pimalaya-cli's shared core, one tool per command a backend of the session serves (`task_add`, `gtd_capture`, `task_start`), its input the command's grammar and its result what the command prints. Reads SHALL be open; a tool that writes SHALL be listed only under `--allow-write`; a write to a task naming an `ATTENDEE` SHALL be refused coded `sending-closed` without `--allow-send`, the family's rule for what reaches people beyond the user. No tool SHALL read a local file: `import` and a source given as a path are no tools. Every output schema SHALL have an object root.

#### Scenario: A capture from an agent
- GIVEN `unfog mcp --allow-write` over an account on vdir
- WHEN the client calls `gtd_capture` with the text `Call Bob`
- THEN the tool result is the capture's receipt, and `gtd_inbox` lists the task

**spec/packaging.md, steps 2, 9, 10 and 11**

### Requirement: unfog is an application

The crate SHALL ship a binary only. Its architecture document is the src/main.rs header, and the manifest carries no `documentation` field and no docs.rs metadata.

### Requirement: One cargo feature per backend

`caldav`, `vdir` and `pimdir` SHALL each pull their io-* crates through `dep:`. `rustls-ring` (the default), `rustls-aws` and `native-tls` SHALL each select a pimalaya-stream provider and forward it to every network dependency, weakly where it is optional, and `vendored` the same way. No other feature SHALL exist. A build with no backend SHALL compile and serve `account list`, `completion`, `manual` and `json-schema`.

### Requirement: Released dependencies, named by their features

Dependencies SHALL name released versions; a `[patch.crates-io]` entry is allowed only while a needed change rides unreleased upstream, the change adding it saying what it waits on, Cargo.toml carrying no comment in a dependency section. Every dependency, build and dev ones included, SHALL be declared with `default-features = false` and the features unfog uses, in alphabetical order. unfog SHALL depend on the protocol crates directly, on no aggregator. `idna_adapter` SHALL be pinned to 1.0.0, so a host is ASCII: a CalDAV `server` or `home` with a non-ASCII host SHALL be refused naming its Punycode form. `cargo deny check` SHALL pass over the release targets deny.toml lists.

### Requirement: Every backend builds alone

`cargo clippy --all-targets -- -D warnings` and `cargo test` SHALL pass with the default features; with `--all-features`; with a TLS provider alone, the build with no backend; with `rustls-ring` and each of `caldav`, `vdir` and `pimdir` alone; with `native-tls,caldav` and `rustls-aws,caldav`; and with `rustls-ring,vdir,pimdir`, checked by the `features` job of .github/workflows/tests.yml, which SHALL also check that the pimdir build carries io-pimdir's `client` and `calendar` and not its `indexer`. Code some backends alone use SHALL be gated on the item, with no `cfg(not(...))` twin.

### Requirement: The unit tests open no socket

`cargo test --bins`, the tests a package build runs, SHALL bind and connect nothing, loopback included: a network exchange is tested over a scripted stream, and a test needing a real socket lives under tests/.

### Requirement: The sample ships beside the binary

The Nix package SHALL install config.sample.toml as share/doc/unfog/config.sample.toml, the release archives SHALL carry it, and install.sh SHALL copy it under its prefix, so the welcome copies it rather than downloading it.

### Requirement: Live provider suites

The binary SHALL carry one ignored integration suite per provider storing to-dos or time entries (tests/fastmail.rs, tests/google.rs), each with an `anonymous` module touching no account and a `credentialed` one reading its secrets from `UNFOG_`-prefixed variables, run weekly and by hand, never on push. A test needing a tasklist SHALL find a long-lived one named `pimalaya-live-unfog-<purpose>`, create it only when absent, never delete it, and clear the tasks it owns at its start and end. No assertion SHALL print a secret or a task's value.

## MODIFIED Requirements

**spec/time.md, step 3**

### Requirement: Time entries

A time entry SHALL be a VEVENT tied to its task by `RELATED-TO` the task's `UID` (the default `PARENT` relation), carrying `UID`, `DTSTAMP`, `DTSTART`, the task's `SUMMARY` and `TRANSP:TRANSPARENT`, its times in UTC. It is finished when it carries an end, a `DURATION` being one as a `DTEND` is, and a start when it carries none (see Starts and stops are appended). unfog SHALL write no VJOURNAL.

When reading, a VEVENT SHALL be an entry when it carries `TRANSP:TRANSPARENT` and a `RELATED-TO` naming a task of the scope; every other component, a VJOURNAL included, SHALL count nothing and be left alone, never rewritten. Times SHALL be read in their `TZID` zone, else the local one.

`time.collection` SHOULD name a calendar of its own, holding nothing but time entries.

#### Scenario: A meeting is not an entry
- GIVEN `time.collection` holding a one-hour meeting, `DTSTART`, `DURATION:PT1H` and `RELATED-TO:agenda-doc-42`, opaque
- WHEN `unfog task status` then `unfog worktime` run
- THEN nothing runs, the meeting counts nothing, and its bytes are as they were

#### Scenario: A journal is not an entry
- GIVEN `time.collection` holding a VJOURNAL related to task A, `DTSTART` 09:00 and `CATEGORIES:start`
- WHEN `unfog task status` then `unfog worktime` run
- THEN nothing runs, A counts no time, and the VJOURNAL's bytes are as they were

### Requirement: One running entry

`unfog task start <TASK>` SHALL stop every running start of every account first, as `task stop` does, start nothing when one of those stops fails, and refuse a task already running. `unfog task stop` SHALL stop every running start, `unfog task stop <TASK>` that task's alone, failing when it does not run. `unfog task status` SHALL list the running starts and since when. One machine therefore runs one timer at a time; a sync MAY bring a second one another machine started, which the next start or stop closes.

#### Scenario: A start stops the running one
- GIVEN a start of task A at 09:00 with no finished entry, in another account
- WHEN `unfog task start B` runs at 10:00
- THEN A gains a finished entry from 09:00 to 10:00 in the `time.collection` of its account, and only B runs

### Requirement: Worktime

`unfog worktime` SHALL sum the finished entries of each account's `time.collection`, each once by `UID`, and each running start up to now; `--since` and `--until` (a day at local midnight or an RFC 3339 instant) SHALL cut entries to that span, and `--category` (repeated) keep the tasks carrying every category named. It SHALL report the time per task, per category (the reserved values aside, a task counting in each of its categories, categories compared after the Unicode default lowercase mapping and a trim, the first spelling met shown) and in total, in integer seconds under `--json`, `since` and `until` printed `null` when not given.

**spec/commands.md, steps 3, 5 and 6**

### Requirement: One component kind, VTODO

unfog SHALL read and write VTODO components (RFC 5545 3.6.2) for tasks. A task listing SHALL keep the VTODOs of a collection and drop every other component kind. unfog SHALL write a VEVENT only as a time entry (spec/time.md), never otherwise, and SHALL never write a VJOURNAL.

### Requirement: The command tree

The command tree SHALL be split into the `gtd` family (spec/gtd.md), the rest of the unified API (`tasklist`, `task` with its `start`, `stop` and `status`, `worktime`, `import`), the backend families (`caldav`, `vdir`, `pimdir`, each behind its own cargo feature), `repl` and `mcp`, and the meta commands (`account`, `completion`, `manual`, `json-schema`), in that order. Commands SHALL be singular, each plural a hidden alias. The family's verbs SHALL keep their one meaning (pimalaya-cli commands.md): `add` creates a task and `create` a tasklist, `task create` staying a hidden alias; `list` walks a collection; `tasklist update` changes a tasklist's name, description and colour. The `account` group SHALL carry `list`, `check` and `capability`. The `caldav` family SHALL name its collection commands as calendula's (`propfind` with `list` and `ls` hidden, `mkcalendar` with `create` hidden, `rmcol`). A concept one backend alone has SHALL live in that backend's family. There SHALL be no `migrate` command: an account keeps its entries in one place.

1.x's `context` SHALL have no command of its own: `gtd next --category` replaces it.

### Requirement: A source, the field flags and the composer stack

As it stands, `task add` standing for `task create`.

### Requirement: The output contract

Every command SHALL write its data and its errors to stdout, logs to stderr, the exit status telling a success (0), a failure (1), a refused command line (2) and a result short of a full success (3). `--json` SHALL switch every command to JSON with camelCase keys. A command returning data SHALL hand the printer a named `*Output` type, every one registered in the json-schema registry under its command path with an object root, a test asserting pimalaya-cli's registry check finds no command without a schema. The composer SHALL NOT be spawned under `--json`.

### Requirement: pimdir failures are coded

A failure io-pimdir reports SHALL carry the code io-pimdir gives it when it is one the family relays (the table of "A JSON error carries a stable code"), by the same spelling, through one table as calendula's `PIMDIR_CODES`, its message the store's own but for `store-version`. unfog SHALL open a store as a reader and a producer, and as its owner for `pimdir queue cancel` alone. No message SHALL advise deleting a store. A failure to open a store that exists SHALL say that deleting it loses the writes queued for its next sync, unless its database is another program's (`store-foreign`). A create whose `UID` a pimdir tasklist holds, as a live item or a pending create, SHALL be refused with `item-duplicate` before it is staged, and `import` SHALL count such a task as already there.

### Requirement: A queued write says so

Every task listed (a listing, a view, `task read`) SHALL carry `queued`: true for a pimdir create a sync has not applied yet, its `id` then `null`, false otherwise. This is unfog's one departure from the family, where a queued creation shows in `pimdir queue list` alone: a capture SHALL show in the Inbox at once. Every write's receipt (`task add`, `task update`, `task done`, `task undone`, `task delete`, `gtd capture`, `gtd clarify`, `tasklist` writes) SHALL carry `queued` on every backend, `true` when a sync engine applies the write later, and its text SHALL then say it is queued for the next sync. A create SHALL return as `id` the link id it staged, never a placeholder.

#### Scenario: A capture on pimdir
- GIVEN an account on the pimdir backend
- WHEN `unfog --json gtd capture Call Bob` runs
- THEN the receipt carries `id`, the link id, and `"queued":true`, and `unfog gtd inbox --json` lists the task with a `null` id and `queued: true`

**spec/backends.md, steps 2, 6 and 7**

### Requirement: Backends

The CalDAV, vdir and pimdir backends SHALL store a task's iCalendar bytes verbatim and return them verbatim, but for the `X-PIMDIR-` properties a pimdir write strips. The unified commands SHALL target the backend `-b/--backend` selects. Its default, `auto`, SHALL take the first configured backend in the order vdir, pimdir, CalDAV, and SHALL NOT fall through one the build leaves out: the command SHALL fail `backend-not-built`, naming the cargo feature bringing it back and the `--backend` reaching the first backend the build serves. A `--backend` naming a backend the build leaves out SHALL be refused by the command line.

### Requirement: pimdir writes hold the staging lock

A pimdir write carrying a body SHALL hand the body and the action naming it to one producer call (`PimdirProducer::enqueue_with_body`), which removes every `X-PIMDIR-` property (pimdir STORAGE §18), runs the capability gate once and, for an `add`, the duplicate check on the bytes in hand, then writes the body and appends the row in one transaction under the producer's staging lock (STORAGE §8): no collector unlinks a body before its row pins it, and a refused write leaves no body in objects/. The partial supports the enqueue answers SHALL each be logged as a warning.

The scenarios stay.

### Requirement: pimdir status shows parked writes

`unfog pimdir status` SHALL report, per tasklist of the account, how many items it holds, how many carry a local body, how many creates are queued and how many writes the store's owner parked, then list each parked write in the family's queue row shape, its `handle` beside its `row` and its tasklist as `collection`, then the refusals standing in those tasklists under `refused`, as calendula's `pimdir status`.

**spec/gtd.md, steps 2, 5 and 7**

### Requirement: The views span every account

As it stands, `migrate` leaving the verbs it names, but its last paragraph: an account that cannot be reached SHALL NOT fail a listing spanning several, which SHALL show what the others hold, name the account in its `errors` (commands, A listing names what it could not read) and exit 3. A verb writing one task SHALL fail when the task's account cannot be reached or when the task is not found and an account was unreached.

### Requirement: The views on each backend

As it stands, with three changes: the convention is cited as pimdir conventions/gtd.md §1; a verb editing a pending add SHALL be refused with the code `task-queued`; and the pimdir backend SHALL NOT offer as a tasklist a collection a source states `calendar.component.vtodo` `none` for.

### Requirement: Review

As it stands, `parked` printing each row in the family's queue row shape with its account.

**spec/config.md, steps 1, 2, 3 and 4**

### Requirement: Configuration

The configuration SHALL be `[accounts.<name>]` blocks, each carrying `default`, one block per backend (`vdir`, `pimdir`, `caldav`), `tasklist.default`, `task.composer`, `capture.tasklist`, `time.collection`, `time.account`, `tls` and `proxy`, the same keys settable at the top level and folded under the selected account, the account's own values overriding them field by field.

**spec/import.md, step 3**

### Requirement: The time entries of an import

`TaskStarted` and each `TaskStopped` closing it SHALL become one finished entry in the account's `time.collection` (spec/time.md): an event, `DTSTART` the start and `DTEND` the stop. A `TaskDid` or `TaskDeleted` closing a started task SHALL add the stop 1.x implied. A start the store never closes SHALL become a start, its task running as it did in 1.x. Each `UID` SHALL be the one `task start` and `task stop` mint (spec/time.md), and an entry the calendar already holds SHALL be skipped and counted, so an import run twice writes nothing the second time. A store holding a start, imported into an account naming no `time.collection`, SHALL be refused coded `time-collection-missing` before anything is written, tasks included.

#### Scenario: A worked task
- GIVEN a store where a task was started at 09:00Z and stopped at 10:00Z
- WHEN it is imported into an account naming a `time.collection`
- THEN that calendar holds one VEVENT from 09:00Z to 10:00Z related to the task's `UID`, and a second import adds none

#### Scenario: Time with nowhere to go
- GIVEN the same store and an account naming no `time.collection`
- WHEN it is imported
- THEN the import fails coded `time-collection-missing`, and no task is written

## REMOVED Requirements

### Requirement: Time strategies

spec/time.md, step 3. Replaced by "Entries live in the backends": the `journal` strategy goes with the VJOURNAL pair, the `local` one with the place it wrote (a directory, or the local time collection of a pimdir store written as its owner), and `event` is all that is left, so it needs no name.

### Requirement: Time migration

spec/time.md, step 3. `migrate` moved entries between the device and a calendar. With one place per account nothing is left to move, and no released 2.x wrote an entry anywhere.
