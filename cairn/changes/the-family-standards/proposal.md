---
cairn: change
id: the-family-standards
status: active
created: 2026-11-28
---

# unfog takes the family standards

The umbrella change that brings unfog 2 from its state of 2026-11-04 to a released member of the Pimalaya CLI family, as calendula, cardamum and comodoro did under the same id on 2026-11-12. It started on 2026-11-28 as time-entries-are-events, which is now its step 3.

## Why

unfog 2 stopped on 2026-11-04, and the family it was copied from kept moving without it (the owner's scope of 2026-11-14 left unfog, journal and alarmd for later):

- the wizards left;
- pimalaya-cli went from 0.2 to 0.8.1 and pimalaya-config from 0.2 to 0.6.0: typed outputs, receipts, item errors, exit statuses 2 and 3, the first-run welcome, the shared REPL and MCP server;
- the shared API became a capability union;
- pimdir froze at v1 with io-pimdir 1.0.0;
- neverest, cardamum, calendula and carillon released 1.0.0 beside himalaya 3.0.0 on 2026-11-26.

Where unfog stands at 116ec9f:

- **It does not build.** Cargo.toml path-pins io-pimdir to ../io-pimdir, now 1.0.0, against a `0.8` requirement (`failed to select a version for the requirement io-pimdir = "^0.8"`), beside four git pins.
- **Its toolkit no longer exists.** pimalaya-cli has since removed the `wizard`, `caldav` and `table` features and `printer::Message`, which unfog's wizard, tables and five receipts stand on.
- **A trial port measured the first layer of the break**: 42 errors in the code and 18 more in the tests (2026-11-28, `cargo check` on a scratch copy with every dependency at its target and the `wizard` feature removed).
  - pimalaya-cli: `table` in 10 files, `printer::Message` in 5, the `clap::commands` re-exports, the `Printer` trait's `event` and `out_bytes`.
  - pimalaya-config: `take_default_account` gone, `sample_url` and `accounts` owed, `take_account` answering a pair.
  - pimalaya-stream's `Tls.cert`, io-webdav's `CaldavItemListOk`, 13 zone conversions of jiff 1.
  - io-pimdir: only `enqueue_with_body_checked` and `PimdirAction`'s `resolves` and `if_match`; in the tests `capability::X_VTODO`, `PimdirStore::for_source` answering a `Result` and `PimdirPlacement.server_object_id`.
  - The pimdir port is small in code and large in meaning: storage-v1 refuses every store a draft wrote.
- **It is the family's only home for to-dos.** calendula serves events alone since 2026-11-25 (its log events-alone), and the journal CLI owns VJOURNAL.
- **Nothing released depends on 2.x.** The last release is 1.0.6 (Haskell, 2023-03-07), so every breaking change made before 2.0.0 is free and owes one migration guide, from v1 to v2. After 2.0.0 each one costs a major.
- **The repository is not the family's yet.** `origin` is still soywod/unfog, the Haskell sources sit at the root beside the crate, and the shared workflows of pimalaya/nix this repository already calls inherit secrets only the pimalaya organisation holds.

## What a member of the family is

Five things, each with its source of truth, so "aligned" can be checked rather than argued:

1. **The kit contract**: pimalaya-cli 0.8.1 cairn/spec (commands, error, output, terminal, repl, mcp, build) and pimalaya-config 0.6.0 cairn/spec (toml, sample, secret, command).
2. **Released dependencies**: every Pimalaya crate from crates.io at the version the siblings ship, no `[patch.crates-io]`.
3. **pimdir v1**: storage-v1.0.0, sync-v1.0.0 and search-v1.0.0 through io-pimdir 1.0.0, and pimdir conventions/gtd.md for the tasks.
4. **The repository of the siblings at 1.0.0**: calendula's and cardamum's cairn/spec/packaging.md, their tests/, workflows and documents, and pimalaya/.github GUIDELINES.md. Where GUIDELINES cli-003 to cli-007 still describe a wizard, the kit's welcome wins: their refactor is postponed since 2026-11-11.
5. **A release**: 2.0.0 published by the tag's CI, on pkg.pimalaya.org.

## What the existing gets wrong

Reversed by this change, each in the step named:

- **Two shapes for one time entry** (step 3). A VJOURNAL has no end (RFC 5545 §3.6.3), so the `journal` strategy pairs two items per entry, converts between shapes under suffixed `UID`s, and works on few servers. One shape stays: a VEVENT.
- **A second store beside the backends** (step 3). The `local` strategy keeps entries in a directory of its own, or in a collection of the pimdir store unfog writes as its owner, and `migrate` moves them to a calendar and back. No sibling keeps data outside its backends, and offline is what pimdir is for. Entries live in `time.collection` alone; `time.strategy`, `time.directory` and `migrate` go.
- **Receipts hiding `queued`** (step 5). a-queued-write-says-so-in-its-text (2026-10-30) dropped `queued` from the JSON "as cardamum and calendula do". The kit's receipt of 2026-11-03 prints it on every backend, and both siblings followed.
- **A parked row of its own shape** (step 7). `{row, tasklist, action, createdAt, error}` (2026-10-30) gives way to the family's queue row, and a parked write gains what it never had: a command cancelling it.
- **Codes by pass-through** (step 5). `ErrorCode::Pimdir(&'static str)`, untagged and behind `cfg`, types no schema and declares nothing in a build without pimdir, and the codes it names (`store-newer`, `store-stale`) left io-pimdir 1.0.0.
- **A dead account exiting 0** (step 5). A view missing an account warns on stderr and succeeds. In the family a result that is not a full success exits 3 and lists what failed in `errors`.
- **A least-common-denominator API** (step 6). "Only operations every backend serves identically" blocks every lossy backend to come. The capability union lets a backend say `none`.
- **A wizard and DNS discovery** (step 1), `UNFOG_CONFIG` and `:`-split paths, table presets and colours (step 4): gone from every sibling.
- **A shell and Python test harness** (step 10) on a machine and a CI that run the siblings' suites in Rust.
- **The first draft of this proposal** said to drop the journal before the port. A regression test must fail on the old code first, which needs a build: the port comes first.

Kept on purpose, where unfog differs from its siblings:

- **The views span every account.** GTD is one inbox, not one per server. The kit allows a binary covering several accounts.
- **A queued capture lists at once**, with a `null` id and `queued: true`, where the siblings show a queued creation in `pimdir queue list` alone: an Inbox hiding what was just captured breaks the method.
- **A task is named by its handle or a `UID` prefix**, and listings are sorted (open first, by due date), so they are not paged.
- **`task done`, `task undone`, the `gtd` family, `task start|stop|status`, `worktime` and `import`**: domain verbs with no family counterpart.
- **The one-`add` supersede** for a task filed into another tasklist (pimdir STORAGE §15.3, still stated in v1).

## The steps

Each step lands as its own change (proposal, delta, log) under the id given, taking its part of this change's delta.md, as calendula's did; this change closes last with the summary log. Steps 1 and 2 are verified together, the crate building again only at the end of step 2.

### 1. the-wizard-leaves

Owner decision of 2026-11-08, family-wide, and forced here: the kit features the wizard builds on are gone.

- src/wizard/ (7 files, 1,354 lines), `configure` and its `wizard` alias, the `wizard` cargo feature, the `cfg(not)` stub of `offer_configuration`.
- `AccountConfig::render` and every `Serialize` derive of a configuration type, the `unfog-configure` schema.
- io-pim-discovery whole, with `caldav.discover`: `caldav.server` probes .well-known/caldav itself, as calendula's.
- A bare `unfog` prints the help.

### 2. published-dependencies

| Dependency | At 116ec9f | Target |
| --- | --- | --- |
| pimalaya-cli | 0.2, git 55b6693 (`terminal`, `table`, `prompt`, `wizard`, `caldav`, `spinner`) | 0.8.1 (`terminal`, `prompt`; `repl` and `mcp` at step 8) |
| pimalaya-config | 0.2.1 | 0.6.0 |
| pimalaya-stream | 0.3 | 0.4.1 |
| io-pimdir | 0.8, path ../io-pimdir | 1.0.0 (`client`, `calendar`) |
| io-webdav | 0.7 (`client`) | 0.14.0 (`std`) |
| io-http | 0.6, git e181530 | 0.9 |
| io-vdir | 0.2 | 0.3 |
| ical-rs | 0.6, git 99b9273 | 0.7.3 |
| mime-rs | 0.0.1, git d7ea032 | 0.2.1 |
| jiff | 0.2 | 1 |
| io-pim-discovery | 0.8 | removed (step 1) |
| chrono | 0.4, two uses | removed, jiff instead |
| crossterm | 0.29, the colour keys | removed |
| shellexpand, humansize, unicode-width | no use outside the wizard | removed |
| simd-cpu, base64-codec, idna_adapter | absent | 0.1, 0.1, `=1.0.0` |

Third-party crates take the versions calendula's Cargo.lock resolves. Behaviour stays as it is except what a dependency forces, each forced change named in the step's log. Known today:

- **The store is storage-v1.** A store any io-pimdir 0.x wrote is refused `store-version` and never migrated; `store-newer`, `store-stale` and `store-older` leave the vocabulary.
- **Bodies are queued through `PimdirProducer::enqueue_with_body`**, which strips every `X-PIMDIR-` property (STORAGE §18): unfog asks a performer for nothing, and a source may be a file written elsewhere.
- **A tasklist is refused by `calendar.component.vtodo`**, the capability that replaced `x-vtodo`.
- **Lists print as borderless columns**, `table.*` and every colour key having nothing left to configure.
- **Accounts resolve through `TomlConfig::load` and `take_account`**, with pimalaya-config's typed errors.

Done when `cargo test --all-features` and `cargo clippy --all-targets -- -D warnings` pass on crates.io dependencies alone.

### 3. time-entries-are-events

- **One shape**: a time entry is a finished, transparent VEVENT tied to its task by `RELATED-TO`. A VJOURNAL is no entry and is never rewritten.
- **One place**: the calendar `time.collection` names, on the account's backend or on `time.account`'s. No entry lives outside a backend: `time.strategy`, `time.directory`, the local time collection of the pimdir store and `migrate` go. Tracking time with no calendar named fails `time-collection-missing`.
- **Offline is pimdir's**: there the calendar is one a source syncs, and a stop is one queued `add`. unfog takes no owner role to write an entry.
- **No timer** (D7): `task start` adds a start, an event without an end, and `task stop` adds the finished entry beside it; what runs is read from them, as 1.x read it from its log. Nothing is edited, so a stop on pimdir needs no sync to have applied its start. A closed start is removed once both are live.
- **Import**: each 1.x start and stop becomes one event; a store holding time is refused when no calendar is named.
- **No migration**: no released 2.x wrote an entry anywhere, and 1.x kept its starts and stops in its own log, which `import` reads.

### 4. the-configuration-follows-the-family

- **Path**: `-c` alone names the configuration, once per file, with no `UNFOG_CONFIG` and no delimiter.
- **Strictness**: `deny_unknown_fields` at every level, top and account blocks included, the block of a backend the build leaves out loading unread.
- **First run**: a missing configuration meets a person with the kit's welcome and a script with a coded failure; unfog never writes one.
- **Accounts**: refusals coded `account-missing`, `account-default-missing` and `account-default-several`.
- **Keys**: calendula's spelling where they mean the same: `vdir.root` for `vdir.home-dir`, `caldav.server` or `caldav.home`, credentials under `auth`, `tls`, `proxy` and `alpn` per account and per backend.
- **Kept**: `tasklist.default`, `task.composer`, `capture.tasklist`, `time.collection`, `time.account`.

### 5. the-outputs-follow-the-family

- **Exit statuses**: `pimalaya_cli::clap::parse`; 1 with the failure object, 2 for a refused command line (`usage-invalid`), 3 for a result short of a full success.
- **Shapes**: every key printed, `null` when absent; the account row, the checked account and its backend rows (`code` and `tls` included) from the kit's types; a tasklist row as `{id, name, description, color, default}`; receipts as `{id, queued}` on every backend, a queued create's `id` its link id; iCalendar content as a string beside `encoding`.
- **Item errors**: every failed item in one `errors` list, exit 3. An account a view could not reach is one, tagged `kind: "unreached"` with its `account`, replacing `unreached` and the exit 0.
- **Text**: `Columns`, `Fields` and `Listing`, item errors last, every text a server or a file provides defused.
- **Codes**: the nouns are `task` and `tasklist` (`task-not-found`, `tasklist-duplicate`, `tasklist-default-missing`, `task-queued` for `item-queued`), `item-duplicate` shared, io-pimdir's codes relayed through Himalaya's table less `tag-refused`, every code declared in every build.
- **Registry**: `registry.check` over the command tree in the tests, `unfog-error` and `unfog-item-error`.

### 6. the-verbs-are-the-familys

- **Verbs**: `task add` creates a task, `create` staying a hidden alias; `tasklist create` keeps its verb, and `tasklist update` joins it (name, description, colour), as `calendar update`.
- **Union**: the shared API becomes the unified API. src/capability.rs declares a level per backend and capability (`full`, `partial`, `server`, `none`), and an unserved verb fails `capability-missing` before anything connects.
- **Reporting**: `account capability` prints the table, and the help of each unified command names what each backend serves.
- **Selection**: `-b auto` takes the first configured backend in the order vdir, pimdir, CalDAV and never falls through one the build leaves out (`backend-not-built`).
- **Names**: a capability is named after its command and flag (`task.add`, `task.update.category`, `gtd.clarify`), so a backend holding no categories will declare the GTD verbs `none` instead of losing the state.

### 7. pimdir-reads-and-retracts-its-queue

`pimdir queue list|show|cancel` as Himalaya's, cardamum's and calendula's, the row in the family's shape with `summary` as its label, `-l/--tasklist` narrowing. `pimdir status` prints each parked row's handle and its tasklist as `collection`, and lists the refusals standing. `gtd review` keeps its `parked` list, in that row shape. unfog takes the owner role for one thing only: `queue cancel`.

### 8. the-shared-repl-and-mcp

`unfog repl` and `unfog mcp` on pimalaya-cli's shared core, with the new capabilities spec/repl.md and spec/mcp.md.

- **Session**: the command tree over the scope `-a` and `-b` select, refusing by name what cannot finish inside it: `repl`, `mcp`, the composer, the interactive `gtd clarify`, `import`, anything reading stdin (`stdin-taken`).
- **Tools**: the unified commands, following the capabilities, none reading a local file.
- **Gates**: reads open, writes behind `--allow-write`, a write to a task naming an `ATTENDEE` behind `--allow-send` (`sending-closed`).

### 9. the-sample-is-tested-and-shipped

config.sample.toml on Himalaya's shape (one `[accounts.example]`, dotted keys, every line commented but `default = true`, one tab-aligned note per key, `exit 127` placeholders), parsed variant by variant by the test suite, installed as share/doc/unfog/config.sample.toml by package.nix, the release archives and install.sh, where the welcome finds it.

### 10. every-feature-set-builds-clean

- **Manifest**: every dependency with `default-features = false` and the features unfog uses, alphabetical, no comment in a dependency section, `idna_adapter` pinned to 1.0.0 and a non-ASCII host refused naming its Punycode form.
- **deny.toml**: the eleven release targets, the licences the tree carries, `cargo deny check` clean; the chrono advisory ignore leaves with chrono.
- **CI**: the `features` job of calendula's tests.yml: clippy `-D warnings` and the tests over the default features, `--all-features`, no backend, each backend alone, the other TLS providers beside CalDAV, the two local backends together, and the check that the pimdir build carries io-pimdir's `client` and `calendar` without `indexer`. shell.nix gains OpenSSL.
- **Tests**: the unit tests open no socket (a scripted stream, as calendula's src/script.rs). The binary's contract is tested in Rust under tests/ (exit.rs, first_run.rs, account.rs, capability.rs, help.rs, docs.rs, write.rs, pimdir_queue.rs, repl.rs, mcp.rs, proxy.rs). tests/pimdir-path.sh and tests/radicale.sh are ported or retired case by case, none dropped unported.

### 11. live-provider-tests

One ignored suite per provider, `anonymous` and `credentialed` modules, weekly and by hand, never on push.

- **tests/fastmail.rs**: CalDAV, the one test provider storing to-dos.
- **tests/google.rs**: the to-do refused as "takes no tasks", a time entry in a secondary calendar and whether its `RELATED-TO` comes back, the move falling back from 404. These are the cases of provider-tests-google, which folds in.
- **Microsoft**: no suite until microsoft-todo.
- **The old harness**: the cases of tests/caldav.rs move there; tests/live.sh and tests/live-guard.py retire only once every case they guarded runs on long-lived scratch tasklists named `pimalaya-live-unfog-<purpose>`.
- Live runs touch the test accounts alone, each with the owner's go.

### 12. the-repository-follows-the-family

- **Owner, deferred on 2026-11-28**: either this repository is transferred to the pimalaya organisation, the Haskell generation (bin/, lib/, test/, package.yaml, Setup.hs, stack.yaml, stack.yaml.lock, LICENSE, .github/workflows/deployment.yaml) kept on a `1.x` branch and removed from master, or the crate starts a repository of its own, the two generations sharing nothing. Work continues here until the owner rules, and nothing of the Haskell generation is touched before.
- **Documents**: README on Ortie's shape with tests/docs.rs, CHANGELOG netted against 1.0.6, MIGRATION.md "From v1 to v2", SECURITY.md (2.x supported), CONTRIBUTING.md (the differences alone), CLAUDE.md, AGENTS.md as calendula's, the src/main.rs header.
- **Packaging**: install.sh as the siblings' POSIX one, the sample in package.nix, release-on-demand's `os` default.
- **Cairn**: landed changes to changes/archive/; every reference to the retired pimdir GUIDE.md §17 and §18 repointed to conventions/gtd.md §1 and §2, every STORAGE section number checked against v1.
- **Audit**: the GUIDELINES conformance table over every scope, one row per rule, attached to the log.

### 13. release-polish

Owner's: the bump to 2.0.0, `build: prepare v2.0.0`, the commit pushed and its CI green (release-on-demand included) before the signed tag, the tag's CI publishing to crates.io and GitHub, then the packages hub, the Homebrew tap, nixpkgs and home-manager. The package.nix hashes are filled from the tag. the-rust-crate-is-releasable closes as superseded, its open boxes carried here.

## Decisions

Confirmed by the owner on 2026-11-28:

- **D1**, widened by the owner: not only `time.strategy` goes, the device as a place for entries goes with it. Everything unfog keeps is in a backend, as its siblings' data is, and pimdir is the answer to offline. The first proposal only folded `local` and `event` into `time.collection` being set or not.
- **D2** a queued capture keeps listing with a `null` id. No sibling lists a queued creation: himalaya's backends.md forbids projecting one as an envelope and points at `pimdir queue list`, a cardamum card lists once a sync applied its create, calendula lists no pending add. The exception rests on the method (a capture belongs in the Inbox at once, as the Android app shows it) and uses the encoding himalaya's log of 2026-08-27 reserved for it.
- **D3** an unreached account makes a view exit 3, where it exits 0 today.
- **D4** `tasklist update` added; lists stay unpaged; the `caldav` family keeps its collection commands under calendula's names (`propfind` with `list` and `ls` hidden, `mkcalendar` with `create` hidden, `rmcol`, `delete` being an item's deletion there), the `vdir` family as it is.
- **D5** chrono replaced by jiff.
- **D6** `task-queued` for `item-queued`, the code refusing a write to a task D2 lists before its sync. pimalaya-cli's error.md still gives calendars the noun `item`, but calendula renamed its `item-*` codes `event-*` on 2026-11-25 and step 5 adds `task-not-found` and its kin. The same code raised for a queued time entry (src/time/entry.rs) goes at step 3, no entry being edited any more.

- **D7** no timer is kept anywhere: a start and a stop are two appended events and what runs is read from them, as 1.x's event log did. It answers what a state file and an edited running event each got wrong: nothing lives outside the backend, the timer shows on every machine, and nothing is edited, so a stop on pimdir never meets a queued create it cannot update.

Written under D7 and not ruled on by the owner, to confirm or strike:

- **The stop carries the whole span.** It is a finished event (`DTSTART` the start's, `DTEND` the stop), not a bare instant. A calendar shows the hour worked as a block, `worktime` sums finished events alone, and a start is closed by the entry sharing its task and `DTSTART`, with no pairing in time order and its orphans, the weak point of the journal pair.
- **A closed start is swept.** It says nothing its finished entry does not, and would show as an instant beside every block. `task start` and `task stop` remove it once both are live items, and only one whose `UID` unfog minted.
- **The cost.** `task status` reads `time.collection` on its backend, a request on CalDAV where a local read answered before.

Deferred by the owner on 2026-11-28: the repository (step 12).

## Out

- **New backends**: microsoft-todo and google-tasks stay active and build on step 6. io-msgraph 0.11.1 and io-gtasks 0.3.0 both project a task onto a VTODO; Google Tasks holds no category, so its GTD verbs will be `none`.
- **Projects as parent to-dos**: a gtd-draft-07 of pimdir conventions/gtd.md §1, shared with the Android app.
- **conventions/gtd.md §2** still words what unfog stops doing (the Journal shape, the local time collection, a stop editing its running entry). unfog is its only reader, the Android app's specs naming no time entry: the same gtd-draft-07 rewords it.
- **`task search`, `pimdir search` and `pimdir count`**: io-pimdir's `search` feature, as calendula's `event search`.
- **Raw protocol commands** (`caldav get|put|report|proppatch`, `vdir item`): calendula's reach any component today.
- **A time entry whose server drops `RELATED-TO`** is lost to `worktime`. Step 11's Google case decides whether `task stop` must read its write back; until then config.sample.toml stops suggesting a Google or Microsoft calendar for `time.account`.
- **Time entries through the Google Calendar and Graph APIs**, which keep the link in a hidden property: calendar backends of their own.
- **Paging**, nixpkgs and home-manager reviews, the blog post.

## Notes

- The trial port lives in the session scratchpad and may vanish; its manifest is the table of step 2, and `cargo check --bins --tests` reproduces the counts.
- The crates.io name `unfog` is to be checked by the owner before the tag.
- Sibling references: calendula cairn/log 2026-11-12-the-family-standards, 2026-11-12-the-wizard-leaves, 2026-11-15-the-verbs-are-the-familys, 2026-11-15-the-codes-follow-the-family, 2026-11-25-events-alone, 2026-11-25-config-sample-on-himalayas-shape, 2026-11-26-io-pimdir-1-0 and 2026-11-26-the-unit-tests-need-no-network.
