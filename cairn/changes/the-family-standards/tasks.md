---
cairn: tasks
change: the-family-standards
---

# Tasks

Each numbered step opens its own change folder when it starts (proposal, tasks, the part of this delta.md that is its own) and logs under its own id. A box here is ticked when that change lands.

## Before anything

- [x] (owner) D1 to D6 confirmed, D1 widened to no entry outside the backends (2026-11-28)
- [x] (owner) D7: no timer kept, starts and stops appended and the state read from them (2026-11-28)
- [x] The two details written under D7 (the stop carrying the whole span, the sweep of closed starts) taken as written, the owner having ruled on neither (journal, 00:00)
- [ ] (owner, deferred 2026-11-28) This repository transferred with the Haskell generation on a `1.x` branch, or a repository of its own: needed before step 12
- [ ] (owner) A copy of a real 1.x store for the `import` check rust-rewrite left open: needed before step 13

## 1. the-wizard-leaves

- [x] src/wizard/ removed, with `configure`, its `wizard` alias and the `wizard` cargo feature
- [x] src/cli.rs: both `offer_configuration` and `load_config`'s prompt removed, a bare `unfog` printing the help
- [x] src/config.rs: `AccountConfig::render`, `is_default`, every `Serialize` derive and `skip_serializing_if` of a configuration type removed
- [x] io-pim-discovery removed; `caldav.discover` removed, src/caldav/client.rs on calendula's two routes (`server` probing .well-known/caldav, `home`)
- [x] src/json_schema.rs: `unfog-configure` removed
- [x] spec/config.md and spec/commands.md: the wizard sentences removed

## 2. published-dependencies

- [x] Cargo.toml: the targets of the proposal's table, `[patch.crates-io]` removed, Cargo.lock regenerated
- [x] pimalaya-cli: `table` to `columns`, `fields` and `listing` (10 files), `printer::Message` to typed receipts (src/caldav/create.rs, delete.rs, src/vdir/create.rs, delete.rs, rename.rs), the commands imported at their defining modules, the test printers given `event` and `out_bytes`
- [x] pimalaya-config: `TomlConfig` with `sample_url` and `accounts`, `Config::load` and `take_account` at their seven call sites (src/cli.rs, src/scope.rs, src/account/check.rs, src/caldav/client.rs, src/vdir/client.rs, src/pimdir/backend.rs)
- [x] `table.*`, `account.list.*` and every `*-color` key removed from src/config.rs, crossterm removed
- [x] pimalaya-stream 0.4.1 (`Tls`), io-webdav 0.14.0 (`CaldavItemListOk`), io-http 0.9, io-vdir 0.3, ical-rs 0.7.3, mime-rs 0.2.1 with `SimdCpu::install_detected` in `main`
- [x] jiff 1: the 13 zone conversions; chrono's two uses (src/shared/ical.rs, src/shared/task/list.rs) on jiff, chrono removed
- [x] io-pimdir 1.0.0: `stage` on `enqueue_with_body`, `PimdirAction`'s `resolves` and `if_match`, `calendar.component.vtodo` for `x-vtodo`, the tests' `for_source` and `PimdirPlacement.server_object_id`
- [x] A store of a draft refused `store-version`, test writing `store_meta` through SQLite as calendula's `a_store_calendula_cannot_open_carries_its_code`; `store-newer`, `store-stale`, `store-older` gone from src/error.rs and the specs
- [x] `cargo fmt`, `cargo test --all-features`, `cargo clippy --all-targets -- -D warnings` green; the log names every forced behaviour change

## 3. time-entries-are-events

- [x] Tests first, red on the code of step 2: a VJOURNAL related to a task with `CATEGORIES:start` counts nothing in `worktime` and keeps its bytes; `time.strategy` and `time.directory` fail the load as unknown fields; `task start` with no `time.collection` fails `time-collection-missing`; a start then a stop on pimdir with no sync between queue two adds, nothing running and the time counted, the store never opened as its owner; a stop repeated after a crash leaves one finished entry; a closed start is swept only once both are live
- [x] src/time/entry.rs: two readings of one VEVENT, a start (no end) and a finished entry, a start closed by the entry sharing its task and `DTSTART`; the VJOURNAL marks, their pairing in time order and the `item-queued` refusal removed
- [x] src/config.rs: `TimeStrategy`, `time.strategy` and `time.directory` removed
- [x] src/time/place.rs: the local places removed (the vdir directory, the local time collection and its owner writes through `PimdirStore::open_current`), a place being an account's `time.collection`
- [x] src/time/track.rs, mod.rs: `task start` adds a start, `task stop` adds the finished entry and edits nothing, the two `UID`s minted from the task's and the start, `item-duplicate` read as done, the sweep of closed starts
- [x] src/time/migrate.rs removed, with the `migrate` command and the `unfog-migrate` schema
- [x] src/time/worktime.rs: the finished entries of each account's `time.collection` and each running start up to now
- [x] src/import.rs: starts and stops become finished events in `time.collection`, an unclosed start a start, a store holding time refused when no calendar is named
- [x] Journal, local-place and migration cases removed from src/time/tests.rs, tests/caldav.rs and src/import.rs
- [x] config.sample.toml, README, CHANGELOG (`migrate` and the strategies netted out); spec/time.md, spec/commands.md, spec/config.md, spec/gtd.md and spec/import.md folded

## 4. the-configuration-follows-the-family

- [x] `ConfigFlags` for `-c`; `UNFOG_CONFIG` and the `:` delimiter removed
- [x] `deny_unknown_fields` on `Config` and `AccountConfig`; the block of a backend left out of the build loads unread
- [x] The welcome in `main` on `ConfigMissingError` (`welcome::is_wanted`, `shipped_sample`), `meet_bare_invocation` for a bare run
- [x] `vdir.root`; the `caldav` block, `tls`, `proxy` and `alpn` copied from calendula's src/config.rs with their tests
- [x] `pimdir.account` refusals coded `store-account-ambiguous` and `store-account-unknown`
- [x] tests/first_run.rs; spec/config.md rewritten from the delta

## 5. the-outputs-follow-the-family

- [x] `pimalaya_cli::clap::parse`, the bare `--json` refusal, exit statuses 2 and 3 with tests/exit.rs
- [x] src/error.rs: the code table of the delta, every variant in every build, `PIMDIR_CODES` and `ErrorCode::of_pimdir` as calendula's src/pimdir/client.rs
- [x] `account list` and `account check` on the kit's `account` types (`notBuilt`, `code`, `tls`), a failed check exiting 3
- [x] Tasklist rows, receipts with `queued`, `encoding` beside raw iCalendar, no `skip_serializing_if` on an output
- [x] `errors` on every listing and view, `unreached` and its stderr warning replaced, src/scope.rs
- [x] Text through `Columns`, `Fields`, `ItemErrors` and `sanitize`; `Listing`'s `Account:` header not taken (journal)
- [x] `registry.check` test, `unfog-item-error`; tests/exit.rs, tests/codes.rs, tests/output.rs in place of tests/account.rs and tests/write.rs (journal)
- [ ] A CalDAV listing truncated or holding unreadable items as item errors, not warnings: parked (journal)

## 6. the-verbs-are-the-familys

- [x] `task add` with `create` hidden; `tasklist update` on the three backends; `caldav propfind`, `mkcalendar` and `rmcol`
- [x] src/capability.rs: the registry, `capability-missing` before connecting, `account capability`, the `Backends:` help footer
- [x] src/backend.rs: `auto` never falling through, `backend-not-built`, a `--backend` the build leaves out refused by the command line
- [x] "shared API" renamed "unified API" in the code, the help and the specs
- [x] tests/capability.rs (the footer test in it, no tests/help.rs: journal), tests/backend.rs, tests/tasklist.rs

## 7. pimdir-reads-and-retracts-its-queue

- [x] `pimdir queue list|show|cancel` copied from calendula's src/pimdir, the label `summary`, `-l/--tasklist`
- [x] `pimdir status`: handles, `collection`, `refused`; `ParkedAction` replaced by the family row, in `gtd review` too
- [x] tests/pimdir_queue.rs

## 8. the-shared-repl-and-mcp

- [x] pimalaya-cli `repl` and `mcp` features; src/repl.rs, src/mcp.rs on calendula's, no src/session.rs (journal)
- [x] The refusals by name, `stdin-taken`, `sending-closed`; the tool list following src/capability.rs
- [x] spec/repl.md, spec/mcp.md; tests/repl.rs, tests/mcp.rs

## 9. the-sample-is-tested-and-shipped

- [x] config.sample.toml on Himalaya's shape
- [x] `the_sample_configuration_parses_with_each_variant`
- [x] package.nix and install.sh install share/doc/unfog/config.sample.toml

## 10. every-feature-set-builds-clean

- [x] Cargo.toml: every dependency with `default-features = false` and named features, alphabetical; `idna_adapter` pinned, the non-ASCII host refusal
- [x] deny.toml: `[graph]` targets, licences trimmed, `cargo deny check` clean
- [x] .github/workflows/tests.yml: the `features` job; shell.nix with OpenSSL
- [x] Unit tests opening no socket (checked under `unshare -rn`), the socket one in tests/scope.rs (no tests/proxy.rs: journal)
- [x] Feature gates on items alone, the configuration's `IgnoredAny` twins kept (journal)
- [x] tests/docs.rs (landed with step 12); tests/pimdir-path.sh and tests/radicale.sh kept (journal)
- [x] spec/packaging.md from the delta

## 11. live-provider-tests

- [ ] tests/fastmail.rs written (credentialed checked on Radicale, journal); tests/google.rs and the cases of tests/caldav.rs and of provider-tests-google left
- [x] The `live` job of tests.yml, weekly and by hand
- [ ] (owner) the go for each live run, on the Fastmail and Google test accounts alone
- [ ] tests/live.sh and tests/live-guard.py removed once every case runs in Rust; provider-tests-google closed

## 12. the-repository-follows-the-family

- [ ] Haskell files removed from master once the `1.x` branch holds them, the Haskell and Python lines of .gitignore with them; AGENTS.md's "Two generations" section removed, CLAUDE.md added
- [x] README, CHANGELOG, MIGRATION.md, SECURITY.md, CONTRIBUTING.md, CLAUDE.md, the src/main.rs header
- [x] install.sh, package.nix, release-on-demand.yml
- [x] Landed changes moved to cairn/changes/archive/; GUIDE.md references repointed, STORAGE section numbers checked against v1
- [ ] GUIDELINES conformance table, every scope, attached to the log

## 13. release-polish

- [ ] the-rust-crate-is-releasable closed as superseded
- [ ] (owner) crates.io name `unfog` checked
- [ ] (owner) `build: prepare v2.0.0`, pushed, CI and release-on-demand green on that commit
- [ ] (owner) signed tag `v2.0.0`, the tag's CI publishing; package.nix hashes filled from the tag
- [ ] (owner) packages hub, Homebrew tap, nixpkgs, home-manager

## Closing

- [ ] Summary log 2026-MM-DD-the-family-standards.md listing each step's commit, `status: landed`
