# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

Unfog 2 is a rewrite in Rust. Tasks are no longer kept in 1.x's own event log but as plain iCalendar tasks (VTODO) wherever an account keeps them, so other clients read and write the same tasks; `import` brings a 1.x store over.

### Added

- Added the CalDAV backend (`caldav` cargo feature): tasks in any calendar taking VTODO, its home set found from a configured server, probed at `.well-known/caldav`, or named outright.
- Added the vdir backend (`vdir` cargo feature): tasks as `.ics` files, one directory per tasklist.
- Added the pimdir backend (`pimdir` cargo feature): tasks in a local pimdir store (storage-v1) a sync engine (neverest) fills. A write is queued for the next sync and its text says so, a queued create lists at once with a `null` id and `queued: true` and is edited once a sync applied it, a create of a `UID` the store holds is refused and leaves nothing behind, an edit names the body it read so the sync parks it rather than overwrite a change that landed since, and a body is staged by the store's producer under its staging lock.
- Added the multi-account TOML configuration, every key checked, the blocks of a backend the build leaves out read as not built, `-c` naming one file per flag, `tls`, `proxy` and `alpn` per account and per backend, and `pimdir.account` naming the account a store shared by several accounts is read as.
- Added the first-run welcome: a missing configuration shows how to create it from the shipped sample.
- Added `account list` and `account check`.
- Added `tasklist list`, `tasklist create` and `tasklist delete`.
- Added `task list`, with `--status`, `--due-before` and `--category`.
- Added `task read`, with `--raw` for the stored bytes.
- Added `task create` and `task update`, stacking an iCalendar source, the field flags and the composer (`-i`); a write keeps every line it does not name.
- Added the field flags `--summary`, `--description`, `--start`, `--due`, `--status`, `--priority`, `--category`, `--parent` and `--url`.
- Added `--alarm` and `--no-alarm`.
- Added `task done`, `task undone` and `task delete`, gated on the version read.
- Added the `gtd` family over three reserved categories (`inbox`, `waiting`, `someday`), the convention the Pimalaya app shares: `capture`, `inbox`, `next`, `waiting`, `someday`, `clarify` and `review`, across every configured account.
- Added `gtd capture` from a piped mail, its subject the summary and its Message-ID an `ATTACH:mid:` link.
- Added `gtd clarify --parent`, `--priority`, `--contact`, `--to` and `--to-account`.
- Added `gtd review`'s long waits and, on pimdir, the waiting tasks whose mail got a reply and the writes the sync parked.
- Added time entries in the calendar `time.collection` names, in another account's with `time.account`: a start is a VEVENT without an end, a stop the finished one beside it, so what runs is read from them and nothing is edited.
- Added `import` of a 1.x store: its projects become categories, its starts and stops time entries.
- Added the backend families: `caldav discover|propfind|mkcalendar|rmcol`, each named after its method, `vdir list|create|rename|delete`, `pimdir status`.
- Added the parked writes to `pimdir status`, counted per calendar and listed with why.
- Added a stable error `code` to the `--json` output, a pimdir failure carrying the code the store gives it, and `json-schema`.
- Added the family's exit statuses: 2 for a refused command line (the `usage-invalid` failure object under `--json`), 3 for a partial outcome (a failed `account check`, a listing leaving an account out).
- Added the TLS a CalDAV account is configured with to its `account check` row.
- Added `tasklist update`, changing a tasklist's name, description or colour on vdir and CalDAV, an empty value clearing one; a pimdir store refuses it, as it refuses `tasklist create` and `delete`, now coded `unsupported`.
- Added the `backend-not-built` refusal: `-b auto` stops on the block of a backend the build leaves out rather than passing it over, naming the cargo feature and the account's built backend, an account of a listing spanning several kept as an item error; `-b` lists every backend unfog knows and refuses one the build leaves out naming its feature.
- Added the capability tables: each backend declares its level (`full`, `partial`, `server`, `none`) for every capability of the unified API, a verb it does not serve refused coded `capability-missing` before anything connects, `account capability` listing them and the help of each unified leaf ending on a `Backends:` footer.
- Added the `features` CI job: clippy and the tests over the default features, `--all-features`, no backend, each backend alone, the other TLS providers beside CalDAV and the two local backends together.
- Added config.sample.toml on the family's shape, every line commented but `default = true`, tested variant by variant, and shipped as share/doc/unfog/config.sample.toml by the Nix package, the release archives and install.sh, where the welcome finds it.
- Added `pimdir queue list|show|cancel`, as calendula's: every queued and parked row of the account's tasklists by its handle, where one stands, and the one way to retract a queued write before the sync applies it; `pimdir status` and `gtd review` print each parked write in the family's row, `pimdir status` the refusals standing on a task too.
- Added `repl`, a session running unfog's commands line by line over one account and one `--backend`, and `mcp`, a Model Context Protocol server exposing the unified API as tools, the writes under `--allow-write` and a write touching a task naming an `ATTENDEE` under `--allow-send` as well; inside either, a command reading stdin, the composer and the interactive clarification are refused `stdin-taken`, and in `mcp` a source is never read as a local path.
- Added `completion` and `manual`.

### Changed

- Changed the license from BSD-3-Clause to MIT OR Apache-2.0.
- **BREAKING**: Changed the store: tasks live in a CalDAV calendar, a vdir directory or a pimdir store, no longer in 1.x's event log; `import` reads that log.
- **BREAKING**: Changed the commands to singular families: `add` is `task add` (`task create` a hidden alias) or `gtd capture`, `edit` is `task update`, `info` is `task read`, `do` is `task done`, `del` is `task delete`, `list` is `task list`.
- **BREAKING**: Changed `start`, `stop` and `status` to `task start`, `task stop` and `task status`, spanning every account.
- **BREAKING**: Changed `context` to `gtd next --category`.
- **BREAKING**: Changed a project to a plain category.
- Changed a task id to a handle or a `UID` prefix, the short id a listing prints telling apart every task of every account.
- **BREAKING**: Changed the JSON output to print every key, `null` when absent, and every write receipt to carry `queued`, `true` when a sync engine applies the write later.
- **BREAKING**: Changed `task read --json` to carry `encoding` beside `contents`: the stored text, or its base64 for bytes that are not valid UTF-8, never decoded lossily.
- **BREAKING**: Changed an account a listing spanning several could not reach (the views, `gtd review`, `worktime`, `task status`) to an `errors` entry of `kind` `unreached` and exit status 3, replacing `unreached` and its stderr warning.
- Changed every text a server or a file provides to be defused before it reaches the terminal, the JSON keeping it exact.
- Changed install.sh to the family's POSIX one: `PREFIX` and `DESTDIR`, the archive of the machine's target, the sample beside the binary.

### Removed

- **BREAKING**: Removed `toggle`, `undelete`, `upgrade` and `cache:clear`.
- **BREAKING**: Removed `--due-in`; `task list --due-before` takes a date.

## [1.0.6] - 2023-03-07

### Fixed

- Incorrect table creation for `worktime --more` after introducing the PROJECT column [#58]

## [1.0.5] - 2022-12-13

- Also list PROJECT column with `worktime --more` [#56]

## [1.0.4] - 2021-07-08

### Added

- Add `--due-in` option to tasks list (reminders) [#41]

## [1.0.3] - 2020-12-04

### Changed

- Replace Travis CI by GitHub Actions

## [1.0.2] - 2020-12-04

### Added

- Config file `config.toml` + `store-path` option [#40]
- `cache:clear` procedure

### Changed

- Use GHC `v8.10.2`

### Fixed

- Task not found when using long ids containing dash [#43]
- Short ids for worktime --more query [#39]

## [1.0.1] - 2020-08-16

### Fixed

- List query as default command [#30]
- Completion [#37]
- Missing undelete command arg

## [1.0.0] - 2020-08-14

The args parser becomes more solid (based on
[optparse](https://github.com/pcapriotti/optparse-applicative#custom-parsing-and-error-handling)
lib). The due time is simplified and normalized (using ISO notation instead of
custom one), since it's not considered as a  main feature. Tags are replaced by
project. A project is just a unique tag (or a simple category). The aim of
those changes is to simplify the usage of Unfog, and to focus on the core
concept (create tasks, attach tasks to projects, start/stop tasks, check
reports).

### Added

- Save last state in a file [#25]

### Changed

- **[BREAKING]** Refactor id system [#33]
- **[BREAKING]** Refactor parser [#31]

### Fixed

- No parse due time [#34]

## [0.4.5] - 2020-07-27

### Changed

- Upgrade ghc `v8.8.4` to fix Windows build error

## [0.4.4] - 2020-07-27

### Added

- AUR package support [#26]
- Default command to list [#30]

### Changed

- Replace `Data.Duration` by own duration with tests [#24]
- Upgrade ghc `v8.8.3`

### Fixed

- Bad build state for update cmd [#27]

## [0.4.3] - 2020-03-11

### Added

- Init basic bash completion (commands, ids and tags) [#18]

## [0.4.2] - 2020-03-07

### Changed

- Remove secs and millis from queries [#23]
- All screenshots

### Fixed

- Bad wtime ordering [#22]
- Make install script more compatible by replacing `[[]]` with `[]`

## [0.4.1] - 2020-02-23

### Added

- `--more` option for worktime query

### Fixed

- `--json` output for worktime command

## [0.4.0] - 2020-01-11

### Added

- Upgrade command [#10]
- Add `status` command for UI integration
- Add `undone` command to unmark as done tasks [#20]

### Changed

- Shorter aliases
- Show command (UI) [#17]
- `worktime` command (group by ids) [#11]
- **[BREAKING]** Commands names + aliases

## [0.3.3] - 2020-01-01

### Added

- Colors [#4]

## [0.3.2] - 2019-12-30

### Added

- Refactor parsec exprs with `(<++)`
- Allow for batch processing of tasks [#13]

## [0.3.1] - 2019-12-28

### Fixed

- Active approx label (from `in ...` to `... ago`)

## [0.3.0] - 2019-12-28

### Added

- Due time [#9]

### Changed

- Make `+` optional in `context` and `worktime` commands [#16]

### Fixed

- Remove `print` [#15]

## [0.2.2] - 2019-12-22

### Added

- Worktime date range [#9]
- Due time [#9]

### Fixed

- Hyphen issue in desc [#12]

## [0.2.1] - 2019-12-08

### Added

- Add basic help command [#3]
- Add version command

### Changed

- Replace active ✔ by the elapsed time [#8]

### Fixed

- Delete command [#1]
- Worktime doesn't take in consideration the context [#2]

## [0.2.0] - 2019-12-01

### Added 

- Changelog
- New syntax to remove tags: `-tag` [#6]

### Changed

- **[BREAKING]** New parser introduced, based on parser combinators ([ReadP](https://hackage.haskell.org/package/base-4.12.0.0/docs/Text-ParserCombinators-ReadP.html)). Events have been impacted (simplified), so the previous store is not compatible anymore. You can upgrade it with this command: `sed -i -E 's/True |False |\+//g' ~/.config/unfog/store`

### Fixed 

- Create config dir if not exists [#5]

## [0.1.4] - 2019-11-26

### Added

- Installation script

### Changed

- Binaries compression (tar.gz)

## [0.1.3] - 2019-11-26

### Changed

- Build optimization

## [0.1.2] - 2019-11-26

### Added

- Travis CI
- Cross-compilation to Linux, OSX and Windows

## [0.1.1] - 2019-11-24

### Changed

- Update README and LICENSE

## [0.1.0] - 2019-11-23

First release :tada:

### Added

- Linux binaries

[unreleased]: https://github.com/soywod/unfog/compare/v1.0.5...HEAD
[1.0.5]: https://github.com/soywod/unfog/compare/v1.0.4...v1.0.5
[1.0.4]: https://github.com/soywod/unfog/compare/v1.0.3...v1.0.4
[1.0.3]: https://github.com/soywod/unfog/compare/v1.0.2...v1.0.3
[1.0.2]: https://github.com/soywod/unfog/compare/v1.0.1...v1.0.2
[1.0.1]: https://github.com/soywod/unfog/compare/v1.0.0...v1.0.1
[1.0.0]: https://github.com/soywod/unfog/compare/v0.4.5...v1.0.0
[0.4.5]: https://github.com/soywod/unfog/compare/v0.4.4...v0.4.5
[0.4.4]: https://github.com/soywod/unfog/compare/v0.4.3...v0.4.4
[0.4.3]: https://github.com/soywod/unfog/compare/v0.4.2...v0.4.3
[0.4.2]: https://github.com/soywod/unfog/compare/v0.4.1...v0.4.2
[0.4.1]: https://github.com/soywod/unfog/compare/v0.4.0...v0.4.1
[0.4.0]: https://github.com/soywod/unfog/compare/v0.3.3...v0.4.0
[0.3.3]: https://github.com/soywod/unfog/compare/v0.3.2...v0.3.3
[0.3.2]: https://github.com/soywod/unfog/compare/v0.3.1...v0.3.2
[0.3.1]: https://github.com/soywod/unfog/compare/v0.3.0...v0.3.1
[0.3.0]: https://github.com/soywod/unfog/compare/v0.2.2...v0.3.0
[0.2.2]: https://github.com/soywod/unfog/compare/v0.2.1...v0.2.2
[0.2.1]: https://github.com/soywod/unfog/compare/v0.2.0...v0.2.1
[0.2.0]: https://github.com/soywod/unfog/compare/v0.1.4...v0.2.0
[0.1.4]: https://github.com/soywod/unfog/compare/v0.1.3...v0.1.4
[0.1.3]: https://github.com/soywod/unfog/compare/v0.1.2...v0.1.3
[0.1.2]: https://github.com/soywod/unfog/compare/v0.1.1...v0.1.2
[0.1.1]: https://github.com/soywod/unfog/compare/v0.1.0...v0.1.1
[0.1.0]: https://github.com/soywod/unfog/releases/tag/v0.1.0

[#1]: https://github.com/soywod/unfog/issues/1
[#2]: https://github.com/soywod/unfog/issues/2
[#3]: https://github.com/soywod/unfog/issues/3
[#4]: https://github.com/soywod/unfog/issues/4
[#5]: https://github.com/soywod/unfog/issues/5
[#6]: https://github.com/soywod/unfog/issues/6
[#8]: https://github.com/soywod/unfog/issues/8
[#9]: https://github.com/soywod/unfog/issues/9
[#10]: https://github.com/soywod/unfog/issues/10
[#11]: https://github.com/soywod/unfog/issues/11
[#12]: https://github.com/soywod/unfog/issues/12
[#13]: https://github.com/soywod/unfog/issues/13
[#15]: https://github.com/soywod/unfog/issues/15
[#16]: https://github.com/soywod/unfog/issues/16
[#18]: https://github.com/soywod/unfog/issues/18
[#20]: https://github.com/soywod/unfog/issues/20
[#22]: https://github.com/soywod/unfog/issues/22
[#23]: https://github.com/soywod/unfog/issues/23
[#24]: https://github.com/soywod/unfog/issues/24
[#25]: https://github.com/soywod/unfog/issues/25
[#26]: https://github.com/soywod/unfog/issues/26
[#27]: https://github.com/soywod/unfog/issues/27
[#30]: https://github.com/soywod/unfog/issues/30
[#31]: https://github.com/soywod/unfog/issues/31
[#33]: https://github.com/soywod/unfog/issues/33
[#34]: https://github.com/soywod/unfog/issues/34
[#37]: https://github.com/soywod/unfog/issues/37
[#39]: https://github.com/soywod/unfog/issues/39
[#40]: https://github.com/soywod/unfog/issues/40
[#41]: https://github.com/soywod/unfog/issues/41
[#43]: https://github.com/soywod/unfog/issues/43
[#56]: https://github.com/soywod/unfog/issues/56
