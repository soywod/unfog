---
cairn: spec
capability: config
status: current
---

# Configuration

The TOML configuration and the account wizard (src/config.rs, src/account/, src/wizard/).

### Requirement: Configuration

The configuration SHALL be read from `$XDG_CONFIG_HOME/unfog/config.toml` (or the paths `-c/--config` or `UNFOG_CONFIG` name, deep-merged), as `[accounts.<name>]` blocks each carrying one block per backend (`vdir.home-dir`, `pimdir.root`, `caldav.*` as in calendula), `tasklist.default`, `task.composer`, `capture.tasklist`, `time.strategy`, `time.collection`, `time.directory`, `time.account` and the table options, each settable globally and per account. `unfog configure` SHALL run the account wizard, which SHALL also be offered when a command needs an account and none is configured.

### Requirement: One account per pimdir view

`pimdir.account` SHALL name the account whose collections an unfog account reads in a pimdir store. Opening a store that groups more than one account with `pimdir.account` unset SHALL be refused, naming the accounts the store groups and the option to set; a store grouping one account or none SHALL open with it unset.

#### Scenario: A shared store and no account
- GIVEN a pimdir store grouping accounts `home` and `work`, and `pimdir.account` unset
- WHEN `unfog gtd inbox` runs
- THEN it fails naming `home`, `work` and `pimdir.account`
