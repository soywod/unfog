---
cairn: spec
capability: config
status: current
---

# Configuration

The TOML configuration, read and never written (src/config.rs, src/account/).

### Requirement: Configuration

The configuration SHALL be read from every existing canonical path, $XDG_CONFIG_HOME/unfog/config.toml, $HOME/.config/unfog/config.toml, then $HOME/.unfogrc, or from the paths `-c/--config` names, one per flag, the first the base and the next ones deep-merged on top (pimalaya-cli terminal.md, One configuration path per flag), as `[accounts.<name>]` blocks each carrying one block per backend (`vdir.home-dir`, `pimdir.root`, `caldav.*`), `tasklist.default`, `task.composer`, `capture.tasklist`, `time.strategy`, `time.collection`, `time.directory` and `time.account`, each settable globally and per account. No environment variable SHALL name a path. unfog SHALL NOT write a configuration nor prompt for one: a missing one SHALL fail naming the path looked at and the sample. The account `-a` names SHALL be taken, else the one marked `default = true`, through pimalaya-config's `take_account`, an unknown name, no default and several defaults each refused.

### Requirement: One account per pimdir view

`pimdir.account` SHALL name the account whose collections an unfog account reads in a pimdir store. Opening a store that groups more than one account with `pimdir.account` unset SHALL be refused, naming the accounts the store groups and the option to set; a store grouping one account or none SHALL open with it unset.

#### Scenario: A shared store and no account
- GIVEN a pimdir store grouping accounts `home` and `work`, and `pimdir.account` unset
- WHEN `unfog gtd inbox` runs
- THEN it fails naming `home`, `work` and `pimdir.account`
