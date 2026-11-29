---
cairn: spec
capability: config
status: current
---

# Configuration

The TOML configuration, read and never written (src/config.rs, src/account/). Its loading, its account resolution and its first run are pimalaya-config's and pimalaya-cli's, as calendula's cairn/spec/config.md states them for its own keys.

### Requirement: Configuration

The configuration SHALL be `[accounts.<name>]` blocks, each carrying `default`, one block per backend (`vdir.root`, `pimdir.root` and `pimdir.account`, `caldav.*`), `tasklist.default`, `task.composer`, `capture.tasklist`, `time.collection`, `time.account`, `tls` and `proxy`, the command options settable at the top level too and folded under the selected account, the account's own values overriding them field by field.

### Requirement: The configuration path comes from `-c` only

Without `-c`, the configuration SHALL be read from every existing canonical path, each a layer deep-merged on the ones before: $XDG_CONFIG_HOME/unfog/config.toml, $HOME/.config/unfog/config.toml, then $HOME/.unfogrc. `-c/--config` SHALL replace them, taking one path per occurrence, never split on a delimiter, the first the base and the next ones merged on top (pimalaya-cli terminal.md, One configuration path per flag). No environment variable SHALL name a path.

#### Scenario: A path holding a colon
- GIVEN `-c 'one.toml:two.toml'`
- WHEN unfog reads its flags
- THEN it reads one path, spelled as given

### Requirement: A missing configuration meets a person with the welcome

When no configuration exists and stderr is a terminal with `--json` off, every command loading the configuration SHALL print pimalaya-cli's welcome on stderr and exit 1, nothing on stdout: one sentence framing unfog, the missing path, the commands creating it from config.sample.toml (copied from share/doc/unfog next to the binary when one ships, downloaded otherwise), then `unfog gtd inbox` carrying the `-c` paths. Otherwise the command SHALL fail naming the path and the sample, as the failure object under `--json`. unfog SHALL NOT prompt to create a configuration and SHALL NOT write one. A bare `unfog` SHALL print the help, a broken configuration counting as one, a missing one meeting the welcome; a bare `unfog --json` SHALL fail coded `usage-invalid` and exit 2.

#### Scenario: A mistyped path in a script
- GIVEN no file at the path `-c` names, and stderr a pipe
- WHEN `unfog -c <PATH> gtd inbox` runs
- THEN it exits 1 naming that path and the sample, and prints no welcome

### Requirement: One sample configuration, tested and shipped

The repository SHALL ship config.sample.toml on the shape calendula's config.md states: one `[accounts.example]` table, dotted keys, every line commented but `default = true`, one tab-aligned note per key, the other values a key takes in brackets at the end of its note, a failing `exit 127` for every secret command, no provider section. The test suite SHALL parse it through the loader `-c` uses, as written then once per rank with every line uncommented, each key set in turn to each value its note lists, a paragraph setting the keys of the table above it (`caldav.auth.bearer` after `caldav.auth.basic`) replacing it from the second rank, every variant declaring the vdir, pimdir and CalDAV blocks: a key renamed in the types and not in the sample fails it (`the_sample_configuration_parses_with_each_variant`).

#### Scenario: A key renamed in the types
- GIVEN a commented line of the sample naming a key the types no longer read
- WHEN the test suite runs
- THEN the variant uncommenting it fails naming the key

### Requirement: Account resolution failures name what is missing

A command running on one account SHALL resolve it through pimalaya-config's `TomlConfig::load` and `take_account`: the account `-a` names, `default` being a name like any other, else the one marked `default = true`. An unknown name SHALL fail coded `account-missing` listing the accounts, no default `account-default-missing`, several defaults, the layers merged, `account-default-several` naming them sorted.

#### Scenario: Two defaults
- GIVEN a configuration marking `a` and `b` with `default = true`
- WHEN `unfog --json account check` runs
- THEN it fails coded `account-default-several`

### Requirement: Unknown fields

Every block of the configuration, the top-level and account blocks included, SHALL set `deny_unknown_fields`, so a key unfog does not read fails the load naming it. The block of a backend the build leaves out SHALL load unread, so one file serves every build, and `account list` SHALL name it under `notBuilt`; the account `tls` and `proxy` of a build with no network backend SHALL load unread too. A key an earlier unfog read (`table`, `account.list`, every `*-color`, `time.strategy`, `time.directory`, `caldav.discover`, `vdir.home-dir`) SHALL fail the same way, with no sentence of its own.

#### Scenario: A typo in an account
- GIVEN an account block carrying `tasklst.default`
- WHEN any command loads the configuration
- THEN it fails naming `tasklst`

### Requirement: Backend blocks are the family's

`vdir.root` SHALL name the vdir home. The `caldav` block SHALL take `server` or `home` (backends, CalDAV locates its home-set two ways), credentials under `auth` (`auth.basic.username` and `auth.basic.password`, `auth.bearer.token`, `auth = "none"`, an absent `auth` sending none), each secret read through pimalaya-config's `Secret` and never written, and `tls` (`provider`, `rustls.crypto`, `cert`, `client.cert` and `client.key`), `alpn` (`["http/1.1"]` by default) and `proxy` (`url`, `username`, `password`; unset, the `all_proxy` and `https_proxy` environment variables apply). The account `tls` SHALL fill each field the block's own leaves unset, and the account `proxy` a block naming none. A host SHALL be ASCII: a CalDAV `home` or `server` with a host that is not SHALL be refused, naming the host and its Punycode form as the way out.

#### Scenario: The account network options
- GIVEN an account setting `proxy.url`, `tls.provider` and `tls.cert`, its `caldav` block setting `tls.cert` of its own
- WHEN the account is taken
- THEN the CalDAV block reads the account's proxy and provider and its own certificate

### Requirement: One account per pimdir view

`pimdir.account` SHALL name the account whose collections an unfog account reads in a pimdir store. Opening a store whose calendars more than one account holds with `pimdir.account` unset SHALL be refused coded `store-account-ambiguous`, naming the accounts and the option to set, an account holding no calendar not counted; naming an account the store does not hold SHALL be refused coded `store-account-unknown`; a store grouping one account or none SHALL open with it unset.

#### Scenario: A shared store and no account
- GIVEN a pimdir store whose calendars accounts `home` and `work` hold, and `pimdir.account` unset
- WHEN `unfog --json gtd inbox` runs
- THEN it fails coded `store-account-ambiguous`, naming `home`, `work` and `pimdir.account`
