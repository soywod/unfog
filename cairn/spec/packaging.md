---
cairn: spec
capability: packaging
status: current
---

# Packaging

How unfog is built, tested and shipped (Cargo.toml, deny.toml, shell.nix, .github/workflows/tests.yml).

### Requirement: unfog is an application

The crate SHALL ship a binary only. Its architecture document is the src/main.rs header, and the manifest carries no `documentation` field and no docs.rs metadata.

### Requirement: One cargo feature per backend

`caldav`, `vdir` and `pimdir` SHALL each pull their io-* crates through `dep:`. `rustls-ring` (the default), `rustls-aws` and `native-tls` SHALL each select a pimalaya-stream provider and forward it to every network dependency, weakly where it is optional, and `vendored` the same way. No other feature SHALL exist. A build with no backend SHALL compile and serve `account list`, `completion`, `manual` and `json-schema`; `account check` SHALL report a block of a backend the build leaves out as a failed row coded `backend-not-built`, and the unified commands SHALL refuse it the same way (backends, Backends).

### Requirement: Released dependencies, named by their features

Dependencies SHALL name released versions; a `[patch.crates-io]` entry is allowed only while a needed change rides unreleased upstream, the change adding it saying what it waits on, Cargo.toml carrying no comment in a dependency section. Every dependency, dev ones included, SHALL be declared with `default-features = false` and the features unfog uses, in alphabetical order. unfog SHALL depend on the protocol crates directly, on no aggregator. `idna_adapter` SHALL be pinned to 1.0.0, so url builds its IDNA without a Unicode back end and a host is ASCII: a CalDAV `server` or `home` with a non-ASCII host SHALL be refused naming its Punycode form (config, Backend blocks are the family's). `cargo deny check` SHALL pass over the release targets deny.toml lists.

### Requirement: Every backend builds alone

`cargo clippy --all-targets -- -D warnings` and `cargo test` SHALL pass, `--locked`, with the default features; with `--all-features`; with `rustls-ring` alone, the build with no backend; with `rustls-ring` and each of `caldav`, `vdir` and `pimdir` alone; with `native-tls,caldav` and `rustls-aws,caldav`; and with `rustls-ring,vdir,pimdir`. The `features` job of .github/workflows/tests.yml SHALL run them, and SHALL check that the pimdir build carries io-pimdir's `client` and `calendar` and not its `indexer`. shell.nix SHALL carry OpenSSL and pkg-config, so the `native-tls` build links. Code some backends alone use SHALL be gated on the item; the configuration's blocks of a backend the build leaves out are the one `cfg(not(...))` twin, an `IgnoredAny` loading them unread (config, Unknown fields). A binary suite needing a backend SHALL be gated on its feature.

#### Scenario: The build with no backend
- GIVEN `cargo test --no-default-features --features rustls-ring`
- WHEN it runs
- THEN it passes, the vdir suites compiled out, and `account check` over a vdir account reports the vdir row `backend-not-built` and exits 3

### Requirement: The unit tests open no socket

`cargo test --bins`, the tests a package build runs, SHALL bind and connect nothing, loopback included, on the path they pass by; they SHALL pass in a network namespace with no interface up (`unshare -rn`). A test needing a socket SHALL live under tests/: tests/scope.rs reaches a refused loopback port for a dead CalDAV account, tests/caldav.rs a CalDAV server (tests/radicale.sh locally), ignored by default.

### Requirement: The sample ships beside the binary

The Nix package SHALL install config.sample.toml as share/doc/unfog/config.sample.toml, the release archives SHALL carry it with the share/ of the build they come from, and install.sh SHALL copy it to the same path under its prefix when the downloaded archive holds it, so the first-run welcome copies it rather than downloading it (config, A missing configuration meets a person with the welcome).

### Requirement: Live provider suites

The binary SHALL carry an ignored integration suite per provider storing to-dos, tests/fastmail.rs today, with an `anonymous` module touching no account (a made-up user on a reserved domain, its refusal checked) and a `credentialed` one reading `UNFOG_FASTMAIL_USER` and `UNFOG_FASTMAIL_PASSWORD`, `UNFOG_FASTMAIL_SERVER` pointing it at another CalDAV server. The `live` job of .github/workflows/tests.yml SHALL run them weekly and by hand, never on push, the credentialed step in the upstream repository alone and once its secrets exist. A credentialed test SHALL work in the long-lived tasklist `pimalaya-live-unfog-tasks`, create it only when absent, never delete it, run serially, and clear the tasks it owns (their summary prefixed `pimalaya-live-unfog `) at its start and end. No assertion SHALL print a secret or what a listing holds beside the suite's own tasks.
