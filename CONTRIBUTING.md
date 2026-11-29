# Contributing guide

Thank you for investing your time in contributing to Unfog.

Whether you are a human or an AI agent, read these in order before touching the code:

1. the [Pimalaya README](https://github.com/pimalaya) for what the project is and how its repositories stack;
2. the [Pimalaya CONTRIBUTING](https://github.com/pimalaya/.github/blob/master/CONTRIBUTING.md) guide, which chains to the shared architecture and guidelines;
3. the inline header documentation, starting with src/main.rs: it is the architecture document of this crate;
4. the cairn/ folder, which follows [Cairn](https://github.com/pimalaya/cairn): spec/ is current truth, changes/ holds in-flight proposals, and log/ is the dated history; `sh cairn/verify.sh` checks the structure.

Everything below documents only what differs from the Pimalaya standards.

## Where changes belong

Unfog owns no protocol code. It aggregates the backends, renders the results and reads the configuration, and everything on the wire or on disk belongs to the crate that speaks that protocol: [io-webdav](https://github.com/pimalaya/io-webdav) for CalDAV, [io-vdir](https://github.com/pimalaya/io-vdir) and [io-pimdir](https://github.com/pimalaya/io-pimdir), with [ical-rs](https://github.com/pimalaya/ical) for iCalendar itself. The GTD convention the views follow is pimdir's conventions/gtd.md, shared with the Pimalaya app.

The cross-backend layer is owned here rather than by an aggregator crate: the unified types live in src/shared, and each backend maps them onto its protocol crate through its own backend.rs. A verb some backends serve with the same result joins the unified API, each backend declaring its level in src/capability.rs (`full`, `partial`, `server` or `none`); a concept only one protocol has, or one whose result differs, belongs to that protocol's command family.

## Two generations

Until the owner rules on the repository, it holds the Haskell 1.x sources (bin/, lib/, test/, package.yaml, Setup.hs, stack.yaml) beside the Rust 2.x crate. Never touch the Haskell files.

## Feature matrix

Each backend sits behind its own cargo feature, and CalDAV needs one of the TLS providers `rustls-ring`, `rustls-aws` or `native-tls`. The default set is every backend, `rustls-ring` and `vendored`.

| Feature       | What it pulls in                                                          |
|---------------|---------------------------------------------------------------------------|
| `caldav`      | io-webdav and io-http: the CalDAV backend                                 |
| `vdir`        | io-vdir: the local vdir home                                              |
| `pimdir`      | io-pimdir's client and calendar domain: the local pimdir store            |
| `rustls-ring` | Rustls with the ring crypto provider, the default TLS provider            |
| `rustls-aws`  | Rustls with the aws-lc crypto provider                                    |
| `native-tls`  | the platform TLS stack                                                    |
| `vendored`    | SQLite, and OpenSSL under `native-tls`, built from source rather than linked |

A build with no backend compiles too: it serves `account list`, `completion`, `manual` and `json-schema`, the commands needing a backend failing. Before a change lands, run clippy and the tests over the sets the `features` job of .github/workflows/tests.yml checks:

```sh
for set in "" "--all-features" \
  "--no-default-features --features rustls-ring" \
  "--no-default-features --features rustls-ring,caldav" \
  "--no-default-features --features rustls-ring,vdir" \
  "--no-default-features --features rustls-ring,pimdir" \
  "--no-default-features --features rustls-ring,vdir,pimdir" \
  "--no-default-features --features native-tls,caldav" \
  "--no-default-features --features rustls-aws,caldav"
do
  nix develop --command cargo clippy --locked --all-targets $set -- -D warnings
  nix develop --command cargo test --locked $set
done
```

## Testing against a CalDAV server

tests/caldav.rs runs the built binary against a CalDAV server and is ignored unless `--ignored` is given. tests/radicale.sh starts a local Radicale on 127.0.0.1:5243, which the suite then reaches:

```sh
tests/radicale.sh &
UNFOG_E2E_URL=http://127.0.0.1:5243/ nix develop --command cargo test --test caldav -- --ignored
```

## Testing against a real provider

tests/fastmail.rs runs the built binary against Fastmail's CalDAV server, ignored unless `--ignored` is given; CI runs it weekly and by hand (`gh workflow run tests.yml`), never on push. The `anonymous` tests use a made-up user and touch no account:

```sh
nix develop --command cargo test --test fastmail -- --ignored anonymous::
```

The `credentialed` tests read `UNFOG_FASTMAIL_USER` and `UNFOG_FASTMAIL_PASSWORD`, an app password of the Pimalaya test account, and work in its long-lived tasklist `pimalaya-live-unfog-tasks`. Load the password into the variable from your secret store, keep `RUST_LOG` at `debug` at most, and run them serially. `UNFOG_FASTMAIL_SERVER` points them at the local Radicale instead:

```sh
UNFOG_FASTMAIL_SERVER=http://127.0.0.1:5243/ UNFOG_FASTMAIL_USER=test UNFOG_FASTMAIL_PASSWORD=test \
  nix develop --command cargo test --test fastmail -- --ignored credentialed::
```
