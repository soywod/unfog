---
cairn: log
change: every-feature-set-builds-clean
landed: 2026-11-29
---

# Every feature set builds clean

Step 10 of the-family-standards, its proposal being that change's step section, taken before steps 7, 8 and 9: it gates every later commit.

- **The build with no backend** compiles and passes clippy `-D warnings`, the client's arguments, its `Unused` variants, the query fields and one test loop silenced under `cfg_attr` as calendula does. Its binary suites over a vdir home are gated on `vdir`, the CalDAV TLS row on `caldav`.
- **`account check`** reports a block of a backend the build leaves out as a failed row coded `backend-not-built` under `auto`, exiting 3, where it failed `No backend matching` (red on 82559dc built `vdir,caldav`, an account carrying a `pimdir` block alone).
- **Manifest**: `idna_adapter` pinned to 1.0.0, which drops the ICU4X tree (221 crates in Cargo.lock, 200 after); the non-ASCII host refusals already in place pass on it.
- **deny.toml** is calendula's: the eleven release targets, the licences the tree carries; the chrono advisory ignore leaves with chrono. `cargo deny --all-features check` passes.
- **CI**: .github/workflows/tests.yml gains the `features` job of calendula, nine feature sets under clippy and the tests, and the check that the pimdir build carries io-pimdir's `client` and `calendar` without `indexer`. shell.nix carries OpenSSL, so the `native-tls` build links.
- **Sockets**: the unit test reaching 127.0.0.1:9 for a dead account moved to tests/scope.rs, three binary tests; the unit tests pass under `unshare -rn`.

Verified: the nine sets of the `features` job, each under `cargo clippy --locked --all-targets -- -D warnings` and `cargo test --locked`, locally.

Left, in the change's tasks: tests/docs.rs moves to step 12; tests/pimdir-path.sh kept and not run (it needs a neverest built beside the checkout), tests/radicale.sh kept as the local server.

Capabilities moved: packaging (new).
