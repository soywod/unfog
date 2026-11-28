---
cairn: change
id: the-rust-crate-is-releasable
status: active
created: 2026-10-30
---

# The Rust crate is releasable

The release items of the pimdir stable-release plan (2026-10-30) for unfog 2.0.

## Why

- **No CI for the Rust crate** (report-unfog.md blocker 6): .github/workflows/deployment.yaml is the Haskell 1.x pipeline; nothing checks, tests or releases 2.x.
- **CHANGELOG** (blocker 5): [Unreleased] had no entry for the Rust rewrite itself, its three backends, the `pimdir` feature or `pimdir status`, and listed as changed or fixed behaviour that was never released.
- **package.nix** (blocker 4) has an empty `cargoHash` and source `hash`.
- **Dependencies** (blockers 3 and 4): `io-pimdir = "0.8"` while unfog uses io-pimdir's unreleased API, and git `[patch.crates-io]` pins (ical-rs, io-http, io-pimdir, io-webdav, pimalaya-cli) a published crate cannot carry.

## What

- .github/workflows: tests.yml, audit.yml, releases.yml and release-on-demand.yml, calling pimalaya/nix's shared workflows as cardamum and calendula do.
- CHANGELOG [Unreleased] rewritten as a net diff against 1.0.6: one Added entry per item of the rewrite, the changes against 1.x, nothing about behaviour 1.x never had.
- At release, by the user: the requirements bumped to the released io-pimdir (and the other io-* crates), the git pins dropped, `cargo publish --dry-run`, then package.nix's hashes filled from the release tag and its Cargo.lock.

## Notes

- The package.nix hashes cannot be computed now. The source `hash` is that of the tag `v${version}`, which does not exist (the version is `2.0.0-dev`); `cargoHash` is that of the vendored dependencies of the released Cargo.lock, which changes when the git pins are dropped. cardamum, calendula and neverest leave both empty for the same reason; the flake builds from the working tree through pimalaya/nix and does not read them.
- The Haskell deployment.yaml also runs on `v*` tags. It goes to the 1.x branch with the Haskell sources (AGENTS.md) before the first 2.x tag, or both pipelines run on it.
