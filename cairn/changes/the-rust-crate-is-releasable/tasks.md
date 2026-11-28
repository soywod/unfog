---
cairn: tasks
change: the-rust-crate-is-releasable
---

# Tasks

- [x] .github/workflows/tests.yml, audit.yml, releases.yml, release-on-demand.yml, modelled on cardamum and calendula
- [x] CHANGELOG [Unreleased] as a net diff against 1.0.6, the Rust rewrite as Added entries
- [ ] (user, at release) .github/workflows/deployment.yaml moved to the 1.x branch with the Haskell sources
- [ ] (user, at release) `io-pimdir` requirement bumped to its release, the git `[patch.crates-io]` pins dropped, `cargo publish --dry-run`
- [ ] (user, at release) package.nix `hash` and `cargoHash` filled from the release tag
- [ ] Log entry, `status: landed`
