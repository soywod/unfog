---
cairn: log
change: published-dependencies
landed: 2026-11-29
---

# Every dependency is released

Step 2 of the-family-standards, its proposal being that change's step section. Every Pimalaya crate comes from crates.io at the version the siblings ship and `[patch.crates-io]` is gone: pimalaya-cli 0.8.1, pimalaya-config 0.6.0, pimalaya-stream 0.4.1, io-pimdir 1.0.0 (`client`, `calendar`), io-webdav 0.14.0, io-http 0.9, io-vdir 0.3, ical-rs 0.7.3, mime-rs 0.2.1 (with simd-cpu 0.1 and its `SimdCpu::install_detected` in `main`), jiff 1. chrono (two uses, owner decision D5), crossterm, shellexpand, humansize and unicode-width leave; rusqlite 0.43 joins the dev-dependencies for the store tests.

Forced by the dependencies:

- **The store is storage-v1.** io-pimdir 1.0.0 refuses a store any 0.x release wrote as `store-version`, worded by `PimdirFormatRefusal` naming unfog (src/error.rs), never migrated. Test `a_store_of_a_draft_is_refused_as_another_version` stamps `storage-draft-17` through SQLite; it cannot fail on the old code, which did not build, and stands for the refusal itself. `store-newer`, `store-stale` and `store-older` left io-pimdir and the specs.
- **Bodies go through `PimdirProducer::enqueue_with_body`**, which removes every `X-PIMDIR-` property of a task (STORAGE §18), the `_checked` variant being gone; `update` gains `resolves: None`, and `remove` now names the body it read (`if_match`), so the owner parks a delete of a task a sync changed since.
- **`calendar.component.vtodo`** replaces `x-vtodo` as the capability refusing tasks in a calendar.
- **A store file another user can read is `store-exposed`.** `a_store_failing_to_open_carries_its_code` writes its garbage database 0600 in a 0700 directory to reach the `sql` refusal it tests.
- **Lists print as borderless columns** (pimalaya-cli `Columns`, the free text last, every server text defused through `sanitize::text`): `task list`, `tasklist list`, the four views, `worktime`, `caldav list`, `vdir list`. `table.*`, `account.list.*` and every `*-color` key are gone with the comfy-table presets (src/shared/table.rs), and so is `-w/--max-width`.
- **`account list` and `account check` print the kit's `account` types**: `{accounts: [{name, default, backends, notBuilt}]}` and `{accounts: [{account, backends: [{backend, ok, code, error, tls}]}]}`.
- **The receipts of `caldav create|delete` and `vdir create|delete|rename`** are `{id}` (src/shared/receipt.rs), `printer::Message` being gone.
- **`-c` takes one path per flag** (`ConfigFlags`), clap no longer carrying `env`: `UNFOG_CONFIG` and the `:` delimiter leave.
- **io-webdav 0.14's listing** reports a truncated listing and items served without data: both are logged as warnings until step 5 makes them item errors.

Verified: `cargo fmt`, `cargo test --all-features` (163 unit tests), tests/caldav.rs against a local Radicale (tests/radicale.sh, 9 of 9), `cargo clippy --all-targets -- -D warnings` with the default features, `--all-features` and each backend alone. The build with no backend still fails clippy, left for step 10.

Capabilities moved: commands (pimdir failures are coded), backends (pimdir writes hold the staging lock), config (Configuration).
