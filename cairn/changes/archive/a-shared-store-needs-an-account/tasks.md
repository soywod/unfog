---
cairn: tasks
change: a-shared-store-needs-an-account
---

# Tasks

- [x] Test first, failing on the old code: a store grouping two accounts, `pimdir.account` unset, is refused naming both; one account set opens it
- [x] `PimdirClient::new` refuses it
- [x] config.sample.toml and the `PimdirConfig::account` doc say it is required on a shared store
- [x] fmt, clippy, tests
- [x] Spec folded (spec/config.md), log entry, `status: landed`
