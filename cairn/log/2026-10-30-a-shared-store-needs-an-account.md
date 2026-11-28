---
cairn: log
change: a-shared-store-needs-an-account
landed: 2026-10-30
---

# A shared store needs an account

`PimdirClient::new` refuses a store whose collections group more than one account when `pimdir.account` is unset, naming the accounts and the option. config.sample.toml, the `PimdirConfig::account` doc and the README say so. Test `a_store_of_several_accounts_needs_one_named`, failing on the old code (the store opened).

Capabilities moved: config (added One account per pimdir view).
