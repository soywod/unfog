---
cairn: delta
change: a-shared-store-needs-an-account
---

## ADDED Requirements

### Requirement: One account per pimdir view

`pimdir.account` SHALL name the account whose collections an unfog account reads in a pimdir store. Opening a store that groups more than one account with `pimdir.account` unset SHALL be refused, naming the accounts the store groups and the option to set; a store grouping one account or none SHALL open with it unset.

#### Scenario: A shared store and no account
- GIVEN a pimdir store grouping accounts `home` and `work`, and `pimdir.account` unset
- WHEN `unfog gtd inbox` runs
- THEN it fails naming `home`, `work` and `pimdir.account`
