---
cairn: change
id: a-shared-store-needs-an-account
status: landed
created: 2026-10-30
---

# A shared store needs an account

Phase A of the pimdir stable-release plan (2026-10-30), common to the CLI frontends: one CLI view, one account.

## Why

`pimdir.account` left unset read every collection of the store (src/pimdir/backend.rs `calendar_collections`), so on a store several accounts share a tasklist listing mixed the accounts, a capture could land in another account's calendar and `-l` accepted any of them. Shared views across accounts are for the Android and Linux apps; a CLI account reads one.

## What

Opening a pimdir store that groups more than one account with `pimdir.account` unset is refused, naming the accounts and the option to set. A store grouping one account, or none, opens as before.
