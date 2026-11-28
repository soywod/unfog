---
cairn: delta
change: a-parked-write-is-named-by-its-row
---

## MODIFIED Requirements

### Requirement: pimdir status shows parked writes

`unfog pimdir status` SHALL report, per calendar of the account, how many items it holds, how many carry a local body, how many creates are queued and how many writes the store's owner parked (pimdir STORAGE §15.2), then list each parked write of those calendars in queue order with its queue row (`row`), tasklist, action, the instant it was queued and the error that parked it.

#### Scenario: A duplicate create is parked
- GIVEN a pimdir calendar holding a task, and a second add of the same `UID` staged into it by a producer that does not refuse it
- WHEN the store's sync drains the queue, then `unfog pimdir status` runs
- THEN the calendar's row counts one parked write, and the list names the `add` and why it was parked

