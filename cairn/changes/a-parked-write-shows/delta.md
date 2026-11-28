---
cairn: delta
change: a-parked-write-shows
---

## ADDED Requirements

### Requirement: pimdir status shows parked writes

`unfog pimdir status` SHALL report, per calendar of the account, how many items it holds, how many carry a local body, how many creates are queued and how many writes the store's owner parked (pimdir STORAGE §15.2), then list each parked write of those calendars in queue order with its queue id, tasklist, action, the instant it was queued and the error that parked it.

#### Scenario: A duplicate create is parked
- GIVEN a pimdir calendar holding a task, and a second add of the same `UID` staged into it
- WHEN the store's sync drains the queue, then `unfog pimdir status` runs
- THEN the calendar's row counts one parked write, and the list names the `add` and why it was parked

## MODIFIED Requirements

### Requirement: Review

`unfog gtd review` SHALL list the scope once, then print how many tasks Inbox, Next, Waiting and Someday hold, then each view in that order, then the waiting tasks waiting fourteen days or more (`waitingLong`) and, on pimdir, the waiting tasks whose `ATTACH:mid:` message got a reply (`replied`: a live mail of the store whose `In-Reply-To` names that `Message-ID`), then, on pimdir, the writes to the tasklists of each account of the scope that the store's owner parked (`parked`, each with its account), never applied nor pushed.
