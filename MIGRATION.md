# Migration guide

## From v1 to v2

Unfog 2 is a rewrite in Rust. Tasks are no longer kept in 1.x's own event log but as plain iCalendar tasks (VTODO) wherever an account keeps them: a CalDAV calendar, a vdir directory, or the pimdir store [Neverest](https://github.com/pimalaya/neverest) syncs. Other clients read and write the same tasks.

### Configuration

The 1.x configuration is not read: every key it set is unknown to 2.x and fails the load naming it. Start from [config.sample.toml](./config.sample.toml), one `[accounts.<name>]` block per place tasks live. Run `unfog` once with no configuration to be shown how.

### Tasks and time

`unfog import <STORE>` reads a 1.x store (its event log, or the older v0 format) and writes one task per 1.x task to the account's default tasklist, or the one `-l` names: the last description as its summary, the last due date, the project as a plain category, done tasks completed and deleted ones cancelled. The time 1.x tracked becomes time entries in the calendar the account's `time.collection` names, which must take events; a store holding time is refused before anything is written when the account names none. The store is only read, and a second run writes nothing it wrote already.

### Commands

| 1.x                 | 2.x                                     |
|---------------------|-----------------------------------------|
| `add`               | `task add`, or `gtd capture` for the Inbox |
| `edit`              | `task update`                           |
| `info`              | `task read`                             |
| `list`              | `task list`, or a `gtd` view            |
| `done` (`do`)       | `task done`                             |
| `undone` (`undo`)   | `task undone`                           |
| `delete` (`del`)    | `task delete`                           |
| `start`, `stop`, `status` | `task start`, `task stop`, `task status`, spanning every account |
| `worktime`          | `worktime`                              |
| `context`           | `gtd next --category`                   |

A project is a plain category. A task is named by its handle or a prefix of its `UID`, the short id a listing prints telling apart every task of every account. `toggle`, `undelete`, `upgrade` and `cache:clear` are gone, and so is `--due-in`: `task list --due-before` takes a date.
