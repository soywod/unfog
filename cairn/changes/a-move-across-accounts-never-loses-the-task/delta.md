---
cairn: delta
change: a-move-across-accounts-never-loses-the-task
---

## MODIFIED Requirements

### Requirement: Clarify

`unfog gtd clarify <TASK>` with one outcome flag (`--delete`, `--someday`, `--done`, `--waiting`, `--next`) SHALL clarify that task; `--summary` SHALL rephrase it, `--category` (repeated) add categories, `--due` set its due date, `--priority` its priority (`task update --priority`'s range), `--contact` (with `--waiting` only) replace its `CONTACT`s, written with `ALTREP="mailto:<address>"` when the value is or holds an e-mail address, `--parent <TASK>` name the task it is a step of (`RELATED-TO;RELTYPE=PARENT`), `--to <TASKLIST>` and `--to-account <ACCOUNT>` move it. With no outcome flag it SHALL walk the Inbox (or the task named) interactively, asking the app's steps: rephrase, actionable or not (Someday, delete, skip), done in under two minutes, someone else's (with whom), else a next action with categories, a parent task (optional), a due date and a tasklist; the interactive flow SHALL refuse `--json` and a non-terminal stdin, and list the scope once.

`--someday` and `--waiting` SHALL replace the reserved values by theirs, `--next` and `--done` SHALL remove them, `--done` also completing the task as `task done` does, and `--delete` SHALL delete it. A task already in the target state (`--someday` on a task carrying `someday` in any case, `--waiting` with no `--contact` on a waiting one, `--next` on an open task carrying no reserved value, `--done` on a completed one carrying none) SHALL be left untouched, no write and no new `DTSTAMP`, unless another flag changes it; its `--json` row SHALL carry `unchanged: true`. A writer SHALL edit only the three reserved values: the state lands where the first reserved value stood, else on a new `CATEGORIES` line after the last, which also takes the added categories; every other category SHALL keep its place, a `CATEGORIES` line holding no reserved value its bytes, and every other line its bytes but `DTSTAMP`. A recurring task SHALL be clarified on its master VTODO, its overrides kept as they are. Each edit SHALL be gated on the version read (`If-Match`).

A move SHALL never remove the task from the source before it is known to land in the target. Within one pimdir store, whether within one account or between two accounts over the same store root, it SHALL stage one `add` carrying `supersedes` the source (pimdir STORAGE §15), so the source's tombstone is pushed only after the add was. Into a target whose writes land as they are made (CalDAV, vdir) it SHALL create the task there and remove it from the source only once the create was accepted. Any other move into a pimdir target (from CalDAV, vdir or another store) SHALL be refused before anything is written, saying why. A deleted or done task SHALL NOT be moved.

#### Scenario: A person's category is kept
- GIVEN a task carrying `CATEGORIES:work,Inbox,q3` and `CATEGORIES:phone-ish`
- WHEN `unfog gtd clarify <TASK> --next -C phone` runs
- THEN the task carries `CATEGORIES:work,q3`, `CATEGORIES:phone-ish` and `CATEGORIES:phone`, and every other line but `DTSTAMP` as it was

#### Scenario: A refused create keeps the capture
- GIVEN a task carrying `inbox`
- WHEN `unfog gtd clarify <TASK> --next --to <TASKLIST>` runs and the create in the target is refused
- THEN the command fails, the task is still in the Inbox where it was, and nothing is staged

#### Scenario: Already someday
- GIVEN a task carrying `someday`
- WHEN `unfog gtd clarify <TASK> --someday` runs
- THEN nothing is written

#### Scenario: A move between two accounts of one store
- GIVEN accounts `home` and `work` over one pimdir store, `pimdir.account` set on each, and a task of `home` carrying `inbox`
- WHEN `unfog gtd clarify <TASK> --next --to-account work --to <TASKLIST>` runs
- THEN one `add` carrying `supersedes` the source is staged, and no `remove`

#### Scenario: A move from a server into a pimdir store
- GIVEN a vdir account holding a task and a pimdir account
- WHEN `unfog gtd clarify <TASK> --next --to-account <PIMDIR ACCOUNT> --to <TASKLIST>` runs
- THEN the command fails saying why, the task is where it was, and nothing is staged
